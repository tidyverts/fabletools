test_that("decomposition models are model data frames of their models", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")

  fit <- model(
    us_deaths,
    dcmp = decomposition_model(feasts::STL(log(value)), fable::ETS(season_adjust)),
    named = decomposition_model(feasts::STL(value), sa = fable::NAIVE(season_adjust))
  )
  expect_s3_class(fit$dcmp, c("mdl_df_decomposition", "mdl_df"))
  expect_named(fit$dcmp, c("dcmp", "season_adjust", "season_year"))
  expect_named(fit$named, c("dcmp", "sa", "season_year"))
  expect_equal(model_sum(fit$dcmp$dcmp[[1]]), "STL")
  expect_equal(response_vars(fit), "value")

  # Results are those of the combined model, labelled by its column
  fc <- forecast(fit, h = 3)
  expect_equal(unique(fc$.model), c("dcmp", "named"))
  expect_equal(unique(suppress_fitted_median(accuracy(fit))$.model), c("dcmp", "named"))
  expect_equal(unique(suppress_fitted_median(augment(fit))$.model), c("dcmp", "named"))
  expect_equal(unique(generate(fit, h = 2)$.model), c("dcmp", "named"))

  # tidy() gives the estimates of each model, and glance() the combined model
  td <- tidy(fit)
  expect_equal(unique(td$.model), "dcmp$season_adjust")
  expect_equal(
    td$estimate[td$.model == "dcmp$season_adjust"],
    tidy(fit$dcmp$season_adjust[[1]])$estimate
  )
  gl <- glance(fit)
  expect_equal(gl$.model, c("dcmp", "named"))
  expect_equal(
    gl$sigma2[1],
    stats::var(residuals(select(fit, dcmp))$.resid, na.rm = TRUE)
  )

  # The components are those of its decomposition
  cmp <- components(select(fit, dcmp))
  expect_equal(unique(cmp$.model), "dcmp")
  expect_equal(cmp$season_adjust, components(fit$dcmp$dcmp[[1]])$season_adjust)

  # Its models can be used on their own (but not in the mable, as their
  # responses differ)
  expect_s3_class(fit$dcmp$season_adjust, "mdl_lst")
  expect_equal(
    mean(forecast(fit$dcmp$season_adjust, h = 2)[[1]]),
    mean(forecast(fit$dcmp$season_adjust[[1]], h = 2))
  )

  # Results are kept by mable verbs
  expect_s3_class(filter(fit, TRUE)$dcmp, "mdl_df_decomposition")
  both <- vctrs::vec_rbind(fit$dcmp, fit$dcmp)
  expect_s3_class(both, "mdl_df_decomposition")
  expect_named(both, names(fit$dcmp))
  expect_equal(NROW(both), 2)
  expect_error(vctrs::vec_rbind(fit$dcmp, fit$named), class = "vctrs_error_incompatible_type")
})

test_that("decomposition models are refit to the decomposition of new data", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")

  train <- us_deaths[1:48, ]
  spec <- decomposition_model(feasts::STL(value), fable::ETS(season_adjust ~ trend("N")))
  fit <- model(train, m = spec)
  refitted <- refit(fit, us_deaths)
  direct <- model(us_deaths, m = spec)
  expect_equal(
    refitted$m$dcmp[[1]]$fit, direct$m$dcmp[[1]]$fit
  )
  expect_equal(NROW(refitted$m$season_adjust[[1]]$data), NROW(us_deaths))
  expect_equal(
    forecast(refit(fit, us_deaths, reestimate = TRUE), h = 3)$.mean,
    forecast(direct, h = 3)$.mean
  )
  expect_error(stream(fit, us_deaths[49:60, ]), "isn't supported")
})

test_that("combination models are model data frames of their models", {
  skip_if_not_installed("fable")

  fit <- model(
    us_deaths_tr,
    cmbn = combination_model(fable::SNAIVE(value), fable::ETS(value)),
    named = combination_model(a = fable::SNAIVE(value), b = fable::SNAIVE(value)),
    ops = (fable::SNAIVE(value) + fable::SNAIVE(value) + fable::RW(value ~ drift()))/3
  )
  expect_s3_class(fit$cmbn, c("mdl_df_combination", "mdl_df"))
  expect_named(fit$cmbn, c("snaive", "ets"))
  expect_named(fit$named, c("a", "b"))
  # Arithmetic flattens into a single combination
  expect_named(fit$ops, c("snaive", "snaive_2", "rw"))
  expect_equal(fit$ops %@% "weights", rep(1/3, 3))

  fc <- forecast(fit, h = 3)
  expect_equal(unique(fc$.model), c("cmbn", "named", "ops"))
  expect_equal(
    fc$.mean[fc$.model == "named"],
    forecast(select(mutate(fit, a = named$a), a), h = 3)$.mean
  )

  # Model columns combine into the same structure as specifications
  fit <- model(us_deaths_tr, snaive = fable::SNAIVE(value), ets = fable::ETS(value))
  cmbn <- mutate(
    fit, ops = (snaive + ets)/2, ens = combination_ensemble(snaive, ets),
    wt = combination_weighted(snaive, ets, weights = c(1, 3)),
    scaled = 2 * ((snaive + ets)/2)
  )
  expect_named(cmbn$ops, c("snaive", "ets"))
  expect_equal(cmbn$ops %@% "weights", c(0.5, 0.5))
  expect_equal(cmbn$wt %@% "weights", c(0.25, 0.75))
  expect_equal(cmbn$scaled %@% "weights", c(1, 1))
  fc <- forecast(cmbn, h = 3)
  expect_equal(fc$.mean[fc$.model == "ops"], fc$.mean[fc$.model == "ens"])

  # Model data frames are combined as a whole only if they're composites
  grp <- mutate(fit, grp = cbind(snaive, ets))
  expect_error(mutate(grp, bad = grp + snaive), "Model data frames can't be combined")

  # Refitting refits each model
  refitted <- refit(select(cmbn, ops), us_deaths)
  expect_s3_class(refitted$ops, "mdl_df_combination")
  expect_equal(NROW(refitted$ops$ets[[1]]$data), NROW(us_deaths))
})

test_that("composite models nest", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")

  dcmp <- decomposition_model(feasts::STL(value), fable::NAIVE(season_adjust))
  fit <- model(
    us_deaths,
    nested = combination_model(dcmp, fable::SNAIVE(value)),
    dcmp = dcmp, snaive = fable::SNAIVE(value)
  )
  expect_named(fit$nested, c("dcmp", "snaive"))
  expect_s3_class(fit$nested$dcmp, "mdl_df_decomposition")
  fc <- forecast(fit, h = 3)
  expect_equal(
    fc$.mean[fc$.model == "nested"],
    (fc$.mean[fc$.model == "dcmp"] + fc$.mean[fc$.model == "snaive"])/2
  )

  # Bootstrapping a composite samples all of its models jointly
  boot <- mutate(fit, zero = simulate_bootstrap_iid(dcmp - dcmp, times = 10))
  expect_s3_class(boot$zero$dcmp$season_adjust[[1]], "mdl_simulate_bootstrap_iid")
  # The decomposition isn't forecast, and so isn't bootstrapped
  expect_false(inherits(boot$zero$dcmp$dcmp[[1]], "mdl_simulate_bootstrap_iid"))
  sim <- generate(select(boot, zero), h = 3, times = 2)
  expect_equal(sim$.sim, rep(0, 6))
})

test_that("composite models with failed estimation", {
  skip_if_not_installed("fable")

  data <- bind_rows(
    dplyr::mutate(as_tibble(us_deaths_tr), key = "a"),
    dplyr::mutate(as_tibble(us_deaths_tr), key = "b", value = NA_real_)
  )
  data <- tsibble::as_tsibble(data, key = key, index = index)
  expect_warning(
    fit <- model(data, cmbn = combination_model(fable::SNAIVE(value), fable::ETS(value))),
    "error encountered"
  )
  expect_s3_class(fit$cmbn, "mdl_df_combination")
  expect_true(is_null_model(fit$cmbn$snaive[[2]]))
  fc <- forecast(fit, h = 2)
  expect_true(all(is.na(fc$.mean[fc$key == "b"])))
  expect_false(anyNA(fc$.mean[fc$key == "a"]))
})
