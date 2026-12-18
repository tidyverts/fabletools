reg_data <- local({
  set.seed(2026)
  n <- NROW(us_deaths)
  z <- cumsum(rnorm(n))
  x <- 50 + z + cumsum(rnorm(n))
  dplyr::mutate(us_deaths, z = z, x = x, value = 3 * x + rnorm(n))
})
reg_data_tr <- reg_data[1:60, ]
reg_future <- reg_data[61:63, ]

test_that("model data frame specifications are estimated into model data frames", {
  skip_if_not_installed("fable")

  spec <- cbind(fable::TSLM(value ~ x), fable::ARIMA(x ~ pdq(1, 1, 0) + PDQ(0, 0, 0)))
  expect_s3_class(spec, "mdl_spec")
  fit <- model(reg_data_tr, sys = spec)
  expect_identical(class(fit$sys), class(new_mdl_df(list())))
  expect_true(is_composite(fit$sys))
  # Models are named by their response
  expect_named(fit$sys, c("value", "x"))
  expect_equal(mdl_df_depends(fit$sys), list(value = c(x = "x"), x = set_names(character(), character())))
  expect_equal(response_vars(fit), "value")

  # The results are those of its output, labelled by its column
  expect_equal(unique(accuracy(fit)$.model), "sys")
  expect_equal(unique(augment(fit)$.model), "sys")
  expect_equal(
    fitted(fit)$.fitted,
    fitted(fit$sys$value[[1]])$.fitted
  )
  # Generics describing the models give results for each model
  expect_equal(unique(tidy(fit)$.model), c("sys$value", "sys$x"))

  # Names given are kept, and models with the same response are named after
  # their model
  fit <- model(
    reg_data_tr,
    sys = cbind(lm = fable::TSLM(value ~ x), fable::ETS(value), fable::NAIVE(value), fable::RW(x))
  )
  expect_named(fit$sys, c("lm", "ets", "naive", "x"))

  # Specifications without dependencies give a plain model data frame
  fit <- model(reg_data_tr, grp = cbind(fable::NAIVE(value), fable::SNAIVE(value)))
  expect_identical(class(fit$grp), class(new_mdl_df()))
  expect_equal(unique(forecast(fit, h = 2)$.model), c("grp$naive", "grp$snaive"))

  # Unnamed model data frame specifications are extended with their models
  spec <- cbind(cbind(fable::TSLM(value ~ x), fable::RW(x)), fable::NAIVE(value))
  expect_length(spec$extra$models, 3)
})

test_that("regressors are forecast from their models", {
  skip_if_not_installed("fable")

  data <- dplyr::bind_rows(
    dplyr::mutate(tibble::as_tibble(reg_data_tr), key = "a"),
    dplyr::mutate(tibble::as_tibble(reg_data_tr), key = "b", x = x + 10, value = value + 30)
  )
  data <- tsibble::as_tsibble(data, key = key, index = index)
  fit <- model(data, sys = cbind(fable::TSLM(value ~ x), fable::RW(x)))

  # Parametric forecasts use the mean forecasts of the regressors, with one
  # warning for all series
  expect_warning(
    fc <- forecast(fit, h = 3),
    "use the means of `x`", class = "fabletools_warning_regressor_means"
  ) |> expect_no_warning(class = "fabletools_warning_regressor_means")

  manual <- forecast(fit$sys$x[[1]], h = 3)
  manual <- forecast(
    fit$sys$value[[1]],
    new_data = dplyr::mutate(tsibble::new_data(fit$sys$x[[1]]$data, 3), x = mean(manual))
  )
  expect_equal(fc$.mean[fc$key == "a"], mean(manual))
  expect_equal(
    distributional::variance(fc$value[fc$key == "a"]),
    distributional::variance(manual)
  )

  # The forecasts of the regressors are part of the fable
  expect_named(fc, c("key", ".model", "index", "value", ".mean", "x"))
  fc_x <- forecast(fit$sys$x[[1]], h = 3)
  expect_equal(mean(fc$x[fc$key == "a"]), mean(fc_x))
  expect_equal(distributional::variance(fc$x[fc$key == "a"]), distributional::variance(fc_x))

  # Sample path forecasts include the uncertainty of the regressors
  sim <- mutate(fit, sys = simulate_analytical_iid(sys, times = 2000))
  set.seed(1)
  expect_no_warning(fc_sim <- forecast(sim, h = 3))
  expect_s3_class(fc_sim$value, "distribution")
  expect_true(all(
    distributional::variance(fc_sim$value[fc_sim$key == "a"])[2:3] >
      distributional::variance(manual)[2:3]
  ))
  expect_equal(fc_sim$.mean, fc$.mean, tolerance = 0.02)
  # With the sample paths of the regressors used by those of the response
  expect_true(all(stats::family(fc_sim$x) == "sample"))
  # Named like the parametric forecasts of the regressor, so they can be combined
  expect_equal(dimnames(fc_sim$x), dimnames(fc$x))
  expect_no_error(vctrs::vec_c(fc$x, fc_sim$x))
  paths <- function(x) distributional::parameters(x)$x[[3]]
  expect_gt(stats::cor(paths(fc_sim$value), paths(fc_sim$x)), 0.9)

  # As do specifications modified to forecast from sample paths
  fit_spec <- model(data, sys = simulate_analytical_iid(cbind(fable::TSLM(value ~ x), fable::RW(x)), times = 100))
  expect_s3_class(composite_row(fit_spec$sys, 1L), "mdl_ts_sim")
  expect_length(distributional::parameters(forecast(fit_spec, h = 2)$value[[1]])$x[[1]], 100)

  # Time-varying transformation parameters can be forecast by their models
  fit_param <- model(reg_data_tr, sys = cbind(fable::TSLM(resp(value) / x ~ trend()), fable::RW(x)))
  expect_equal(mdl_df_depends(fit_param$sys), mdl_df_depends(fit$sys))
  fc_param <- forecast(mutate(fit_param, sys = simulate_analytical_iid(sys, times = 100)), h = 3)
  expect_false(anyNA(fc_param$.mean))

  # generate() always simulates the regressors, giving their sample paths
  gen <- generate(fit, h = 3, times = 3)
  expect_named(gen, c("key", ".model", "index", ".rep", ".sim", "x"))
  expect_equal(NROW(gen), 18)
})

test_that("model columns combined with cbind() forecast regressors", {
  skip_if_not_installed("fable")

  fit <- model(
    reg_data_tr,
    lm = fable::TSLM(value ~ x), naive = fable::NAIVE(value),
    sys = cbind(fable::TSLM(value ~ x), fable::RW(x))
  )
  # The models of regressors in a mable are those of a model data frame
  fit <- mutate(fit, sys2 = cbind(lm, sys$x))
  expect_true(is_composite(fit$sys2))
  expect_named(fit$sys2, c("lm", "x"))
  expect_equal(mdl_df_depends(fit$sys2), list(lm = c(x = "x"), x = set_names(character(), character())))
  fc <- suppressWarnings(forecast(select(fit, sys, sys2), h = 3))
  expect_equal(fc$.mean[fc$.model == "sys2"], fc$.mean[fc$.model == "sys"])

  # The dependencies follow the columns when they're renamed or subset
  renamed <- fit$sys
  names(renamed) <- c("value", "regressor")
  expect_equal(mdl_df_depends(renamed), list(value = c(x = "regressor"), regressor = set_names(character(), character())))
  fc_renamed <- suppressWarnings(forecast(select(mutate(fit, sys = renamed), sys), h = 3))
  expect_equal(fc_renamed$.mean[fc_renamed$.model == "sys"], fc$.mean[fc$.model == "sys"])
  expect_false(is_composite(fit$sys["value"]))
  expect_false(is_composite(fit$sys["x"]))
  expect_equal(
    forecast(select(mutate(fit, sys = fit$sys["value"]), sys), new_data = reg_future)$.mean,
    forecast(select(fit, sys), new_data = reg_future)$.mean
  )

  # Models of other variables must be used by another model
  expect_error(
    mutate(fit, bad = cbind(naive, sys$x)),
    "must model the same response"
  )
})

test_that("regressors given in new_data are used instead of their models", {
  skip_if_not_installed("fable")

  fit <- model(reg_data_tr, sys = cbind(fable::TSLM(value ~ x + z), fable::RW(x)))
  # Regressors without a model are taken from new_data
  expect_warning(
    fc <- forecast(fit, new_data = reg_future[c("index", "z")]),
    class = "fabletools_warning_regressor_means"
  )
  expect_error(
    suppressWarnings(forecast(fit, h = 3)),
    "Unable to compute required variables"
  )

  # Regressors given in new_data are used, without a warning
  expect_no_warning(fc <- forecast(fit, new_data = reg_future))
  expect_equal(
    fc$.mean,
    mean(forecast(fit$sys$value[[1]], new_data = reg_future))
  )
})

test_that("regressors of regressors are forecast in order", {
  skip_if_not_installed("fable")

  spec <- cbind(fable::TSLM(value ~ x), fable::TSLM(x ~ z), fable::RW(z))
  fit <- model(reg_data_tr, sys = spec)
  expect_named(fit$sys, c("value", "x", "z"))
  expect_equal(mdl_df_outputs(fit$sys), "value")
  fc <- suppressWarnings(forecast(fit, h = 3))

  z <- mean(forecast(fit$sys$z[[1]], h = 3))
  future <- dplyr::mutate(tsibble::new_data(reg_data_tr, 3), z = z)
  future$x <- mean(forecast(fit$sys$x[[1]], new_data = future))
  expect_equal(fc$.mean, mean(forecast(fit$sys$value[[1]], new_data = future)))

  # Regressors are simulated from the simulated paths of their regressors
  sim <- mutate(fit, sys = simulate_analytical_iid(sys, times = 50))
  expect_no_warning(gen <- generate(sim, h = 3, times = 2))
  expect_equal(NROW(gen), 6)
  expect_s3_class(forecast(sim, h = 3)$value, "distribution")

  # Lagged regressors use the regressors' paths
  fit <- model(reg_data_tr, sys = cbind(fable::TSLM(value ~ lag(x)), fable::RW(x)))
  expect_false(anyNA(suppressWarnings(forecast(fit, h = 3))$.mean))
  expect_false(anyNA(generate(fit, h = 3, times = 2)$.sim))
})

test_that("invalid model data frame specifications", {
  skip_if_not_installed("fable")

  expect_error(
    model(reg_data_tr, cbind(fable::TSLM(value ~ x), fable::RW(x), fable::NAIVE(x)), .safely = FALSE),
    "`x` is modelled by more than one model"
  )
  expect_error(
    model(reg_data_tr, cbind(fable::TSLM(value ~ x), fable::TSLM(x ~ value)), .safely = FALSE),
    "depend on each other"
  )
  expect_error(
    model(reg_data_tr, cbind(fable::NAIVE(value), fable::NAIVE(x)), .safely = FALSE),
    "must model the same response"
  )

  # Alternative models can't be one part of another model, but they can be
  # ensembled
  skip_if_not_installed("feasts")
  expect_error(
    model(
      reg_data_tr,
      decomposition_model(feasts::STL(value), cbind(fable::NAIVE(season_adjust), fable::RW(season_adjust))),
      .safely = FALSE
    ),
    "several outputs can't be part of another model"
  )
  fit <- model(
    reg_data_tr,
    cmbn = combination_model(cbind(fable::NAIVE(value), fable::RW(value ~ drift())), fable::ETS(value))
  )
  expect_named(fit$cmbn, c("naive", "rw", "ets"))
})

test_that("alternative models can share the models of their regressors", {
  skip_if_not_installed("fable")

  fit <- model(
    reg_data_tr,
    sys = cbind(lm = fable::TSLM(value ~ x), arima = fable::ARIMA(value ~ x + pdq(0, 0, 1) + PDQ(0, 0, 0)), fable::RW(x))
  )
  expect_false(is_composite(fit$sys))
  expect_equal(response_vars(fit), "value")
  expect_equal(mdl_df_outputs(fit$sys), c("lm", "arima"))

  fc <- suppressWarnings(forecast(fit, h = 3))
  expect_equal(unique(fc$.model), c("sys$lm", "sys$arima"))
  expect_equal(unique(accuracy(fit)$.model), c("sys$lm", "sys$arima"))
  expect_equal(unique(tidy(fit)$.model), c("sys$lm", "sys$arima"))
  expect_equal(glance(fit)$.model, c("sys$lm", "sys$arima"))

  # Their ensemble combines the outputs, which share the model of their
  # regressors
  ens <- mutate(fit, ens = combination_ensemble(sys))
  expect_named(ens$ens, "sys")
  expect_named(ens$ens$sys, c("lm", "arima", "x"))
  expect_equal(ens$ens%@%"weights", c(0.5, 0.5))
  expect_equal(unique(tidy(select(ens, ens))$.model), c("ens$sys$lm", "ens$sys$arima"))
  expect_warning(
    fc_ens <- forecast(select(ens, ens), h = 3),
    "means of `x`"
  )
  expect_equal(
    fc_ens$.mean,
    (fc$.mean[fc$.model == "sys$lm"] + fc$.mean[fc$.model == "sys$arima"]) / 2
  )
  expect_equal(
    fitted(select(ens, ens))$.fitted,
    (fitted(fit$sys$lm[[1]])$.fitted + fitted(fit$sys$arima[[1]])$.fitted) / 2
  )
  expect_error(
    mutate(fit, ens = combination_weighted(sys, weights = 1)),
    "size 2"
  )

  # Each sample path of the ensemble uses the same path of the regressors for
  # every output, so it is as uncertain as its (almost identical) outputs
  set.seed(2026)
  gen <- generate(select(ens, sys, ens), h = 12, times = 500)
  gen <- gen[gen$index == max(gen$index), ]
  var_ens <- stats::var(gen$.sim[gen$.model == "ens"])
  var_lm <- stats::var(gen$.sim[gen$.model == "sys$lm"])
  expect_gt(var_ens / var_lm, 0.8)

  # Joint bootstrapping draws the same time points for every model
  boot <- mutate(fit, sys = simulate_bootstrap_iid(sys, times = 20))
  expect_s3_class(boot$sys, "mdl_df_simulate_bootstrap_iid")
  expect_warning(fc_boot <- forecast(boot, h = 3), "residuals for different time points")
  expect_equal(unique(fc_boot$.model), c("sys$lm", "sys$arima"))

  # So the outputs are simulated from the same paths of their regressors
  fit <- model(reg_data_tr, sys = cbind(a = fable::TSLM(value ~ x), b = fable::TSLM(value ~ x), fable::RW(x)))
  boot <- mutate(fit, sys = simulate_bootstrap_iid(sys, times = 5))
  gen <- suppressWarnings(generate(boot, h = 3, times = 4))
  expect_equal(gen$.sim[gen$.model == "sys$a"], gen$.sim[gen$.model == "sys$b"])

  # Results without models have the structure of the outputs' results, but
  # not the regressors forecast by their models
  expect_equal(
    names(forecast(fit[0, ], h = 3)),
    setdiff(names(fc), "x")
  )
})

test_that("models with forecast regressors are part of other composites", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")

  fit <- model(
    reg_data_tr,
    dcmp = decomposition_model(
      feasts::STL(value),
      cbind(fable::TSLM(season_adjust ~ x), fable::RW(x))
    ),
    cmbn = (cbind(fable::TSLM(value ~ x), fable::RW(x)) + fable::ETS(value)) / 2,
    sys = cbind(fable::TSLM(value ~ x), fable::RW(x)),
    ets = fable::ETS(value)
  )
  expect_named(fit$dcmp, c("dcmp", "season_adjust", "season_year"))
  expect_true(is_composite(fit$dcmp$season_adjust))
  expect_named(fit$cmbn, c("tslm", "ets"))

  expect_warning(fc <- forecast(fit, h = 3), class = "fabletools_warning_regressor_means")
  expect_false(anyNA(fc$.mean))
  expect_equal(
    fc$.mean[fc$.model == "cmbn"],
    (fc$.mean[fc$.model == "sys"] + fc$.mean[fc$.model == "ets"]) / 2
  )

  # Combinations count the sample paths of their models' outputs
  sim <- mutate(fit, cmbn = (simulate_analytical_iid(sys, times = 30) + ets) / 2)
  fc_sim <- forecast(select(sim, cmbn), h = 2)
  expect_length(distributional::parameters(fc_sim$value[[1]])$x[[1]], 30)
})

test_that("models with forecast regressors are refit and cross-validated", {
  skip_if_not_installed("fable")

  fit <- model(reg_data_tr, sys = cbind(fable::TSLM(value ~ x), fable::RW(x)))
  refitted <- refit(fit, reg_data)
  expect_true(is_composite(refitted$sys))
  expect_equal(mdl_df_depends(refitted$sys), mdl_df_depends(fit$sys))
  expect_equal(NROW(refitted$sys$x[[1]]$data), NROW(reg_data))

  cv <- tsibble::stretch_tsibble(reg_data_tr, .init = 50, .step = 5)
  fit_cv <- model(cv, sys = cbind(fable::TSLM(value ~ x), fable::RW(x)))
  fc_cv <- suppressWarnings(forecast(fit_cv, h = 2))
  expect_equal(NROW(fc_cv), 2 * dplyr::n_distinct(cv$.id))
  acc <- accuracy(fc_cv, reg_data)
  # Ex-ante forecasts are less accurate than those using the observed regressors
  fc_known <- forecast(
    model(cv, sys = fable::TSLM(value ~ x)),
    new_data = tsibble::new_data(cv, 2) |>
      dplyr::left_join(tibble::as_tibble(reg_data)[c("index", "x")], by = "index")
  )
  expect_gt(acc$RMSE, accuracy(fc_known, reg_data)$RMSE)
})

test_that("models with forecast regressors with failed estimation", {
  skip_if_not_installed("fable")

  data <- dplyr::bind_rows(
    dplyr::mutate(tibble::as_tibble(reg_data_tr), key = "a"),
    dplyr::mutate(tibble::as_tibble(reg_data_tr), key = "b", x = NA_real_)
  )
  data <- tsibble::as_tsibble(data, key = key, index = index)
  expect_warning(
    fit <- model(data, sys = cbind(fable::TSLM(value ~ x), fable::ARIMA(x))),
    "error encountered"
  )
  expect_true(is_composite(fit$sys))
  expect_true(is_null_model(fit$sys$x[[2]]))
  fc <- suppressWarnings(forecast(fit, h = 2))
  expect_true(all(is.na(fc$.mean[fc$key == "b"])))
  expect_false(anyNA(fc$.mean[fc$key == "a"]))
})

test_that("regressors in new_data can be distributions", {
  skip_if_not_installed("fable")

  fit <- model(reg_data_tr, lm = fable::TSLM(value ~ x))
  future <- tsibble::new_data(reg_data_tr, 3)
  future$x <- distributional::dist_normal(c(5, 6, 7), 2)

  # Parametric forecasts use the means of the distributions, with a warning
  expect_warning(
    fc <- forecast(fit, new_data = future),
    "use the means of `x`", class = "fabletools_warning_regressor_means"
  )
  manual <- forecast(fit, new_data = dplyr::mutate(future, x = c(5, 6, 7)))
  expect_equal(fc$value, manual$value)
  expect_equal(fc$x, future$x)

  # Sample paths are simulated from draws of the distributions
  set.seed(1)
  fc_sim <- expect_no_warning(forecast(mutate(fit, lm = simulate_analytical_iid(lm, times = 2000)), new_data = future))
  expect_equal(fc_sim$.mean, manual$.mean, tolerance = 0.05)
  expect_true(all(distributional::variance(fc_sim$value) > distributional::variance(manual$value)))
  expect_equal(fc_sim$x, future$x)

  # The samples of sample distributions are drawn in order, which keeps the
  # sample paths of earlier forecasts
  fc_x <- forecast(model(reg_data_tr, x = simulate_analytical_iid(fable::RW(x), times = 500)), h = 3)
  future$x <- fc_x$x
  fc_paths <- forecast(mutate(fit, lm = simulate_analytical_iid(lm, times = 500)), new_data = future)
  paths <- function(x) distributional::parameters(x)$x[[3]]
  expect_gt(stats::cor(paths(fc_paths$value), paths(fc_x$x)), 0.9)

  # As are those of regressors of regressors forecast by a model data frame
  fit_sys <- model(reg_data_tr, sys = cbind(fable::TSLM(value ~ x), fable::TSLM(x ~ z)))
  future <- tsibble::new_data(reg_data_tr, 3)
  future$z <- distributional::dist_normal(1, 1)
  expect_warning(fc_sys <- forecast(fit_sys, new_data = future), "means of `z`, `x`|means of `x`, `z`")
  expect_named(fc_sys, c(".model", "index", "value", ".mean", "z", "x"))
  gen <- generate(fit_sys, new_data = future, times = 2)
  expect_named(gen, c(".model", "index", ".rep", ".sim", "x"))
})

test_that("fables of regressor forecasts can be given as new_data", {
  skip_if_not_installed("fable")

  fit_x <- model(reg_data_tr, x = fable::RW(x), naive = fable::NAIVE(x))
  fc_x <- forecast(fit_x, h = 3)
  fit <- model(reg_data_tr, lm = fable::TSLM(value ~ x))

  # The fable's forecasts are used as the regressor, as if given by name
  fc_rw <- dplyr::filter(fc_x, .model == "x")
  expect_warning(fc <- forecast(fit, new_data = fc_rw), class = "fabletools_warning_regressor_means")
  expected <- suppressWarnings(forecast(fit, new_data = dplyr::mutate(tsibble::new_data(reg_data_tr, 3), x = fc_rw$x)))
  expect_equal(fc, expected)
  expect_named(fc, c(".model", "index", "value", ".mean", "x"))

  # Sample paths in the fable are kept
  sim <- mutate(fit, lm = simulate_analytical_iid(lm, times = 200))
  fc_paths <- forecast(mutate(fit_x, x = simulate_analytical_iid(x, times = 200)), h = 3)
  fc_sim <- forecast(sim, new_data = dplyr::filter(fc_paths, .model == "x"))
  expect_equal(distributional::parameters(fc_sim$x)$x, distributional::parameters(fc_paths$x[1:3])$x)

  # Forecasts from several models are ambiguous
  expect_error(forecast(fit, new_data = fc_x), "only one model")
})
