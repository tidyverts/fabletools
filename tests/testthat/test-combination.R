context("test-combination")

test_that("Joint combination: order-invariant variance (equal weights, 3 models)", {
  skip_if_not_installed("fable")
  
  # Three orderings of the same three component models
  mbl_cmbn <- us_deaths_tr |>
    model(
      ABC = combination_model(
        fable::SNAIVE(value), fable::RW(value ~ drift()), fable::ETS(value),
        cmbn_args = list(weights = "equal")
      ),
      BCA = combination_model(
        fable::RW(value ~ drift()), fable::ETS(value), fable::SNAIVE(value),
        cmbn_args = list(weights = "equal")
      ),
      CAB = combination_model(
        fable::ETS(value), fable::SNAIVE(value), fable::RW(value ~ drift()),
        cmbn_args = list(weights = "equal")
      )
    )
  fc <- forecast(mbl_cmbn, h = 6)
  
  vars <- distributional::variance(fc$value)
  abc  <- vars[fc$.model == "ABC"]
  bca  <- vars[fc$.model == "BCA"]
  cab  <- vars[fc$.model == "CAB"]
  
  expect_equal(abc, bca, tolerance = 1e-6,
    label = "equal-weight variance (ABC vs BCA)")
  expect_equal(abc, cab, tolerance = 1e-6,
    label = "equal-weight variance (ABC vs CAB)")
  
  # Means should also be identical regardless of order
  means <- mean(fc$value)
  expect_equal(means[fc$.model == "ABC"], means[fc$.model == "BCA"],
    tolerance = 1e-6)
})

test_that("Joint combination: order-invariant variance (inv_var weights, 3 models)", {
  skip_if_not_installed("fable")
  
  mbl_cmbn <- us_deaths_tr |>
    model(
      ABC = combination_model(
        fable::SNAIVE(value), fable::RW(value ~ drift()), fable::ETS(value),
        cmbn_args = list(weights = "inv_var")
      ),
      CAB = combination_model(
        fable::ETS(value), fable::SNAIVE(value), fable::RW(value ~ drift()),
        cmbn_args = list(weights = "inv_var")
      )
    )
  fc <- forecast(mbl_cmbn, h = 6)
  
  vars <- distributional::variance(fc$value)
  expect_equal(
    vars[fc$.model == "ABC"],
    vars[fc$.model == "CAB"],
    tolerance = 1e-6,
    label = "inv_var variance is order-invariant"
  )
})

test_that("Joint combination: sum/mean/weighted.mean methods work correctly", {
  skip_if_not_installed("fable")
  
  fit <- us_deaths_tr |>
    model(
      snaive = fable::SNAIVE(value),
      rw     = fable::RW(value ~ drift()),
      ets    = fable::ETS(value)
    )
  cmbn <- fit |>
    mutate(
      cm_mean = mean(snaive, rw, ets),
      cm_wm = weighted.mean(snaive, w = c(1, 2, 3), rw, ets),
      cm_sum = sum(snaive, rw, ets),
      cm_equal_wm = weighted.mean(snaive, w = c(1, 1, 1), rw, ets)
    )
  
  # The combinations are model data frames of their models
  expect_s3_class(cmbn$cm_mean, "mdl_df_combination")
  expect_named(cmbn$cm_mean, c("snaive", "rw", "ets"))
  expect_equal(cmbn$cm_mean %@% "weights", rep(1/3, 3), tolerance = 1e-9)
  expect_equal(cmbn$cm_wm %@% "weights", c(1, 2, 3) / 6, tolerance = 1e-9)
  expect_equal(cmbn$cm_sum %@% "weights", c(1, 1, 1))
  expect_equal(cmbn$cm_equal_wm %@% "weights", rep(1/3, 3), tolerance = 1e-9)
  
  # mean() and combination_ensemble(equal) should yield the same forecast
  mbl_ens <- us_deaths_tr |>
    model(
      cmbn = combination_model(
        fable::SNAIVE(value), fable::RW(value ~ drift()), fable::ETS(value),
        cmbn_args = list(weights = "equal")
      )
    )
  expect_equal(
    forecast(mbl_ens, h = 6)$value,
    forecast(select(cmbn, cm_mean), h = 6)$value
  )
  
  # Individual models can't be combined
  expect_error(mean(fit$snaive[[1]], fit$rw[[1]]), "can't be combined")
  expect_error(fit$snaive[[1]] + fit$rw[[1]], "can't be combined")
})

test_that("Joint combination: weighted.mean weight length mismatch errors", {
  skip_if_not_installed("fable")
  
  fit <- us_deaths_tr |>
    model(snaive = fable::SNAIVE(value), rw = fable::RW(value ~ drift()))
  
  expect_error(
    weighted.mean(fit$snaive, w = c(0.5, 0.3, 0.2), fit$rw),
    regexp = "length 2"
  )
})

test_that("Combination modelling", {
  skip_if_not_installed("fable")
  
  mbl_cmbn <- mbl %>% 
    transmute(combination = (ets + ets)/2)
  
  expect_equal(
    select(augment(mbl_cmbn), -.model, -.innov),
    select(augment(mbl), -.model, -.innov)
  )
  
  expect_equivalent(
    forecast(mbl_cmbn, h = 12)[,-1],
    fbl[,-1]
  )
  
  mbl_cmbn <- us_deaths_tr %>% 
    model(
      a = fable::SNAIVE(value),
      b = combination_model(fable::SNAIVE(value), fable::SNAIVE(value))
    )
  
  fbl_cmbn <- forecast(mbl_cmbn)
  
  expect_equivalent(
    fbl_cmbn[1:24, -1],
    fbl_cmbn[25:48, -1]
  )
  
  mbl_cmbn <- us_deaths_tr %>% 
    model(
      snaive = fable::SNAIVE(value),
      rw = fable::RW(value ~ drift()),
      cmbn = (fable::SNAIVE(value) + fable::RW(value ~ drift()))/2
    ) %>% 
    mutate(wt = combination_ensemble(snaive, rw, weights = "inv_var"))
  fbl_snaive <- forecast(select(mbl_cmbn, 1))
  fbl_rw <- forecast(select(mbl_cmbn, 2))
  fbl_cmbn <- forecast(select(mbl_cmbn, 3))
  fbl_wt_cmbn <- forecast(select(mbl_cmbn, 4))
  expect_equal(
    mean(fbl_cmbn$value),
    mean((fbl_snaive$value + fbl_rw$value)/2)
  )
  expect_failure(
    expect_equal(
      mean(fbl_wt_cmbn$value),
      mean(fbl_cmbn$value)
    )
  )
})

test_that("model combinations with modified models", {
  skip_if_not_installed("fable")

  fit <- us_deaths_tr %>%
    model(
      a = fable::SNAIVE(value),
      a_spec = simulate_bootstrap_iid(fable::SNAIVE(value), times = 50),
      b = fable::RW(value ~ drift())
    )

  # A combination isn't modified by the modifiers of its models, which keep
  # them
  cmbn <- mutate(fit, c1 = (a_spec + b) / 2, c2 = (b + a_spec) / 2)
  expect_identical(class(composite_row(cmbn$c1, 1)), "mdl_ts")
  expect_identical(class(composite_row(cmbn$c2, 1)), "mdl_ts")
  expect_s3_class(cmbn$c1$a_spec[[1]], "mdl_simulate_bootstrap_iid")

  # Combinations with a simulated model are combined from sample paths
  cmbn <- fit %>%
    mutate(a = simulate_bootstrap_iid(a, times = 50)) %>%
    mutate(c1 = (a + b) / 2, c2 = (b + a) / 2, c3 = (a_spec + b) / 2)
  fc <- forecast(select(cmbn, c1, c2, c3), h = 3)
  expect_true(all(stats::family(fc$value) == "sample"))
  expect_equal(unique(lengths(distributional::parameters(fc$value)$x)), 50)
  expect_equal(fc$.mean[fc$.model == "c1"], fc$.mean[fc$.model == "c2"], tolerance = 0.05)

  # Bootstrapping a combination resamples its models' residuals at the same
  # time points
  cmbn <- mutate(fit, c = simulate_bootstrap_iid(a - a, times = 10))
  gen <- generate(select(cmbn, c), h = 3, times = 5)
  expect_equal(gen$.sim, rep(0, 15))
  cmbn <- mutate(fit, c = simulate_bootstrap_block(a - a, times = 10, block_size = 3))
  gen <- generate(select(cmbn, c), h = 3, times = 5)
  expect_equal(gen$.sim, rep(0, 15))

  # Combinations draw their own innovations
  new_data <- dplyr::mutate(tsibble::new_data(us_deaths_tr, 3), .innov = 0)
  expect_error(generate(composite_row(mutate(fit, c = a + b)$c, 1), new_data), "can't be given for a combination")
})
