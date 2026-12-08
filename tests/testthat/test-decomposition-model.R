context("test-decomposition-model")

test_that("Decomposition modelling", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")
  
  mdl_dcmp <- us_deaths %>%
    model(decomposition_model(feasts::STL(value), fable::NAIVE(season_adjust)))
  
  expect_output(
    report(mdl_dcmp),
    "Series: season_adjust \\nModel: NAIVE"
  )
  expect_output(
    report(mdl_dcmp),
    "Series: season_year \\nModel: SNAIVE"
  )
  
  fbl_dcmp <- forecast(mdl_dcmp)
  
  expect_equal(
    mean(fbl_dcmp$value),
    rep(dcmp$season_year[61:72], 2) + dcmp$season_adjust[72]
  )
})

# With a single component model, the decomposition model should give the same
# results as modelling the data directly with that model.
test_that("decomposition modelling with a single component model", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")
  
  set.seed(1)
  data <- tsibble::tsibble(
    t = 1:50, y = 100 + cumsum(rnorm(50)), x = rnorm(50), index = t
  )
  data$y <- data$y + 3 * data$x
  future <- tsibble::tsibble(t = 51:53, x = c(0, 1, 2), index = t)
  
  expect_same_model <- function(dcmp, direct, new_data = future) {
    fc <- forecast(dcmp, new_data)
    fc_direct <- forecast(direct, new_data)
    expect_equal(fc$.mean, fc_direct$.mean)
    expect_equal(
      distributional::variance(fc$y), distributional::variance(fc_direct$y)
    )
    expect_equal(fitted(dcmp)$.fitted, fitted(direct)$.fitted)
    expect_equal(
      residuals(dcmp, type = "response")$.resid,
      residuals(direct, type = "response")$.resid
    )
    expect_equal(residuals(dcmp)$.resid, residuals(direct)$.resid)
    set.seed(1)
    sim <- generate(dcmp, new_data)$.sim
    set.seed(1)
    expect_equal(sim, generate(direct, new_data)$.sim)
    set.seed(2)
    boot <- generate(bootstrap_iid_model(dcmp), new_data, times = 2)$.sim
    set.seed(2)
    boot_direct <- generate(bootstrap_iid_model(direct), new_data, times = 2)$.sim
    expect_equal(boot, boot_direct)
  }
  bootstrap_iid_model <- function(x) {
    x[["m"]] <- bootstrap_iid(x[["m"]])
    x
  }
  
  # Transformation of the component
  dcmp <- model(data, m = decomposition_model(
    feasts::STL(y), fable::RW(log(season_adjust) ~ drift())
  ))
  direct <- model(data, m = fable::RW(log(y) ~ drift()))
  expect_same_model(dcmp, direct)
  # hfitted() warns that it can't find a method for fits with several classes
  expect_equal(
    suppressWarnings(fitted(dcmp, h = 2))$.fitted,
    fitted(direct, h = 2)$.fitted
  )
  expect_equal(
    forecast(refit(dcmp, data[1:30,]), h = 2)$.mean,
    forecast(refit(direct, data[1:30,]), h = 2)$.mean
  )
  # Regressors of the component
  dcmp <- model(data, m = decomposition_model(
    feasts::STL(y), fable::TSLM(season_adjust ~ x)
  ))
  direct <- model(data, m = fable::TSLM(y ~ x))
  expect_same_model(dcmp, direct)
  expect_equal(glance(dcmp), glance(direct))
  expect_equal(tidy(dcmp), tidy(direct))
  
  # Interpolation with a transformed component
  gaps <- data
  gaps$y[10] <- NA
  dcmp <- model(data, m = decomposition_model(
    feasts::STL(y), fable::TSLM(log(season_adjust) ~ trend())
  ))
  direct <- model(data, m = fable::TSLM(log(y) ~ trend()))
  expect_equal(interpolate(dcmp, gaps), interpolate(direct, gaps))
  
  # Transformations of both the response and the component
  dcmp <- model(data, m = decomposition_model(
    feasts::STL(log(y)), fable::RW(log(season_adjust))
  ))
  direct <- model(data, m = fable::RW(log(log(y))))
  # Means of transformed distributions are approximated, so compare quantiles
  expect_equal(
    quantile(forecast(dcmp, h = 3)$y, 0.8),
    quantile(forecast(direct, h = 3)$y, 0.8)
  )
  expect_equal(fitted(dcmp)$.fitted, fitted(direct)$.fitted)
  
  # Seasonal data with a single model for every component
  data <- tsibble::as_tsibble(USAccDeaths)
  dcmp <- model(data, m = decomposition_model(
    feasts::STL(value), fable::RW(log(value) ~ drift())
  ))
  direct <- model(data, m = fable::RW(log(value) ~ drift()))
  expect_equal(forecast(dcmp, h = 3)$.mean, forecast(direct, h = 3)$.mean)
})

test_that("refit() and interpolate() with component model regressors", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")
  
  set.seed(1)
  data <- tsibble::tsibble(
    t = 1:60, y = 100 + cumsum(rnorm(60)), x = rnorm(60), index = t
  )
  data$y <- data$y + 3 * data$x
  train <- data[1:40,]
  future <- tsibble::tsibble(t = 61:63, x = c(0, 1, 2), index = t)
  gaps <- data
  gaps$y[10] <- NA
  
  expect_same_refit <- function(component, direct, ...) {
    dcmp <- model(train, m = decomposition_model(feasts::STL(y), component))
    direct <- model(train, m = direct)
    expect_equal(interpolate(dcmp, gaps), interpolate(direct, gaps))
    dcmp <- refit(dcmp, data, ...)
    direct <- refit(direct, data, ...)
    fc <- forecast(dcmp, future)
    fc_direct <- forecast(direct, future)
    expect_equal(fc$.mean, fc_direct$.mean)
    expect_equal(
      distributional::variance(fc$y), distributional::variance(fc_direct$y)
    )
    expect_equal(fitted(dcmp)$.fitted, fitted(direct)$.fitted)
    expect_equal(residuals(dcmp)$.resid, residuals(direct)$.resid)
  }
  
  for (reestimate in c(FALSE, TRUE)) {
    expect_same_refit(
      fable::TSLM(season_adjust ~ x), fable::TSLM(y ~ x),
      reestimate = reestimate
    )
    expect_same_refit(
      fable::TSLM(log(season_adjust) ~ x), fable::TSLM(log(y) ~ x),
      reestimate = reestimate
    )
    expect_same_refit(
      fable::ARIMA(log(season_adjust) ~ x + pdq(1, 1, 0)),
      fable::ARIMA(log(y) ~ x + pdq(1, 1, 0)),
      reestimate = reestimate
    )
  }
})

test_that("decomposition modelling with a failed single component model", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")
  
  data <- tsibble::tsibble(t = 1:20, y = rnorm(20), index = t)
  expect_warning(
    fit <- model(data, m = decomposition_model(
      feasts::STL(y), fable::TSLM(season_adjust ~ missing_variable)
    )),
    "error encountered"
  )
  expect_true(is_null_model(fit$m[[1]]))
  expect_equal(forecast(fit, h = 2)$.mean, c(NA_real_, NA_real_))
})
