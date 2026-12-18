test_that("fitted() returns a fable of fitted distributions", {
  fit <- model(us_deaths, dist = MEAN_DIST(value), point = MEAN_POINT(value))
  fits <- expect_no_warning(fitted(fit))
  expect_s3_class(fits, "fbl_ts")
  expect_named(fits, c(".model", "index", "value", ".fitted"))
  expect_identical(distribution_var(fits), "value")
  expect_identical(response_vars(fits), "value")

  # Untransformed fitted values are the same whether models give their
  # distributions or not
  dist <- filter(fits, .model == "dist")
  point <- filter(fits, .model == "point")
  expect_equal(dist$.fitted, rep(mean(us_deaths$value), 72))
  expect_equal(point$.fitted, dist$.fitted)
  expect_equal(mean(dist$value), dist$.fitted)
  expect_equal(distributional::variance(dist$value), rep(var(us_deaths$value), 72))

  # Point fitted values are point masses
  expect_equal(unique(stats::family(point$value)), "degenerate")
  expect_equal(mean(point$value), point$.fitted)
  expect_equal(distributional::variance(point$value), rep(0, 72))

  # Fitted values of a model
  mdl_fits <- fitted(fit$dist[[1]])
  expect_named(mdl_fits, c("index", "value", ".fitted"))
  expect_equal(mdl_fits$.fitted, dist$.fitted)

  # Residuals and accuracy are the same
  resid <- residuals(fit, type = "response")
  expect_equal(
    resid$.resid[resid$.model == "dist"], resid$.resid[resid$.model == "point"]
  )
  expect_equal(residuals(fit)$.resid, resid$.resid)
  acc <- accuracy(fit)
  expect_equal(acc[1, -1], acc[2, -1])
})

test_that("fitted() output works with fable tools", {
  fit <- model(us_deaths, dist = MEAN_DIST(value), point = MEAN_POINT(value))
  fits <- fitted(fit)

  intervals <- hilo(fits, 95)$`95%`
  expect_s3_class(intervals, "hilo")
  expect_true(all(intervals$upper[fits$.model == "dist"] > fits$.fitted[fits$.model == "dist"]))
  expect_equal(intervals$upper[fits$.model == "point"], fits$.fitted[fits$.model == "point"])

  # The accuracy of the fitted values is that of the models
  acc <- accuracy(fits, us_deaths, measures = list(ME = ME, RMSE = RMSE, CRPS = CRPS))
  acc_mdl <- accuracy(fit, measures = list(ME = ME, RMSE = RMSE, CRPS = CRPS))
  expect_equal(acc$ME, acc_mdl$ME)
  expect_equal(acc$RMSE, acc_mdl$RMSE)
  expect_equal(acc$CRPS, acc_mdl$CRPS)

  # dplyr verbs keep the fable
  expect_s3_class(filter(fits, .model == "dist"), "fbl_ts")
  expect_named(select(fits, .model, index, value), c(".model", "index", "value"))
})

test_that("in-sample distribution accuracy uses the fitted distributions", {
  fit <- model(us_deaths, dist = MEAN_DIST(value), point = MEAN_POINT(value))
  measures <- list(
    MAE = MAE, CRPS = CRPS, winkler = winkler_score, coverage = interval_coverage
  )
  acc <- expect_no_warning(accuracy(fit, measures = measures))
  expect_false(anyNA(acc[c("MAE", "CRPS", "winkler", "coverage")]))
  # The CRPS of a point mass is its absolute error, and it covers nothing
  expect_equal(acc$CRPS[acc$.model == "point"], acc$MAE[acc$.model == "point"])
  expect_equal(acc$coverage[acc$.model == "point"], 0)
  expect_lt(acc$CRPS[acc$.model == "dist"], acc$MAE[acc$.model == "dist"])
  expect_gt(acc$coverage[acc$.model == "dist"], 0.8)
})

test_that("fitted values of transformed responses are means", {
  fit <- model(us_deaths, dist = MEAN_DIST(log(value)), point = MEAN_POINT(log(value)))
  # Models giving point values warn that they're medians, once per call
  expect_warning(fits <- fitted(fit), class = "fabletools_fitted_median") |>
    expect_no_warning()
  dist <- filter(fits, .model == "dist")
  point <- filter(fits, .model == "point")

  mdl <- fit$dist[[1]]$fit
  lnorm <- distributional::dist_transformed(
    distributional::dist_normal(mdl$mu, sqrt(mdl$sigma[1])), exp, log
  )
  expect_equal(dist$.fitted, rep(mean(lnorm), 72))
  expect_equal(dist$.fitted, mean(dist$value))
  expect_equal(point$.fitted, rep(exp(unname(mdl$mu)), 72))
  expect_equal(median(dist$value), point$.fitted)
  # The same as the mean forecast from the same origin
  expect_equal(dist$.fitted[1], forecast(select(fit, dist), h = 1)$.mean)

  # Innovation residuals use the model scale fitted values
  innov <- suppress_fitted_median(residuals(fit))
  expect_equal(innov$.resid[innov$.model == "dist"], log(us_deaths$value) - mdl$mu)
  expect_equal(innov$.resid[innov$.model == "dist"], innov$.resid[innov$.model == "point"])

  # Response residuals use the means
  expect_warning(resid <- residuals(fit, type = "response"), class = "fabletools_fitted_median") |>
    expect_no_warning()
  expect_equal(resid$.resid[resid$.model == "dist"], us_deaths$value - dist$.fitted)
  expect_equal(resid$.resid[resid$.model == "point"], us_deaths$value - point$.fitted)

  # accuracy() warns once
  expect_warning(
    acc <- accuracy(fit, measures = list(ME = ME, CRPS = CRPS)),
    class = "fabletools_fitted_median"
  ) |>
    expect_no_warning()
  expect_equal(acc$ME, c(mean(us_deaths$value - dist$.fitted), mean(us_deaths$value - point$.fitted)))

  # The warning names the models giving medians
  expect_warning(fitted(fit), "MEAN_POINT")
  expect_no_warning(fitted(select(fit, dist)))
})

test_that("fitted values with time-varying transformation parameters", {
  dt <- mutate(us_deaths, lambda = rep(c(0.2, 0.5), 36))
  fit <- model(dt, dist = MEAN_DIST(box_cox(resp(value), lambda)))
  fits <- fitted(fit)
  mdl <- fit$dist[[1]]$fit
  expect_equal(fits$.fitted, mean(fits$value))
  # The same as the mean forecasts with the same parameters
  fc <- forecast(fit, new_data = mutate(new_data(dt, 2), lambda = c(0.2, 0.5)))
  expect_equal(fits$.fitted[1:2], fc$.mean)

  innov <- residuals(fit)$.resid
  expect_equal(innov, box_cox(dt$value, dt$lambda) - mdl$mu)
})

test_that("fitted values with missing values", {
  skip_if_not_installed("fable")
  fit <- model(us_deaths, naive = fable::NAIVE(value), log = fable::NAIVE(log(value)))
  fits <- suppress_fitted_median(fitted(fit))
  naive <- filter(fits, .model == "naive")
  expect_true(is.na(naive$.fitted[1]))
  expect_true(is.na(mean(naive$value[1])))
  expect_equal(naive$.fitted[-1], us_deaths$value[-72])
  expect_equal(mean(naive$value), naive$.fitted)
  log <- filter(fits, .model == "log")
  expect_equal(log$.fitted, naive$.fitted)

  acc <- suppress_fitted_median(accuracy(fit, measures = list(MAE = MAE, CRPS = CRPS)))
  expect_equal(acc$CRPS, acc$MAE)
})

test_that("legacy models with transformed responses warn that fitted values are medians", {
  skip_if_not_installed("fable")
  fit <- model(us_deaths, lm = fable::TSLM(log(value) ~ trend()), ets = fable::ETS(value))
  expect_warning(fits <- fitted(fit), class = "fabletools_fitted_median") |>
    expect_no_warning()
  expect_equal(unique(stats::family(fits$value)), "degenerate")
  expect_equal(mean(fits$value), fits$.fitted)
  expect_no_warning(fitted(select(fit, ets)))
  expect_warning(accuracy(fit), class = "fabletools_fitted_median") |>
    expect_no_warning()
  expect_warning(residuals(fit, type = "response"), class = "fabletools_fitted_median") |>
    expect_no_warning()
  # Innovation residuals don't use the back-transformed fitted values
  expect_no_warning(residuals(fit))
})

test_that("multi-step fitted distributions", {
  skip_if_not_installed("fable")
  data <- tsibble::tsibble(t = 1:20, y = 10 + sin(1:20), index = t)

  # From the refit() fallback, which keeps the forecast distributions
  fit <- model(data, m = fable::RW(log(y)))
  fits <- fitted(fit, h = 2)
  expect_true(all(is.na(fits$.fitted[1:2])))
  expect_equal(fits$.fitted, mean(fits$y))
  expect_gt(distributional::variance(fits$y[5]), 0)
  fc <- forecast(refit(fit, data[1:5,]), h = 2)
  expect_equal(fits$.fitted[7], fc$.mean[2])

  # From a model's hfitted() method, which gives points
  fit <- model(data, m = fable::ETS(log(y) ~ error("A") + trend("N") + season("N")))
  expect_warning(fits <- fitted(fit, h = 2), class = "fabletools_fitted_median")
  expect_equal(unique(stats::family(fits$y[-1])), "degenerate")
  expect_equal(fits$.fitted, mean(fits$y))
})

test_that("hfitted() methods can return distributions", {
  data <- tsibble::tsibble(t = 1:10, y = as.numeric(1:10), index = t)
  fit <- model(data, m = MEAN_DIST(log(y)))
  registerS3method(
    "hfitted", "mean_dist",
    function(object, h, ...) distributional::dist_normal(rep(h, 10), 1),
    envir = asNamespace("fabletools")
  )
  on.exit(rm("hfitted.mean_dist", envir = get(".__S3MethodsTable__.", asNamespace("fabletools"))))
  fits <- expect_no_warning(fitted(fit, h = 2))
  lnorm <- distributional::dist_transformed(distributional::dist_normal(2, 1), exp, log)
  expect_equal(fits$.fitted, rep(mean(lnorm), 10))
  expect_equal(fits$.fitted, mean(fits$y))
})

test_that("multivariate fitted distributions", {
  fit <- model(lung_deaths_wide, dist = MEAN_DIST(vars(mdeaths, fdeaths)))
  fits <- fitted(fit)
  expect_s3_class(fits, "fbl_ts")
  expect_named(fits, c(".model", "index", ".distribution", ".fitted"))
  expect_identical(distribution_var(fits), ".distribution")
  expect_identical(response_vars(fits), c("mdeaths", "fdeaths"))
  expect_true(is.matrix(fits$.fitted))
  expect_equal(colnames(fits$.fitted), c("mdeaths", "fdeaths"))
  expect_equal(
    unname(fits$.fitted[1,]),
    unname(colMeans(as.data.frame(lung_deaths_wide)[c("mdeaths", "fdeaths")]))
  )

  resid <- residuals(fit, type = "response")
  expect_equal(resid$mdeaths, lung_deaths_wide$mdeaths - fits$.fitted[, "mdeaths"])
  acc <- accuracy(fit)
  expect_equal(as.character(acc$.response), c("mdeaths", "fdeaths"))
  expect_false(anyNA(acc$RMSE))
})

test_that("multivariate fitted values of models giving points", {
  skip_if_no_mv_degenerate()
  fit <- model(lung_deaths_wide, point = MEAN_POINT(vars(mdeaths, fdeaths)))
  fits <- fitted(fit)
  expect_named(fits, c(".model", "index", ".distribution", ".fitted"))
  expect_equal(colnames(fits$.fitted), c("mdeaths", "fdeaths"))
  # Multivariate point masses at the fitted values
  expect_equal(length(fits$.distribution), NROW(lung_deaths_wide))
  expect_equal(mean(fits$.distribution), fits$.fitted)
  expect_equal(
    distributional::variates(fits$.distribution),
    c("mdeaths", "fdeaths")
  )

  # Transformed multivariate distributions give point masses with a warning
  fit <- model(lung_deaths_wide, dist = MEAN_DIST(vars(log(mdeaths), fdeaths)))
  expect_warning(fits <- fitted(fit), class = "fabletools_fitted_median")
  mdl <- fit$dist[[1]]$fit
  expect_equal(unname(fits$.fitted[1,]), unname(c(exp(mdl$mu[1]), mdl$mu[2])))
  expect_equal(mean(fits$.distribution), fits$.fitted)
})

test_that("mables mixing models giving distributions and points", {
  skip_if_not_installed("fable")
  fit <- model(
    us_deaths, dist = MEAN_DIST(log(value)), ets = fable::ETS(value),
    lm = fable::TSLM(log(value) ~ trend())
  )
  expect_warning(fits <- fitted(fit), "`TSLM`") |>
    expect_no_warning()
  expect_equal(fits$.fitted, mean(fits$value))
  expect_equal(unique(stats::family(fits$value[fits$.model == "lm"])), "degenerate")

  resid <- suppress_fitted_median(residuals(fit, type = "response"))
  expect_equal(resid$.resid, rep(us_deaths$value, 3) - fits$.fitted)

  acc <- suppress_fitted_median(
    accuracy(fit, measures = list(point_accuracy_measures, distribution_accuracy_measures))
  )
  expect_equal(acc$.model, c("dist", "ets", "lm"))
  expect_false(anyNA(acc$CRPS))
  expect_equal(acc$CRPS[2:3], acc$MAE[2:3])
})

test_that("fitted values of decomposition and conditional models pass through distributions", {
  skip_if_not_installed("feasts")
  set.seed(1)
  # A single component (the seasonally adjusted series) is modelled directly
  data <- tsibble::tsibble(t = 1:50, y = 50 + cumsum(rnorm(50)), index = t)
  fit <- model(
    data,
    dcmp = decomposition_model(feasts::STL(y), MEAN_DIST(log(season_adjust))),
    direct = MEAN_DIST(log(y))
  )
  fits <- expect_no_warning(fitted(fit))
  expect_equal(fits$.fitted, mean(fits$y))
  dcmp <- filter(fits, .model == "dcmp")
  # The fitted distribution of the component model, on the response's scale
  expect_equal(dcmp$.fitted, filter(fits, .model == "direct")$.fitted)
  expect_gt(distributional::variance(dcmp$y[1]), 0)

  # Legacy component models give point masses
  fit <- model(
    data,
    dcmp = decomposition_model(feasts::STL(y), MEAN_POINT(log(season_adjust)))
  )
  expect_warning(fits <- fitted(fit), class = "fabletools_fitted_median")
  expect_equal(unique(stats::family(fits$y)), "degenerate")

  # Conditional models give the fitted values of their output
  data$x <- rnorm(50)
  fit <- model(data, cond = cbind(y = MEAN_DIST(log(y) ~ x), x = MEAN_DIST(x)))
  expect_s3_class(fit$cond, "mdl_df")
  fits <- expect_no_warning(fitted(fit))
  expect_equal(unique(fits$.model), "cond")
  direct <- fitted(model(data, MEAN_DIST(log(y))))
  expect_equal(fits$.fitted, direct$.fitted)
  expect_gt(distributional::variance(fits$y[1]), 0)
})

test_that("fitted values of combinations are point masses", {
  fit <- model(us_deaths, a = MEAN_DIST(value), b = MEAN_DIST(log(value))) |>
    mutate(avg = (a + b) / 2)
  fits <- fitted(select(fit, avg))
  expect_equal(unique(stats::family(fits$value)), "degenerate")
  expect_equal(
    fits$.fitted,
    (fitted(select(fit, a))$.fitted + fitted(select(fit, b))$.fitted) / 2
  )
})

test_that("fitted values of empty mables and missing models", {
  fit <- model(us_deaths, dist = MEAN_DIST(log(value)))
  empty <- fitted(fit[0,])
  expect_s3_class(empty, "fbl_ts")
  expect_identical(NROW(empty), 0L)
  expect_named(empty, names(fitted(fit)))

  mbl <- model(lung_deaths_long, a = MEAN_DIST(value), b = MEAN_POINT(value))
  res <- dplyr::bind_rows(mbl[1,], mbl[2, c("key", "a")])
  fits <- fitted(res)
  expect_s3_class(fits, "fbl_ts")
  is_missing <- fits$key == res$key[2] & fits$.model == "b"
  expect_true(all(is.na(fits$.fitted[is_missing])))
  expect_false(anyNA(fits$.fitted[!is_missing]))
})
