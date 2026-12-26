context("test-xregs.R")

xreg_tsbl <- function(idx, ...) {
  tsibble::tsibble(t = idx, y = seq_along(idx), index = t, ...)
}

test_that("trend() knots and origin must match the index", {
  x <- xreg_tsbl(as.Date("2020-01-01") + 0:9)
  expect_equal(time_trend(x$t, origin = as.Date("2020-01-01"), interval = tsibble::interval(x))[, "trend"], 1:10)
  expect_equal(
    time_trend(x$t, knots = as.Date("2020-01-05"), origin = x$t[1], interval = tsibble::interval(x))[, 2],
    c(rep(0, 5), 1:5)
  )
  expect_error(time_trend(x$t, knots = "2020-01-05", interval = tsibble::interval(x)), "knots")
  expect_error(time_trend(x$t, origin = 18262, interval = tsibble::interval(x)), "origin")

  # Compatible classes are converted
  x <- xreg_tsbl(as.POSIXct("2020-01-01", tz = "UTC") + 3600*(0:9))
  expect_equal(time_trend(x$t, origin = as.Date("2020-01-01"), interval = tsibble::interval(x))[, "trend"], 1:10)
})

test_that("trend() accepts fractional knots for integer indices", {
  x <- xreg_tsbl(2000:2005)
  expect_equal(
    time_trend(x$t, knots = 2002.5, origin = x$t[1], interval = tsibble::interval(x))[, 2],
    c(0, 0, 0, 0.5, 1.5, 2.5)
  )
  expect_equal(time_trend(x$t, origin = 1999.5, interval = tsibble::interval(x))[, "trend"], 1.5:6.5)
})

test_that("trend() knots and origin must match a mixtime index's resolution", {
  skip_if_no_mixtime()
  x <- xreg_tsbl(mixtime::yearmonth(600:611))
  skip_if_not(
    inherits(tsibble::interval(x), "mixtime::mt_unit"),
    "tsibble intervals are not mixtime time units"
  )
  expect_equal(time_trend(x$t, origin = mixtime::yearmonth(600L), interval = tsibble::interval(x))[, "trend"], 1:12)
  expect_equal(
    time_trend(x$t, knots = mixtime::yearmonth(605L), origin = x$t[1], interval = tsibble::interval(x))[, 2],
    c(rep(0, 6), 1:6)
  )
  expect_error(
    time_trend(x$t, origin = mixtime::date(as.Date("2020-01-01")), interval = tsibble::interval(x)),
    "same time resolution"
  )
})

test_that("trend() is proportional to elapsed time for irregular data", {
  x <- xreg_tsbl(c(1, 3, 4, 9), regular = FALSE)
  expect_equal(time_trend(x$t, origin = 1, interval = tsibble::interval(x))[, "trend"], c(1, 3, 4, 9))
  expect_equal(time_trend(x$t, knots = 4, origin = 1, interval = tsibble::interval(x))[, 2], c(0, 0, 0, 5))
  
  x <- xreg_tsbl(as.Date("2020-01-01") + c(0, 2, 3, 8), regular = FALSE)
  expect_equal(time_trend(x$t, origin = x$t[1], interval = tsibble::interval(x))[, "trend"], c(1, 3, 4, 9))
  
  # A single observation has no known interval
  x <- xreg_tsbl(as.Date("2020-01-01"))
  expect_equal(unname(time_trend(x$t, origin = x$t[1], interval = tsibble::interval(x))[, "trend"]), 1)
})

test_that("trend() origin is set for each series and dataset", {
  skip_if_not_installed("fable")

  spec <- fable::TSLM(value ~ trend())
  annual <- tsibble::tsibble(year = 2001:2020, value = 2 * (1:20), index = year)
  fit_month <- model(us_deaths, spec)
  # A later dataset with a different index class uses its own origin
  expect_no_error(fit_year <- model(annual, spec))
  expect_identical(attr(fit_year[[1]][[1]], "origin"), 2001L)
  expect_identical(attr(fit_month[[1]][[1]], "origin"), us_deaths$index[1])
  expect_equal(tidy(fit_year)$estimate, c(0, 2))

  # Series starting at different times are each forecast with their own origin
  lung_deaths_ragged <- lung_deaths_long_tr %>%
    dplyr::filter(key == "mdeaths" | index >= tsibble::yearmonth("1975 Jan"))
  fit <- model(lung_deaths_ragged, lm = spec)
  fc <- forecast(fit, h = 6)
  for (k in c("mdeaths", "fdeaths")) {
    series <- dplyr::filter(lung_deaths_ragged, key == k)
    fc_k <- forecast(model(series, lm = fable::TSLM(value ~ trend())), h = 6)
    expect_equal(dplyr::filter(fc, key == k)$.mean, fc_k$.mean)
    expect_equal(
      attr(dplyr::filter(fit, key == k)$lm[[1]], "origin"),
      series$index[1]
    )
  }
})

test_that("fourier(origin) is deprecated and ignored", {
  x <- xreg_tsbl(as.Date("2020-01-01") + 0:13)
  fourier <- common_xregs$fourier
  environment(fourier) <- list2env(list(self = list(data = x)), parent = environment(fourier))
  expected <- fourier(period = 7, K = 2)
  lifecycle::expect_deprecated(
    res <- fourier(period = 7, K = 2, origin = x$t[3])
  )
  expect_equal(res, expected)
})

new_xreg_contrast_model <- function(formula, default_intercept = TRUE, ...) {
  cls <- new_model_class(
    model = "xreg contrast test model",
    train = function(.data, specials, ...) {
      structure(list(xreg = specials$xreg[[1]]), class = "xreg_contrast_fit")
    },
    specials = new_specials(
      xreg = special_xreg(default_intercept = default_intercept),
      .required_specials = "xreg"
    )
  )
  new_model_definition(cls, !!enquo(formula), ...)
}

registerS3method("forecast", "xreg_contrast_fit", function(object, new_data, specials, ...) {
  # Encode design matrix columns as a deterministic weighted sum so any
  # contrast or column misalignment shifts the forecast mean.
  mm <- specials$xreg[[1]]
  weights <- seq_len(ncol(mm)) * 10
  distributional::dist_degenerate(drop(mm %*% weights))
})

registerS3method("generate", "xreg_contrast_fit", function(x, new_data, specials, ...) {
  mm <- specials$xreg[[1]]
  weights <- seq_len(ncol(mm)) * 10
  dplyr::mutate(new_data, .sim = as.numeric(mm %*% weights))
})

registerS3method("refit", "xreg_contrast_fit", function(object, new_data, specials, ...) {
  object$xreg <- specials$xreg[[1]]
  object
})

registerS3method("stream", "xreg_contrast_fit", function(object, new_data, specials, ...) {
  object$xreg <- specials$xreg[[1]]
  object
})

registerS3method("interpolate", "xreg_contrast_fit", function(object, new_data, specials, ...) {
  mm <- specials$xreg[[1]]
  weights <- seq_len(ncol(mm)) * 10
  miss <- is.na(new_data$y)
  new_data$y[miss] <- drop(mm[miss, , drop = FALSE] %*% weights)
  new_data
})

registerS3method("IRF", "xreg_contrast_fit", function(x, new_data, specials, ...) {
  mm <- specials$xreg[[1]]
  weights <- seq_len(ncol(mm)) * 10
  dplyr::mutate(new_data, .irf = as.numeric(mm %*% weights))
})

test_that("special_xreg() preserves levels and contrasts for non-factor regressors", {
  df <- tsibble::tsibble(
    t = 1:6,
    y = 1:6,
    grp = c("a", "a", "b", "b", "c", "c"),
    index = t
  )
  fit <- estimate(df, new_xreg_contrast_model(y ~ grp))
  expected_mm <- model.matrix(~ factor(c("a", "b", "c"), levels = c("a", "b", "c")))
  expected_weights <- c(10, 20, 30)

  # Single unique character level in new_data (previously errored)
  nd_single <- tsibble::tsibble(t = 7:8, grp = c("b", "b"), index = t)
  fc_single <- forecast(fit, new_data = nd_single)
  expect_equal(mean(fc_single), rep(sum(expected_mm[2, ] * expected_weights), 2))

  # Subset missing the reference level (previously misaligned contrasts)
  nd_subset <- tsibble::tsibble(t = 7:8, grp = c("b", "c"), index = t)
  fc_subset <- forecast(fit, new_data = nd_subset)
  expect_equal(mean(fc_subset), as.numeric(expected_mm[2:3, ] %*% expected_weights))

  # Works consistently across generate(), refit(), stream(), interpolate(), and IRF()
  gen <- generate(fit, new_data = nd_subset, times = 1)
  expect_equal(gen$.sim, as.numeric(expected_mm[2:3, ] %*% expected_weights))

  refitted <- refit(fit, new_data = dplyr::mutate(nd_single, y = 7:8))
  expect_identical(colnames(refitted$fit$xreg), c("(Intercept)", "grpb", "grpc"))
  expect_equivalent(refitted$fit$xreg, expected_mm[c(2, 2), ])

  streamed <- stream(fit, new_data = dplyr::mutate(nd_single, y = 7:8))
  expect_identical(colnames(streamed$fit$xreg), c("(Intercept)", "grpb", "grpc"))
  expect_equivalent(streamed$fit$xreg, expected_mm[c(2, 2), ])

  interp <- interpolate(fit, new_data = dplyr::mutate(nd_subset, y = c(NA_real_, 8)))
  expect_equal(interp$y, c(sum(expected_mm[2, ] * expected_weights), 8))

  irf_res <- IRF(fit, new_data = nd_subset)
  expect_equal(irf_res$.irf, as.numeric(expected_mm[2:3, ] %*% expected_weights))

  # Unseen character levels error rather than misaligning
  nd_unseen <- tsibble::tsibble(t = 7:9, grp = c("b", "c", "d"), index = t)
  expect_error(forecast(fit, new_data = nd_unseen), "new level")

  # Type mismatches error clearly
  nd_numeric <- tsibble::tsibble(t = 7:8, grp = c(1, 2), index = t)
  expect_error(forecast(fit, new_data = nd_numeric), "fitted with type")
})

test_that("special_xreg() preserves contrasts, inline factors, predvars, and series isolation", {
  df <- tsibble::tsibble(
    t = 1:6,
    y = 1:6,
    grp = c("a", "a", "b", "b", "c", "c"),
    flag = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE),
    x = 1:6,
    index = t
  )

  # Training contrasts are preserved even if options("contrasts") changes
  old_opts <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old_opts), add = TRUE)
  fit_sum <- estimate(df, new_xreg_contrast_model(y ~ grp + flag))
  expected_sum <- model.matrix(~ grp + flag, data = transform(df, grp = factor(grp)))
  options(contrasts = c("contr.treatment", "contr.poly"))
  nd <- tsibble::tsibble(t = 7:8, grp = c("b", "b"), flag = c(TRUE, FALSE), index = t)
  fc_sum <- forecast(fit_sum, new_data = nd)
  expect_equal(mean(fc_sum), as.numeric(expected_sum[c(4, 3), ] %*% (seq_len(ncol(expected_sum)) * 10)))

  # Inline factor() and poly() predvars work with single-level / small new_data
  fit_inline <- estimate(df, new_xreg_contrast_model(y ~ factor(x) + poly(x, 2)))
  nd_inline <- tsibble::tsibble(t = 7:8, x = c(2, 5), index = t)
  fc_inline <- forecast(fit_inline, new_data = nd_inline)
  mf_inline <- model.frame(~ factor(x) + poly(x, 2), data = df)
  expected_inline <- model.matrix(terms(mf_inline), model.frame(terms(mf_inline), nd_inline, xlev = stats::.getXlevels(terms(mf_inline), mf_inline)))
  expect_equal(mean(fc_inline), as.numeric(expected_inline %*% (seq_len(ncol(expected_inline)) * 10)))

  # Multi-series mable sharing one model definition does not leak levels across series
  df_multi <- tsibble::tsibble(
    t = rep(1:4, 2),
    series = rep(c("s1", "s2"), each = 4),
    y = 1:8,
    grp = c("a", "a", "b", "b", "b", "b", "c", "c"),
    index = t,
    key = series
  )
  mbl <- model(df_multi, m = new_xreg_contrast_model(y ~ grp))
  nd_multi <- tsibble::tsibble(
    t = c(5, 5),
    series = c("s1", "s2"),
    grp = c("b", "b"),
    index = t,
    key = series
  )
  fc_multi <- forecast(mbl, new_data = nd_multi)
  # s1 has levels (a, b) so "b" is grpb = 1 -> 10 + 20 = 30
  # s2 has levels (b, c) so "b" is reference (0) -> 10 + 0 = 10
  expect_equal(fc_multi$.mean, c(30, 10))
})

test_that("special_xreg() remains compatible with fits lacking xreg attribute", {
  df <- tsibble::tsibble(t = 1:6, y = 1:6, x = 1:6, index = t)
  fit <- estimate(df, new_xreg_contrast_model(y ~ x))
  attr(fit, "xreg") <- NULL
  fc <- forecast(fit, new_data = tsibble::tsibble(t = 7:8, x = 7:8, index = t))
  expect_equal(mean(fc), c(10 + 20 * 7, 10 + 20 * 8))
})
