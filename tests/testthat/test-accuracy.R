context("test-accuracy")

test_that("accuracy() hints", {
  skip_if_not_installed("fable")
  expect_error(
    accuracy(mbl, us_deaths),
    "To compute forecast accuracy, you'll need to compute the forecasts first.",
    fixed = TRUE
  )
})

test_that("In-sample accuracy", {
  skip_if_not_installed("fable")

  # Models giving fitted points have point mass fitted distributions
  acc_int <- expect_no_warning(accuracy(mbl, measures = interval_accuracy_measures))
  expect_false(is.na(acc_int[["winkler"]]))

  acc <- accuracy(mbl)
  expect_equal(acc$.type, "Training")
  expect_equal(dim(acc), c(1,10))
  expect_true(!any(map_lgl(acc, compose(any, is.na))))
  expect_equal(
    as.list(acc),
    as_tibble(augment(mbl)) %>%
      group_by(.model) %>%
      summarise(.type = "Training", ME = mean(.resid), RMSE = sqrt(mean(.resid^2)),
                MAE = mean(abs(.resid)), MPE = mean(.resid/value*100),
                MAPE = mean(abs(.resid/value)*100),
                MASE = MASE(.resid, value, .period = 12),
                RMSSE = RMSSE(.resid, value, .period = 12),
                ACF1 = ACF1(.resid)) %>%
      as.list()
  )

  acc_multi <- accuracy(mbl_multi)
  expect_equal(acc_multi$key, c("fdeaths", "mdeaths"))
  expect_equal(dim(acc_multi), c(2,11))
  expect_true(!any(map_lgl(acc_multi, compose(any, is.na))))

  acc_complex <- accuracy(mbl_complex)
  expect_equal(acc_complex$key, rep(c("fdeaths", "mdeaths"), each = 2))
  expect_equal(acc_complex$.model, rep(c("ets", "lm"), 2))
  expect_equal(dim(acc_complex), c(4,11))
  expect_equal(acc_complex[c(1,3), -2], acc_multi[,-2])
  expect_true(!any(map_lgl(acc_complex, compose(any, is.na))))
})

test_that("In-sample accuracy of multivariate models", {
  skip_if_not_installed("fable")
  skip_if_no_mv_degenerate()
  acc_mv <- accuracy(mbl_mv)
  expect_equal(
    acc_mv$.response,
    factor(c("mdeaths", "fdeaths"), levels = unique(c("mdeaths", "fdeaths")))
  )
  expect_true(!any(map_lgl(acc_mv, compose(any, is.na))))
})


test_that("Out-of-sample accuracy", {
  skip_if_not_installed("fable")

  expect_warning(
    accuracy(fbl, utils::head(us_deaths)),
    "12 observations are missing between 1978 Jan and 1978 Dec"
  )

  acc <- accuracy(fbl, us_deaths)
  expect_equal(acc$.type, "Test")
  expect_equal(dim(acc), c(1,10))
  expect_true(!any(map_lgl(acc, compose(any, is.na))))
  expect_equal(
    as.list(acc),
    as_tibble(fbl) %>%
      mutate(
        actual = semi_join(us_deaths, fbl, by = "index")$value,
        .resid = actual - mean(value)
      ) %>%
      group_by(.model) %>%
      summarise(.type = "Test", ME = mean(.resid), RMSE = sqrt(mean(.resid^2)),
                MAE = mean(abs(.resid)), MPE = mean(.resid/actual*100),
                MAPE = mean(abs(.resid/actual)*100),
                MASE = MASE(.resid, us_deaths_tr$value, .period = 12), 
                RMSSE = RMSSE(.resid, us_deaths_tr$value, .period = 12), 
                ACF1 = ACF1(.resid)) %>%
      as.list()
  )

  acc <- accuracy(fbl, us_deaths, measures = list(interval_accuracy_measures, distribution_accuracy_measures))
  expect_equal(acc$.type, "Test")
  expect_equal(colnames(acc), c(".model", ".type", "winkler", "pinball", "scaled_pinball", "coverage", "percentile", "CRPS"))
  expect_true(!any(map_lgl(acc, compose(any, is.na))))

  acc_multi <- accuracy(fbl_multi, lung_deaths_long)
  expect_equal(acc_multi$key, c("fdeaths", "mdeaths"))
  expect_equal(dim(acc_multi), c(2,11))
  expect_true(!any(map_lgl(acc_multi, compose(any, is.na))))

  acc_complex <- accuracy(fbl_complex, lung_deaths_long)

  expect_equal(acc_complex$key, rep(c("fdeaths", "mdeaths"), 2))
  expect_equal(acc_complex$.model, rep(c("ets", "lm"), each = 2))
  expect_equal(dim(acc_complex), c(4,11))
  expect_equal(acc_complex[1:2, -(1:2)], acc_multi[,-(1:2)])
  expect_true(!any(map_lgl(acc_complex, compose(any, is.na))))

  acc_mv <- accuracy(fbl_mv, lung_deaths_wide)
  expect_equal(
    acc_mv$.response,
    c("fdeaths", "mdeaths")
  )
  expect_true(!any(map_lgl(acc_mv, compose(any, is.na))))
})

test_that("interval_coverage()", {
  dist <- distributional::dist_normal(mu = c(0, 0, 10, 10), sigma = c(1, 1, 2, 2))
  # 95% intervals: [-1.96, 1.96], [-1.96, 1.96], [6.08, 13.92], [6.08, 13.92]
  actual <- c(0, 2.5, 13, 5)
  expect_equal(interval_coverage(dist, actual), 0.5)
  # 80% intervals: [-1.28, 1.28], [-1.28, 1.28], [7.44, 12.56], [7.44, 12.56]
  expect_equal(interval_coverage(dist, actual, level = 80), 0.25)

  # Bounds are inclusive
  bounds <- hilo(distributional::dist_normal(0, 1), 95)
  expect_equal(
    interval_coverage(distributional::dist_normal(c(0, 0), 1), c(bounds$lower, bounds$upper)),
    1
  )

  # Missing values
  expect_equal(interval_coverage(dist, c(0, NA, 13, 5)), 2/3)
  expect_true(is.na(interval_coverage(dist, c(0, NA, 13, 5), na.rm = FALSE)))

  # Within accuracy()
  skip_if_not_installed("fable")
  acc <- accuracy(fbl, us_deaths, measures = list(coverage = interval_coverage))
  expect_equal(colnames(acc), c(".model", ".type", "coverage"))
  expect_true(acc$coverage >= 0 && acc$coverage <= 1)
  acc_int <- accuracy(fbl, us_deaths, measures = interval_accuracy_measures)
  expect_equal(acc_int$coverage, acc$coverage)
})


test_that("Extra arguments to accuracy measures must have length 1", {
  dist <- distributional::dist_normal(0, 1)
  expect_error(interval_coverage(dist, 0, level = c(80, 95)), "single number")
  expect_error(winkler_score(dist, 0, level = c(80, 95)), "single number")

  skip_if_not_installed("fable")
  expect_error(
    accuracy(fbl_multi, lung_deaths_long, measures = interval_accuracy_measures, level = c(80, 95)),
    "`level` has length 2"
  )
  expect_error(
    accuracy(mbl, measures = interval_accuracy_measures, level = c(80, 95)),
    "`level` has length 2"
  )
  acc <- accuracy(fbl_multi, lung_deaths_long, measures = list(coverage = interval_coverage), level = 80)
  expect_identical(NROW(acc), 2L)
})

test_that("CRPS() is exact for sample and normal distributions (#446)", {
  crps_sample <- function(x, y) mean(abs(x - y)) - mean(abs(outer(x, x, "-")))/2
  crps_std_normal <- function(z) z*(2*pnorm(z) - 1) + 2*dnorm(z) - 1/sqrt(pi)
  x <- list(c(3, -1, 4, 1, 5), c(9, 2, 6))
  y <- c(2, 4)
  samples <- distributional::dist_sample(x)
  expect_equal(CRPS(samples, y), mean(mapply(crps_sample, x, y)))
  
  mixed <- c(distributional::dist_normal(), samples, distributional::dist_missing())
  expect_equal(
    CRPS(mixed, c(0.5, y, 1)),
    mean(c(crps_std_normal(0.5), mapply(crps_sample, x, y)))
  )
})

test_that("percentile_score() respects na.rm", {
  dist <- distributional::dist_normal(0:2)
  expect_equal(percentile_score(dist, c(1, NA, 2)), percentile_score(dist[-2], c(1, 2)))
  expect_true(is.na(percentile_score(dist, c(1, NA, 2), na.rm = FALSE)))
})
