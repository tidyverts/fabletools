test_that("gaps found when nesting series match tsibble::has_gaps()", {
  dt <- tsibble::tsibble(
    k = rep(c("a", "b", "c", "d"), c(6, 5, 4, 1)),
    t = tsibble::yearquarter("2000 Q1") + c(0:5, 0, 1, 3, 4, 5, 0, 4, 8, 12, 0),
    y = 1, key = k, index = t
  )
  dt <- dt[sample(nrow(dt)), ]
  series <- nest_keys(dt, "data", gaps = TRUE)$data
  expect_identical(
    vapply(series, attr, logical(1L), "gaps"),
    vapply(series, function(x) {
      attr(x, "gaps") <- NULL
      tsibble::has_gaps(x)$.gaps
    }, logical(1L))
  )

  # Fractional time steps are left to tsibble::has_gaps()
  dt <- tsibble::tsibble(
    t = as.POSIXct("2020-01-01", tz = "UTC") + c(0:9, 11) * 0.1, y = 1, index = t
  )
  expect_null(attr(nest_keys(dt, "data", gaps = TRUE)$data[[1]], "gaps"))
})

test_that("check_gaps() uses the gaps found by model()", {
  dt <- tsibble::tsibble(t = c(1, 2, 4), y = 1, index = t)
  expect_error(check_gaps(dt), "implicit gaps")
  attr(dt, "gaps") <- FALSE
  expect_silent(check_gaps(dt))

  checked <- NULL
  check_model <- new_model_class(
    "check model",
    train = function(.data, specials, ...) structure(list(), class = "check_model"),
    check = function(.data) {
      checked <<- c(checked, attr(.data, "gaps"))
      check_gaps(.data)
    }
  )
  dt <- tsibble::tsibble(
    k = rep(c("a", "b"), each = 3), t = c(1, 2, 3, 1, 2, 4), y = 1,
    key = k, index = t
  )
  expect_warning(
    fit <- model(dt, m = new_model_definition(check_model, y)),
    "implicit gaps"
  )
  expect_identical(checked, c(FALSE, TRUE))
  expect_null(attr(fit$m[[1]]$data, "gaps"))
})
