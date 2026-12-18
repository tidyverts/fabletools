# With a single component model, fitted(h = 2) of a decomposition model should
# match modelling the data directly with that model.
test_that("multi-step fitted values of a decomposition use hfitted() methods", {
  skip_if_not_installed("fable")
  skip_if_not_installed("feasts")
  
  set.seed(1)
  data <- tsibble::tsibble(t = 1:50, y = 50 + cumsum(rnorm(50)), index = t)
  expect_same_hfitted <- function(dcmp, direct) {
    dcmp <- model(data, m = dcmp)
    direct <- model(data, m = direct)
    # Models giving fitted points warn about their transformed responses
    expect_no_warning(fits <- suppress_fitted_median(fitted(dcmp, h = 2)))
    expect_equal(fits$.fitted, suppress_fitted_median(fitted(direct, h = 2))$.fitted)
  }
  
  expect_same_hfitted(
    decomposition_model(
      feasts::STL(y), fable::ETS(log(season_adjust) ~ trend("A"))
    ),
    fable::ETS(log(y) ~ trend("A"))
  )
  expect_same_hfitted(
    decomposition_model(
      feasts::STL(y), fable::ARIMA(log(season_adjust) ~ pdq(1, 1, 0))
    ),
    fable::ARIMA(log(y) ~ pdq(1, 1, 0))
  )
  # Transformations of both the response and the component
  expect_same_hfitted(
    decomposition_model(
      feasts::STL(log(y)), fable::ETS(log(season_adjust) ~ trend("A"))
    ),
    fable::ETS(log(log(y)) ~ trend("A"))
  )
  # Without an hfitted() method the component is refit
  expect_same_hfitted(
    decomposition_model(feasts::STL(log(y)), fable::RW(season_adjust)),
    fable::RW(log(y))
  )
})

test_that("multi-step fitted values of fits with several classes", {
  skip_if_not_installed("fable")
  data <- tsibble::tsibble(t = 1:10, y = as.numeric(1:10), index = t)
  fit <- model(data, m = fable::MEAN(y))
  with_classes <- function(...) {
    mdl <- fit$m[[1]]
    class(mdl$fit) <- c(..., class(mdl$fit))
    mdl
  }
  
  # refit() and hfitted() are inherited
  expect_no_warning(fits <- fitted(with_classes("test_sub"), h = 2))
  expect_equal(fits$.fitted, fitted(fit$m[[1]], h = 2)$.fitted)
  
  registerS3method(
    "hfitted", "test_parent", function(object, h, ...) rep(h, 10),
    envir = asNamespace("fabletools")
  )
  fits <- fitted(with_classes("test_sub", "test_parent"), h = 2)
  expect_equal(fits$.fitted, rep(2, 10))
  
  # A class which refits differently doesn't use the parent's hfitted()
  registerS3method(
    "refit", "test_refit", function(object, new_data, ...) NextMethod(),
    envir = asNamespace("generics")
  )
  fits <- fitted(with_classes("test_refit", "test_parent"), h = 2)
  expect_equal(fits$.fitted, fitted(fit$m[[1]], h = 2)$.fitted)
})
