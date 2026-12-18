# Whether the installed distributional gives multivariate point masses from a
# list of points.
skip_if_no_mv_degenerate <- function() {
  mv <- tryCatch(
    distributional::dist_degenerate(list(c(a = 1, b = 2), c(a = 3, b = 4))),
    error = function(e) NULL
  )
  skip_if(
    length(mv) != 2L || !is.matrix(mean(mv)),
    "The installed distributional doesn't support multivariate dist_degenerate()"
  )
}

# Ignore the warning that unmigrated models' fitted values are medians, which
# is raised for transformed responses of fable's models.
suppress_fitted_median <- function(expr) {
  withCallingHandlers(expr, fabletools_fitted_median = function(w) {
    tryInvokeRestart("muffleWarning")
  })
}

# A model of the mean (and variance) of each response. Its fitted() method
# returns fitted distributions (`MEAN_DIST()`) or the means (`MEAN_POINT()`,
# as models did before fitted distributions).
mean_test_model <- function(cls) {
  new_model_class(
    model = cls,
    train = function(.data, specials, ...) {
      y <- as.matrix(as.data.frame(.data)[measured_vars(.data)])
      y <- y[, setdiff(colnames(y), "lambda"), drop = FALSE]
      structure(
        list(mu = colMeans(y), sigma = stats::cov(y), n = nrow(y)),
        class = c(cls, "mean_test")
      )
    },
    specials = new_specials(xreg = function(...) NULL)
  )
}
MEAN_DIST <- function(formula, ...) {
  new_model_definition(mean_test_model("mean_dist"), !!enquo(formula), ...)
}
MEAN_POINT <- function(formula, ...) {
  new_model_definition(mean_test_model("mean_point"), !!enquo(formula), ...)
}

mean_test_dist <- function(object, n) {
  if (length(object$mu) == 1) {
    distributional::dist_normal(rep(object$mu, n), sqrt(object$sigma[1]))
  } else {
    distributional::dist_multivariate_normal(
      rep(list(unname(object$mu)), n), list(unname(object$sigma))
    )
  }
}
registerS3method("forecast", "mean_test", function(object, new_data, ...) {
  mean_test_dist(object, NROW(new_data))
})
registerS3method("fitted", "mean_dist", function(object, ...) {
  mean_test_dist(object, object$n)
})
registerS3method("fitted", "mean_point", function(object, ...) {
  matrix(object$mu, object$n, length(object$mu), byrow = TRUE)
})
registerS3method("model_sum", "mean_dist", function(x) "MEAN_DIST")
registerS3method("model_sum", "mean_point", function(x) "MEAN_POINT")
