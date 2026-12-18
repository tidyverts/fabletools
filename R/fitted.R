#' Extract fitted values from models
#' 
#' Extracts the fitted values from each of the models in a mable, as a fable
#' of fitted distributions laid out like the output of [forecast()]. The
#' `.fitted` column is the mean of the (back-transformed) fitted distribution.
#' 
#' @section Methods for models:
#' A model's `fitted()` (or `hfitted()`) method should return a distribution
#' for each observation on the model's (transformed) scale, as `forecast()`
#' does. Numeric fitted values are also accepted, and are treated as point
#' masses (so `.fitted` is the back-transformed median, with a warning).
#' 
#' @aliases  hfitted
#' 
#' @param object A mable or time series model.
#' @param ... Other arguments passed to the model method for `fitted()`
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE) && requireNamespace("tsibbledata", quietly = TRUE)
#' library(fable)
#' library(tsibbledata)
#' 
#' aus_production %>%
#'   model(ets = ETS(Beer)) %>%
#'   fitted() %>%
#'   hilo(level = 95)
#' 
#' @importFrom stats fitted
#' @export
fitted.mbl_df <- function(object, ...){
  response <- unname(response_vars(object))
  dist_col <- if(length(response) > 1) ".distribution" else response
  combine_fitted_warnings(dispatch_mbl_df(
    object, ..., .f = fitted, .values_to = ".fits",
    .unnest = function(x, col, key) {
      # Combine the fitted values of each model into a fable, laid out as
      # forecasts are, with the point fitted values in `.fitted`.
      x[[col]] <- lapply(x[[col]], function(fits) {
        # Models of a mable can name their (transformed) responses differently
        names(fits)[names(fits) %in% c(".distribution", response)] <- dist_col
        variate_names(fits[[dist_col]]) <- response
        fits
      })
      x <- unnest_tsbl(x, col, parent_key = key)
      x <- x[unique(c(key, index_var(x), dist_col, ".fitted", names(x)))]
      build_fable(x, response = response, distribution = dist_col)
    }
  ))
}

#' @export
fitted.mdl_df <- mdl_df_method(fitted)

#' @export
fitted.mdl_lst <- mdl_lst_method(fitted)

#' @rdname fitted.mbl_df
#' 
#' @param h The number of steps ahead that these fitted values are computed from.
#' 
#' @export
fitted.mdl_ts <- function(object, h = 1, ...){
  fits <- combine_fitted_warnings(fitted_parts(object, h = h, ...))
  resp <- unname(map_chr(object$response, expr_name))
  dist <- fits$dist
  variate_names(dist) <- resp
  dist_col <- if(length(resp) > 1) ".distribution" else resp

  out <- object$data[index_var(object$data)]
  out[[dist_col]] <- dist
  out[[".fitted"]] <- if(length(resp) > 1) {
    `colnames<-`(do.call(cbind, fits$mean), resp)
  } else {
    fits$mean[[1]]
  }
  out
}

# The fitted values of a model's method, which are its fitted distribution
# (from models returning them), or the point values of models which don't
# (legacy). Both are on the model's (transformed) scale. The point values are
# a list with the values of each response.
as_fitted_values <- function(x) {
  if (inherits(x, "distribution")) {
    list(mean = split_cols(as.matrix(mean(x))), dist = x)
  } else {
    list(mean = split_cols(as.matrix(x)), dist = NULL)
  }
}

# The fitted values of a model on its original (back-transformed) scale, with
# their distribution `dist`, the means of each response `mean`, and whether
# the model gives only point values (`point_only`). The model scale means are
# kept as `model_mean` for innovation residuals.
fitted_parts <- function(object, h = 1, ...) {
  if(h == 1) {
    backtransform_fitted(object, as_fitted_values(fitted(object$fit, ...)))
  } else {
    hfitted(object, h = h, ...)
  }
}

# Back-transform the model scale fitted values (from `as_fitted_values()`).
# Fitted distributions are back-transformed as forecasts are, so the fitted
# values are the means of the back-transformed distributions. Point values
# (and transformed multivariate distributions, which can't be back-transformed)
# are back-transformed directly, giving the medians of the fitted values,
# which are point masses on the original scale.
backtransform_fitted <- function(object, parts) {
  transformed <- vapply(object$transformation, is_transformed_response, logical(1L))
  point_only <- is.null(parts$dist) || (length(transformed) > 1 && any(transformed))
  if(!point_only) {
    dist <- parts$dist
    mean <- parts$mean
    if(any(transformed)) {
      dist <- backtransform_distribution(dist, object$transformation, object$data)
      mean <- split_cols(as.matrix(mean(dist)))
    }
    return(list(mean = mean, dist = dist, point_only = FALSE, model_mean = parts$mean))
  }
  bt <- map(object$transformation, function(x) {
    invert_transformation(bind_transformation_data(x, object$data))
  })
  mean <- map2(bt, parts$mean, function(bt, fit) bt(fit))
  # Missing models (see `fill_null_models()`) only have missing values
  if(any(transformed) && !inherits(object$fit, "null_mdl")) {
    warn_fitted_median(model_sum(object))
  }
  # Point masses at the fitted values, which are multivariate (with a named
  # vector for each time point) for several responses.
  dist <- if(length(mean) == 1) {
    distributional::dist_degenerate(mean[[1]])
  } else {
    resp <- unname(map_chr(object$response, expr_name))
    distributional::dist_degenerate(lapply(seq_along(mean[[1]]), function(i) {
      set_names(vapply(mean, `[[`, numeric(1L), i), resp)
    }))
  }
  list(mean = mean, dist = dist, point_only = TRUE, model_mean = parts$mean)
}

warn_fitted_median <- function(models) {
  warn(c(
    sprintf(
      "The fitted values of %s are the back-transformed medians, not the means, of the fitted values.",
      paste0("`", models, "`", collapse = ", ")
    ),
    i = "The models don't give fitted distributions for their transformed responses, which are needed to compute the means."
  ), class = "fabletools_fitted_median", models = models)
}

# Evaluate `expr`, combining the warnings about fitted values being medians
# into a single warning (rather than one for every series, model and use of
# the fitted values).
combine_fitted_warnings <- function(expr) {
  found <- list()
  out <- withCallingHandlers(expr, fabletools_fitted_median = function(w) {
    found[[length(found) + 1L]] <<- w
    tryInvokeRestart("muffleWarning")
  })
  if(length(found) > 0L) {
    warn_fitted_median(unique(unlist(lapply(found, `[[`, "models"))))
  }
  out
}

#' @export
hfitted <- function(object, ...) {
  UseMethod("hfitted")
}

# The h-step fitted values of a model, on its original (back-transformed)
# scale, as from `fitted_parts()`. Model methods give them on the model's
# scale, while the forecasts of refitted models are already back-transformed.
#' @export
hfitted.mdl_ts <- function(object, h, ...) {
  # A single component decomposition model is fitted by its component model
  component <- attr(object[["fit"]], "component_model")
  mdl_fit <- (component %||% object)[["fit"]]
  fn <- hfitted_method(mdl_fit)

  if(!is.null(fn)) {
    # Direct hfitted method is available. A component model's values are first
    # back-transformed with its own transformation.
    parts <- if(is.null(component)) {
      as_fitted_values(fn(object[["fit"]], h=h, ...))
    } else {
      fits <- hfitted(component, h = h, ...)
      list(mean = fits$mean, dist = if(!fits$point_only) fits$dist)
    }
    return(backtransform_fitted(object, parts))
  }

  # No direct hfitted method exists, so we will refit the model repeatedly to get the fitted values.
  dt <- object$data
  resp <- response_vars(object)
  n <- nrow(dt)
  # Named as forecasts are, so that they can be combined
  fill <- distributional::dist_degenerate(NA_real_)
  variate_names(fill) <- unname(map_chr(object$response, expr_name))
  fits <- rep(list(fill), n)

  if (!any(map_lgl(class(mdl_fit), has_s3_method, generic = "refit"))) {
    mdl_cls <- class(object[["fit"]])
    cli::cli_warn(
      "No method for hfitted() or refit() for class {.cls {mdl_cls}}. Returning NA.",
      class = "fabletools_no_hfitted_method"
    )
  }
  
  # Undo transformations
  bt <- lapply(object$transformation, function(x) {
    invert_transformation(bind_transformation_data(x, dt))
  })
  mv <- match(model_response_cols(object), names(dt))
  dt[mv] <- mapply(calc, bt, dt[mv], SIMPLIFY = FALSE)
  names(dt)[mv] <- resp
  future <- dt[c(index_var(dt), model_transformation_params(object))]
  
  for (i in seq_len(n-h)) {
    mdl <- tryCatch(refit(object, vec_slice(dt, seq_len(i))),
                    error = function(e) NULL)
    if(is.null(mdl)) next
    # Future data includes time-varying transformation parameters
    new_data <- vec_slice(future, i + seq_len(h))
    attr(new_data, "interval") <- interval(future)
    fits[[i + h]] <- forecast(mdl, new_data = new_data)[h]
  }
  dist <- vec_c(!!!unname(fits))
  if(n == 0) dist <- fill[0]
  list(mean = list(mean(dist)), dist = dist, point_only = FALSE, model_mean = NULL)
}

has_s3_method <- function(class, generic) {
  !is.null(utils::getS3method(generic, class, optional = TRUE))
}

# The hfitted() method inherited by a model's fit, if any. A class with its own
# refit() method but no hfitted() method doesn't inherit from later classes, as
# their method may not apply (e.g. ARFIMA extends ARIMA, but its ARIMA is for
# the fractionally differenced data).
hfitted_method <- function(fit) {
  for(cls in class(fit)) {
    if(has_s3_method(cls, "hfitted")) return(utils::getS3method("hfitted", cls))
    if(has_s3_method(cls, "refit")) break
  }
  NULL
}