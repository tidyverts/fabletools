#' Extract fitted values from models
#' 
#' Extracts the fitted values from each of the models in a mable. A tsibble will
#' be returned containing these fitted values. Fitted values will be 
#' automatically back-transformed if a transformation was specified.
#' 
#' @aliases  hfitted
#' 
#' @param object A mable or time series model.
#' @param ... Other arguments passed to the model method for `fitted()`
#' 
#' @importFrom stats fitted
#' @export
fitted.mbl_df <- mbl_df_method(fitted, ".fitted", unnest = "tsibble")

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
  bt <- map(object$transformation, function(x) {
    invert_transformation(bind_transformation_data(x, object$data))
  })
  
  fits <- if(h==1) fitted(object$fit, ...) else hfitted(object, h = h, ...)
  if(h == 1){
    fits <- as.matrix(fits)
    # Backtransformation is required for fitted, but forecast() handles it already.
    fits <- map2(bt, split_cols(fits), function(bt, fit) bt(fit))
  }
  
  nm <- if(length(fits) == 1) ".fitted" else map_chr(object$response, expr_name)
  
  out <- object$data[index_var(object$data)]
  out[nm] <- fits
  out
}

#' @export
hfitted <- function(object, ...) {
  UseMethod("hfitted")
}

#' @export
hfitted.mdl_ts <- function(object, h, ...) {
  # A single component decomposition model is fitted by its component model
  component <- attr(object[["fit"]], "component_model")
  mdl_fit <- (component %||% object)[["fit"]]
  fn <- hfitted_method(mdl_fit)

  if(is.null(fn)) {
    # No direct hfitted method exists, so we will refit the model repeatedly to get the fitted values.
    dt <- object$data
    resp <- response_vars(object)
    n <- nrow(dt)
    fits <- rep(NA_real_, n)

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
      fits[i + h] <- mean(forecast(mdl, new_data = new_data)[h])
    }
    fits <- list(fits)
  } else {
    # Direct hfitted method is available. A component model's values are first
    # back-transformed with its own transformation.
    fits <- if(is.null(component)) {
      split_cols(as.matrix(fn(object[["fit"]], h=h, ...)))
    } else {
      hfitted(component, h = h, ...)
    }
    # Backtransform fits from model method
    bt <- map(object$transformation, function(x) {
      invert_transformation(bind_transformation_data(x, object$data))
    })
    fits <- map2(bt, fits, function(bt, fit) bt(fit))
  }
  fits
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