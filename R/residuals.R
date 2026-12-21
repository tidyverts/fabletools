#' Extract residuals values from models
#' 
#' Extracts the residuals from each of the models in a mable. A tsibble will
#' be returned containing these residuals.
#' 
#' @param object A mable or time series model.
#' @param ... Other arguments passed to the model method for `residuals()`
#' 
#' @importFrom stats residuals
#' @inheritParams model
#' @export
residuals.mbl_df <- function(object, ..., .progress = NULL) {
  combine_fitted_warnings(dispatch_mbl_df(
    object, ..., .f = residuals, .values_to = ".resid", .unnest = "tsibble",
    .progress = .progress, .progress_name = "Residuals"
  ))
}

#' @export
residuals.mdl_df <- mdl_df_method(residuals)

#' @export
residuals.mdl_lst <- mdl_lst_method(residuals)

#' @param type The type of residuals to compute. If `type="response"`, residuals on the back-transformed data will be computed.
#' @rdname residuals.mbl_df
#' @export
residuals.mdl_ts <- function(object, type = "innovation", ...){
  if(type == "response"){
    .resid <- response(object)
    .fits <- combine_fitted_warnings(fitted_parts(object))
    # cbind() keeps the column types of data without any rows, unlike as.matrix()
    .resid <- do.call(cbind, as.list(.resid)[measured_vars(.resid)]) -
      as.matrix(compute_point_forecasts(.fits$dist, list(mean))[[1]])
  }
  else{
    .resid <- residuals(object$fit, type = type, ...)
    if(is.null(.resid)){
      if(type == "innovation") {
        .resid <- response(object)
        trans <- map(object$transformation, bind_transformation_data, object$data)
        .resid <- map2(trans, .resid[measured_vars(.resid)], calc)
        # The model scale fitted values, as the back-transformed fitted
        # values are means (rather than medians) for fitted distributions.
        .fits <- as_fitted_values(fitted(object$fit, ...))$mean
        .resid <- do.call(cbind, .resid) - do.call(cbind, .fits)
      } else {
        warn(sprintf(
'Residuals of type `%s` are not supported for %s models.
Defaulting to `type="response"`', type, model_sum(object)))
        return(residuals(object, type = "response", ...))
      }
    }
  }
  .resid <- as.matrix(.resid)
  
  .resid <- split_cols(.resid)
  nm <- if(length(.resid) == 1) ".resid" else map_chr(object$response, expr_name)
  
  out <- object$data[index_var(object$data)]
  out[nm] <- .resid
  out
}