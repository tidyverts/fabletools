#' Augment a mable
#' 
#' Uses a fitted model to augment the response variable with fitted values and
#' residuals. Response residuals (back-transformed) are stored in the `.resid`
#' column, while innovation residuals (transformed) are stored in the `.innov`
#' column.
#' 
#' @param x A mable.
#' @param ... Arguments for model methods.
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' library(tsibbledata)
#' 
#' # Forecasting with an ETS(M,Ad,A) model to Australian beer production
#' aus_production %>%
#'   model(ets = ETS(log(Beer) ~ error("M") + trend("Ad") + season("A"))) %>% 
#'   augment()
#' 
#' @rdname augment
#' @inheritParams model
#' @export
augment.mbl_df <- mbl_df_method(augment, ".aug", unnest = "tsibble", progress = "Augmenting")

#' @export
augment.mdl_df <- mdl_df_method(augment)

#' @rdname augment
#' @export
augment.mdl_lst <- mdl_lst_method(augment)
#' @export
augment.lst_mdl <- deprecate_lst_mdl(augment.mdl_lst)

#' @rdname augment
#' @param type `r lifecycle::badge('defunct')` Response residuals are in `.resid` and innovation residuals are in `.innov`.
#' @export
augment.mdl_ts <- function(x, type = NULL, ...){
  if (!is.null(type)) { 
    lifecycle::deprecate_stop("0.2.1", "fabletools::augment(type = )", 
                              details = "Response residuals are found in `.resid` and innovation residuals are found in `.innov`.")
  }
  tryCatch(augment(x[["fit"]], ...),
           error = function(e){
             idx <- index_var(x$data)
             resp <- x$response
             if(length(resp) > 1){
               response(x) %>% 
                 gather(".response", "value", !!!resp, factor_key = TRUE) %>% 
                 left_join(
                   gather(fitted(x, ...), ".response", ".fitted",
                          !!!resp, factor_key = TRUE),
                   by = c(".response", idx)
                 ) %>% 
                 left_join(
                   gather(residuals(x, type = "response", ...), ".response", ".resid",
                          !!!resp, factor_key = TRUE),
                   by = c(".response", idx)
                 ) %>% 
                 left_join(
                   gather(residuals(x, type = "innovation", ...), ".response", ".innov",
                          !!!resp, factor_key = TRUE),
                   by = c(".response", idx)
                 )
             } else {
               mutate(
                 set_names(response(x), c(idx, as_string(resp[[1]]))),
                 .fitted = fitted(x, ...)[[".fitted"]],
                 .resid = residuals(x, type = "response", ...)[[".resid"]],
                 .innov = residuals(x, type = "innovation", ...)[[".resid"]],
               )
             }
             
           })
}

#' Glance a mable
#' 
#' Uses the models within a mable to produce a one row summary of their fits.
#' This typically contains information about the residual variance,
#' information criterion, and other relevant summary statistics. Each model 
#' will be represented with a row of output.
#' 
#' @param x A mable.
#' @param ... Arguments for model methods.
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' library(tsibbledata)
#' 
#' olympic_running %>%
#'   model(lm = TSLM(log(Time) ~ trend())) %>% 
#'   glance()
#' @rdname glance
#' @inheritParams model
#' @export
glance.mbl_df <- mbl_df_method(glance, ".glanced", progress = "Summarising models")

#' @export
glance.mdl_df <- mdl_df_method(glance)

#' @rdname glance
#' @export
glance.mdl_lst <- mdl_lst_method(glance)
#' @export
glance.lst_mdl <- deprecate_lst_mdl(glance.mdl_lst)

#' @rdname glance
#' @export
glance.mdl_ts <- function(x, ...){
  glance(x$fit, ...)
}

#' Extract model coefficients from a mable
#' 
#' This function will obtain the coefficients (and associated statistics) for
#' each model in the mable.
#' 
#' @param x,object A mable.
#' @param ... Arguments for model methods.
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' library(tsibbledata)
#' 
#' olympic_running %>%
#'   model(lm = TSLM(log(Time) ~ trend())) %>% 
#'   tidy()
#' 
#' @rdname tidy
#' @inheritParams model
#' @export
tidy.mbl_df <- mbl_df_method(tidy, ".tidied", progress = "Tidying models")

#' @rdname tidy
#' @export
coef.mbl_df <- function(object, ..., .progress = NULL){
  tidy(object, ..., .progress = .progress)
}
# The coefficients of a model data frame are those of each of its models,
# including the models of composites (such as the components of a
# decomposition model), labelled `<name>$<model>`.
#' @export
coef.mdl_df <- function(object, ...){
  dispatch_mdl_df(object, ..., .f = coef, .cols = unclass(object)[model_parts(object)])
}
#' @rdname tidy
#' @importFrom stats coef
#' @export
coef.mdl_lst <- mdl_lst_method(coef)
#' @export
coef.lst_mdl <- deprecate_lst_mdl(coef.mdl_lst)
#' @rdname tidy
#' @export
coef.mdl_ts <- function(object, ...){
  tidy(object, ...)
}

#' @export
tidy.mdl_df <- function(x, ...){
  dispatch_mdl_df(x, ..., .f = tidy, .cols = unclass(x)[model_parts(x)])
}
#' @rdname tidy
#' @export
tidy.mdl_lst <- mdl_lst_method(tidy)
#' @export
tidy.lst_mdl <- deprecate_lst_mdl(tidy.mdl_lst)
#' @rdname tidy
#' @export
tidy.mdl_ts <- function(x, ...){
  tidy(x$fit, ...)
}


