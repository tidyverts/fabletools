globalVariables("self")

train_decomposition <- function(.data, specials, ..., dcmp){
  # Extract raw original data
  dcmp <- components(model(self$data, dcmp))
  dcmp_method <- (dcmp%@%"aliases")[[response_vars(dcmp)]]
  structure <- dcmp%@%"seasons"
  aliases <- dcmp%@%"aliases"
  method <- dcmp%@%"method"
  
  xreg_vars <- setdiff(names(self$data), names(.data))
  dcmp[xreg_vars] <- self$data[xreg_vars]
  
  req_vars <- all.vars(dcmp_method)
  
  dcmp_ops <- traverse(dcmp_method,
    .f = function(x, y) c(y, x[[1]]),
    .g = function(x) x[-1],
    .h = function(x) if(is_call(x)) x[[1]] else NULL
  )
  
  if(any(map_chr(dcmp_ops, as_string) != "+")){
    abort("Only modelling of additive decompositions is supported.")
  }
  
  dcmp <- update_tsibble(dcmp, key = NULL)
  mdls <- dots_list(...) %>% 
    map(function(x) estimate(dcmp, x))
  
  alias_vars <- function(expr, aliases){
    vars <- all.vars(expr)
    alias_vars <- aliases[intersect(vars, names(aliases))] %>% 
      map(alias_vars, aliases = aliases) %>% 
      invoke(c, .)
    unname(c(setdiff(vars, names(aliases)), alias_vars))
  }
  
  mdl_vars <- map(mdls, `[[`, "response") %>% 
    squash() %>% 
    map(alias_vars, aliases = aliases) %>% 
    invoke(c, .)
                  
  miss_vars <- setdiff(req_vars, mdl_vars)
  
  if(!all(miss_vars %in% names(structure))) {
    abort(sprintf(
"Suitable defaults for these decomposition elements are not available: %s.
Please specify an appropriate model for these components",
      paste0(setdiff(miss_vars, names(structure)), collapse = ", "))
    )
  }
  
  mdls_default <- if(!is_empty(miss_vars)){
    check_installed("fable")
    lag <- NULL
    
    structure[miss_vars] %>% 
      imap(function(x, nm){
        estimate(dcmp, fable::SNAIVE(
          new_formula(lhs = sym(nm), rhs = expr(lag(!!x[["period"]])))
        ))
      })
  }
  else{
    list()
  }
  
  model <- reduce(c(mdls, mdls_default), `+`)
  
  all_match <- function(x, y) {
    non_missing <- stats::complete.cases(x, y)
    isTRUE(all.equal(x[non_missing], y[non_missing]))
  }
  if(!all_match(response(model)[[".response"]], .data[[measured_vars(.data)]])) {
    abort(
"The models specified do not combine to give the correct response.
Please check that you have specified the decomposition models appropriately.")
  }
  
  if(length(mdls) == 1 && length(mdls_default) == 0) {
    return(new_decomposition_single(model, method))
  }
  structure(model[["fit"]], dcmp_method = method,
            class = union("decomposition_model", class(model[["fit"]])))
}

# Multiple component models are combined, which keeps each of their model
# definitions and transformations. A single component model is not combined, so
# the decomposition model is its fit, which also stores the whole model for the
# methods that depend on its definition or transformation.
new_decomposition_single <- function(model, dcmp_method) {
  fit <- model[["fit"]]
  structure(
    fit, dcmp_method = dcmp_method, component_model = model,
    class = unique(c("decomposition_model_single", "decomposition_model",
                     class(fit)))
  )
}

# Data for the component model, whose response is the decomposition's response
# (as the model covers every component, any other components are zero). The
# other variables it uses (such as regressors) are taken from `data`.
component_data <- function(model, new_data, data) {
  vars <- all.vars(model$response[[1L]])
  response <- new_data[[measured_vars(new_data)[[1L]]]]
  data[vars] <- 0
  data[[vars[[1L]]]] <- response
  data
}

#' @export
forecast.decomposition_model_single <- function(object, new_data, specials, ...) {
  model <- attr(object, "component_model")
  as_forecast_distribution(forecast(model, new_data = new_data, ...))
}

#' @export
generate.decomposition_model_single <- function(x, new_data, specials, ...) {
  generate(attr(x, "component_model"), new_data = new_data, ...)
}

#' @export
fitted.decomposition_model_single <- function(object, ...) {
  fitted(attr(object, "component_model"), ...)[[".fitted"]]
}

#' @export
residuals.decomposition_model_single <- function(object, type = "innovation", ...) {
  residuals(attr(object, "component_model"), type = type, ...)[[".resid"]]
}

#' @export
refit.decomposition_model_single <- function(object, new_data, specials = NULL, ...) {
  model <- attr(object, "component_model")
  new_data <- component_data(model, new_data, specials$xreg[[1L]])
  new_decomposition_single(refit(model, new_data, ...), object%@%"dcmp_method")
}

#' @export
interpolate.decomposition_model_single <- function(object, new_data, specials, ...) {
  model <- attr(object, "component_model")
  data <- component_data(model, new_data, specials$xreg[[1L]])
  out <- interpolate(model, data, ...)
  new_data[[measured_vars(new_data)[[1L]]]] <- 
    out[[expr_name(model$response[[1L]])]]
  new_data
}

#' Decomposition modelling
#' 
#' This function allows you to specify a decomposition combination model using 
#' any additive decomposition. It works by first decomposing the data using the
#' decomposition method provided to `dcmp_fn` with the given formula. Secondary
#' models are used to fit each of the components from the resulting 
#' decomposition. These models are specified after the decomposition formula.
#' All non-seasonal decomposition components must be specified, and any
#' unspecified seasonal components will be forecasted using seasonal naive. 
#' These component models will be combined according to the decomposition 
#' method, giving a combination model for the response of the decomposition.
#' 
#' @param dcmp A model definition which supports extracting decomposed [`components()`].
#' @param ... Model definitions used to model the components
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE) && requireNamespace("feasts", quietly = TRUE)
#' library(fable)
#' library(feasts)
#' library(tsibble)
#' library(dplyr)
#' library(ggtime)
#' 
#' vic_food <- tsibbledata::aus_retail %>% 
#'   filter(State == "Victoria", Industry == "Food retailing")
#'   
#' # Identify an appropriate decomposition
#' vic_food %>% 
#'   model(STL(log(Turnover) ~ season(window = Inf))) %>% 
#'   components() %>% 
#'   autoplot()
#'   
#' # Use an ETS model to seasonally adjusted data, and SNAIVE to season_year
#' # Any model can be used, and seasonal components will default to use SNAIVE.
#' my_dcmp_spec <- decomposition_model(
#'   STL(log(Turnover) ~ season(window = Inf)),
#'   ETS(season_adjust ~ season("N")), SNAIVE(season_year)
#' )
#' 
#' vic_food %>%
#'   model(my_dcmp_spec) %>% 
#'   forecast(h="5 years") %>% 
#'   autoplot(vic_food)
#' 
#' @seealso 
#' [*Forecasting: Principles and Practice* - Forecasting Decomposition](https://otexts.com/fpp3/toolbox.html#sec-forecasting-decomposition)
#' 
#' @export
decomposition_model <- function(dcmp, ...){
  # Methods such as refit() are only given the response in `new_data`, so the
  # xreg special provides all of the data for the component models' variables.
  dcmp_model <- new_model_class(
    "dcmp_mdl", train = train_decomposition,
    specials = new_specials(xreg = function(...) self$data,
                            .required_specials = "xreg")
  )
  new_model_definition(dcmp_model, !!dcmp$formula, ..., dcmp = dcmp)
}

#' @export
model_sum.decomposition_model <- function(x){
  paste(x%@%"dcmp_method", "decomposition model")
}

#' @export
report.model_combination <- function(object, ...){
  weights <- object$weights
  models  <- object$models
  
  terms <- map2_chr(weights, models, function(w, m) {
    nm <- model_sum(m[["fit"]])
    if(w == 1) nm else sprintf("%g * %s", w, nm)
  })
  cmbn <- sprintf("Combination: %s", paste(terms, collapse = " + "))
  cat(sprintf("%s\n\n%s\n\n", cmbn, strrep("=", nchar(cmbn))))
  
  for(m in models) {
    report(m)
    cat("\n")
  }
  
  invisible(object)
}
