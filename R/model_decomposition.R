globalVariables("self")

# Estimate a decomposition model for a single series, as a decomposition
# composite (`mdl_df_decomposition`) with one row: the decomposition model (named
# after its method, e.g. `stl`), followed by the models of its components.
estimate_decomposition <- function(.data, .model){
  dcmp <- .model$extra$dcmp
  specs <- .model$extra$models

  dcmp_fit <- estimate(.data, dcmp)
  cmp <- decomposition_data(dcmp_fit, .data)
  aliases <- cmp%@%"aliases"
  structure <- cmp%@%"seasons"
  method <- cmp%@%"method"
  dcmp_method <- aliases[[cmp%@%"response"]]

  req_vars <- all.vars(dcmp_method)

  dcmp_ops <- traverse(dcmp_method,
    .f = function(x, y) c(y, x[[1]]),
    .g = function(x) x[-1],
    .h = function(x) if(is_call(x)) x[[1]] else NULL
  )

  if(any(map_chr(dcmp_ops, as_string) != "+")){
    abort("Only modelling of additive decompositions is supported.")
  }

  mdls <- map(specs, function(x) estimate(cmp, x))

  alias_vars <- function(expr, aliases){
    vars <- all.vars(expr)
    alias_vars <- aliases[intersect(vars, names(aliases))] %>%
      map(alias_vars, aliases = aliases) %>%
      invoke(c, .)
    unname(c(setdiff(vars, names(aliases)), alias_vars))
  }

  mdl_resp <- map(mdls, part_response)
  mdl_vars <- mdl_resp %>%
    unlist() %>%
    map(function(x) alias_vars(sym(x), aliases = aliases)) %>%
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
        estimate(cmp, fable::SNAIVE(
          new_formula(lhs = sym(nm), rhs = expr(lag(!!x[["period"]])))
        ))
      })
  }
  else{
    list()
  }

  # The component models must add up to the (transformed) response
  all_match <- function(x, y) {
    non_missing <- stats::complete.cases(x, y)
    isTRUE(all.equal(x[non_missing], y[non_missing]))
  }
  parts <- c(mdls, mdls_default)
  total <- Reduce(`+`, map(parts, function(m) {
    response(if(is_composite(m)) composite_row(m, 1L) else m)[[".response"]]
  }))
  if(!all_match(total, dcmp_fit$data[[model_response_cols(dcmp_fit)]])) {
    abort(
"The models specified do not combine to give the correct response.
Please check that you have specified the decomposition models appropriately.")
  }

  # Components are named after their response, unless named in the
  # specification. The decomposition is named after its method.
  nms <- names2(specs)
  nms[nms == ""] <- map_chr(mdl_resp[nms == ""], function(x) x[[1L]])
  dcmp_nm <- make.names(tolower(method))
  cols <- map(c(list(dcmp_fit), parts), as_model_col)
  names(cols) <- make_unique_names(c(dcmp_nm, nms, names(mdls_default)))

  new_composite(
    cols, "mdl_df_decomposition",
    decomposition = names(cols)[[1L]], dcmp_method = method,
    single = length(mdls) == 1 && length(mdls_default) == 0,
    spec = .model
  )
}

# The response variable(s) of an estimated model or composite
part_response <- function(x) {
  if(is_composite(x)) response_vars(x) else map_chr(x$response, as_string)
}

# The components of a decomposition model's decomposition (`dcmp_fit`), along
# with the other variables of the data (such as regressors) for the component
# models.
decomposition_data <- function(dcmp_fit, data) {
  cmp <- components(dcmp_fit)
  attrs <- attributes(cmp)[c("method", "response", "seasons", "aliases")]
  cmp <- update_tsibble(cmp, key = NULL)
  xreg_vars <- setdiff(names(data), c(names(cmp), key_vars(data)))
  cmp[xreg_vars] <- as.list(data)[xreg_vars]
  for(nm in names(attrs)) attr(cmp, nm) <- attrs[[nm]]
  cmp
}

#' @export
composite_row.mdl_df_decomposition <- function(x, i) {
  parts <- composite_row_parts(x, i)
  if(!is.null(null <- first_null_model(parts))) return(null)
  dcmp_fit <- parts[[x%@%"decomposition"]]
  components <- parts[names(parts) != x%@%"decomposition"]
  method <- x%@%"dcmp_method"

  fit <- if(isTRUE(x%@%"single")) {
    new_decomposition_single(components[[1L]], method)
  } else {
    fit <- new_model_combination(unname(components), rep(1, length(components)))[["fit"]]
    structure(fit, dcmp_method = method,
              class = union("decomposition_model", class(fit)))
  }
  # The combined model is of the decomposition's (transformed) response
  new_model(fit, x%@%"spec", dcmp_fit$data, dcmp_fit$response,
            dcmp_fit$transformation)
}

#' @export
response_vars.mdl_df_decomposition <- function(x) {
  model_col_response(x[[x%@%"decomposition"]])
}

#' @export
components.mdl_df_decomposition <- function(object, ...) {
  components(object[[object%@%"decomposition"]], ...)
}

# A decomposition model is refit by decomposing the new data, and refitting
# each component model to its decomposed component.
#' @export
refit.mdl_df_decomposition <- function(object, new_data, ...) {
  dcmp_nm <- object%@%"decomposition"
  dcmp_col <- object[[dcmp_nm]]
  if(is.data.frame(new_data)) new_data <- list(new_data)
  new_data <- rep_len(new_data, vec_size(object))
  dcmp_fits <- map2(vec_data(dcmp_col), new_data, function(m, dt) {
    if(is_null_model(m)) m else estimate(dt, m$model)
  })
  cmp_data <- map2(dcmp_fits, new_data, function(m, dt) {
    if(is_null_model(m)) dt else decomposition_data(m, dt)
  })
  out <- unclass(object)
  out[[dcmp_nm]] <- restore_composite(dcmp_fits, dcmp_col)
  parts <- model_parts(object)
  out[parts] <- lapply(out[parts], refit, new_data = cmp_data, ...)
  restore_composite(out, object)
}

#' @export
stream.mdl_df_decomposition <- function(object, new_data, ...) {
  abort("`stream()` isn't supported for decomposition models, use `refit()` instead.")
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
#' A decomposition model is estimated as a [model data frame][model_data_frame]
#' of its models: the decomposition (named after its method, such as `stl`),
#' followed by the model of each component (named after its response, such as
#' `season_adjust`, unless named in `...`). The forecasts (and other results)
#' computed from the mable are those of the decomposition model, labelled by
#' the name of its column. The [`components()`] of a decomposition model are
#' those of its decomposition, and [`refit()`] refits its component models to
#' the decomposition of the new data.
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
    "dcmp_mdl",
    train = function(...) abort("Decomposition models are estimated as a model data frame of their models."),
    specials = new_specials(xreg = function(...) self$data,
                            .required_specials = "xreg"),
    composite = function(.data) estimate_decomposition(.data, self),
    composite_name = "dcmp"
  )
  new_model_definition(dcmp_model, !!dcmp$formula, models = dots_list(...),
                       dcmp = dcmp)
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
