# Estimate a combination model for a single series, as a combination composite
# (`mdl_df_combination`) with one row.
estimate_combination <- function(.data, .model){
  cols <- map(.model$extra$models, function(x) as_model_col(estimate(.data, x)))
  out <- exec(.model$extra$cmbn_fn, !!!cols, !!!.model$extra$cmbn_args)
  if(!inherits(out, "mdl_df_combination")) {
    abort("The combination function `cmbn_fn` must return a combination of its models (such as from `combination_ensemble()`).")
  }
  attr(out, "spec") <- .model
  out
}

#' Combination modelling
#' 
#' Combines multiple model definitions (passed via `...`) to produce a model
#' combination definition using some combination function (`cmbn_fn`). Currently
#' distributional forecasts are only supported for models producing normally
#' distributed forecasts.
#' 
#' A combination model can also be produced using mathematical operations.
#' 
#' @details
#' A combination model is estimated as a [model data frame][model_data_frame]
#' of its models, with a column for each model. These are named by the names
#' given in `...`, or otherwise the lowercase name of each model (such as
#' `ets`). The forecasts (and other results) computed from the mable are those
#' of the combination, labelled by the name of its column. Each model of the
#' combination can be obtained from its column, such as with
#' `mutate(fit, ets = cmbn$ets)`.
#' 
#' Model columns of a mable can also be combined with mathematical operations
#' (e.g. `mutate(fit, cmbn = (ets + arima)/2)`), [combination_ensemble()] or
#' [combination_weighted()].
#'
#' @param ... Model definitions used in the combination.
#' @param cmbn_fn A function used to produce the combination.
#' @param cmbn_args Additional arguments passed to `cmbn_fn`.
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' library(tsibble)
#' library(tsibbledata)
#' 
#' # cmbn1 and cmbn2 are equivalent and equally weighted.
#' aus_production %>%
#'   model(
#'     cmbn1 = combination_model(SNAIVE(Beer), TSLM(Beer ~ trend() + season())),
#'     cmbn2 = (SNAIVE(Beer) + TSLM(Beer ~ trend() + season()))/2
#'   )
#' 
#' # An inverse variance weighted ensemble.
#' aus_production %>%
#'   model(
#'     cmbn1 = combination_model(
#'       SNAIVE(Beer), TSLM(Beer ~ trend() + season()), 
#'       cmbn_args = list(weights = "inv_var")
#'     )
#'   )
#' @export
combination_model <- function(..., cmbn_fn = combination_ensemble,
                              cmbn_args = list()){
  mdls <- dots_list(...)
  if(length(mdls) == 0 || !all(map_lgl(mdls, inherits, "mdl_spec"))){
    abort("`combination_model()` must be given model definitions.")
  }
  mdls <- name_models(mdls, exprs = enexprs(...))
  
  # Guess the response variable without transformations
  resp <- Reduce(intersect, lapply(mdls, function(x) all.vars(model_lhs(x))))
  if(length(resp) == 0) abort("`combination_model()` must use component models with the same response variable.")
  
  cmbn_model <- new_model_class(
    "cmbn_mdl",
    train = function(...) abort("Combination models are estimated as a model data frame of their models."),
    specials = new_specials(xreg = function(...) NULL),
    composite = function(.data) estimate_combination(.data, self),
    composite_name = "cmbn"
  )
  fml <- mdls[[1]]$formula
  fml <- quo_set_expr(fml, sym(resp[[1]]))
  new_model_definition(cmbn_model, !!fml, models = mdls,
                       cmbn_fn = cmbn_fn, cmbn_args = cmbn_args)
}

# A combination (`mdl_df_combination`) of model columns `cols` (a named list),
# with `weights` that are either numeric (one for each term, see
# `combination_terms()`) or "inv_var".
new_combination <- function(cols, weights, call = caller_env()) {
  for(col in cols) {
    if(!inherits(col, "mdl_lst") && !is_composite(col) && !is_output_group_col(col)) {
      abort(sprintf(
        "Only model columns can be combined, not <%s>.",
        if(is_mdl_df(col)) "mdl_df" else vec_ptype_full(col)
      ), call = call)
    }
  }
  resp <- unique(compact(map(cols, model_col_response)))
  if(length(resp) > 1) {
    abort("Combined models must have the same response variable.", call = call)
  }
  n <- n_combination_terms(cols)
  if(is.numeric(weights) && length(weights) != n) {
    abort(sprintf(
      "`weights` must have length %i (one weight per model), but has length %i.",
      n, length(weights)
    ), call = call)
  }
  new_composite(cols, "mdl_df_combination", weights = weights)
}

#' Ensemble combination
#' 
#' @param ... Estimated models used in the ensemble, such as the model columns
#' of a mable (within [dplyr::mutate()]), or model definitions to create a
#' [combination_model()].
#' @param weights The method used to weight each model in the ensemble.
#' 
#' @return For model columns, a combination of the models as a
#' [model data frame][model_data_frame], with a column for each model.
#' 
#' @seealso [`combination_weighted()`]
#' 
#' @export
combination_ensemble <- function(..., weights = c("equal", "inv_var")){
  mdls <- dots_list(...)
  weights <- match.arg(weights)
  
  if(all(map_lgl(mdls, inherits, "mdl_spec"))){
    return(combination_model(..., cmbn_args = list(weights = weights)))
  }
  cols <- expand_outputs(name_models(mdls, exprs = enexprs(...)))
  n <- n_combination_terms(cols)
  new_combination(cols, if(weights == "equal") rep(1/n, n) else "inv_var")
}

#' Weighted combination
#' 
#' @param ... Estimated models used in the ensemble, such as the model columns
#' of a mable (within [dplyr::mutate()]), or model definitions to create a
#' [combination_model()].
#' @param weights The numeric weights applied to each model in `...`, which
#' are normalised to sum to 1.
#' 
#' @inherit combination_ensemble return
#' 
#' @seealso [`combination_ensemble()`]
#' 
#' @export
combination_weighted <- function(..., weights = NULL){
  mdls <- dots_list(...)
  
  if(all(map_lgl(mdls, inherits, "mdl_spec"))){
    return(combination_model(..., cmbn_fn = combination_weighted,
                             cmbn_args = list(weights = weights)))
  }
  cols <- expand_outputs(name_models(mdls, exprs = enexprs(...)))
  vctrs::vec_assert(weights, numeric(), n_combination_terms(cols))
  new_combination(cols, weights / sum(weights))
}

# Model data frames with several outputs are ensembled by combining their
# outputs. Outputs sharing the models of their regressors are kept together in
# their model data frame (see `is_output_group_col()`), so that each sample path
# of the combination uses the same paths of the regressors for every output.
# Otherwise (such as for alternative models of the response) each model is a
# column of the combination.
expand_outputs <- function(cols) {
  out <- lapply(cols, function(col) {
    if(is_mdl_df(col) && !is_composite(col) && !is_output_group_col(col)) unclass(col) else list(col)
  })
  nms <- map2(out, names(cols), function(x, nm) if(length(x) == 1L) nm else names(x))
  set_names(unlist(unname(out), recursive = FALSE), make_unique_names(unlist(nms)))
}

# A model data frame with several outputs sharing the models of their
# regressors, whose outputs are each a term of a combination.
is_output_group_col <- function(col) {
  is_mdl_df(col) && !is_composite(col) && has_depends(mdl_df_depends(col))
}

# The number of terms of a combination of model columns `cols`: one for each
# column, or for each output of a model data frame with several outputs.
n_combination_terms <- function(cols) {
  sum(map_int(cols, function(col) {
    if(is_output_group_col(col)) length(mdl_df_outputs(col)) else 1L
  }))
}

# The combination function of model definitions combined with arithmetic, whose
# weights are used as is.
combination_arithmetic <- function(..., weights){
  new_combination(list2(...), weights)
}

# The models and weights of a combination, or of a single model with a weight
# of 1. Combinations of arithmetic (with numeric weights) are flattened, unless
# they've been modified (as their modifiers apply to the whole combination).
combination_parts <- function(x, name) {
  if(inherits(x, "mdl_spec")) {
    if(is_composite_spec(x) && identical(x$extra$cmbn_fn, combination_arithmetic) &&
       !any(grepl("^mdl_spec_", class(x)))) {
      return(list(models = x$extra$models, weights = x$extra$cmbn_args$weights))
    }
  } else if(is_mdl_df(x) && !is_composite(x)) {
    abort("Model data frames can't be combined, only model columns (such as those of a model data frame).", call = caller_env(2))
  } else if(inherits(x, "mdl_df_combination") && is.numeric(x%@%"weights") &&
            identical(class(x)[1], "mdl_df_combination") && is.null(x%@%"spec") &&
            length(x%@%"weights") == length(x)) {
    return(list(models = as.list(unclass(x)), weights = x%@%"weights"))
  }
  list(models = set_names(list(x), name), weights = 1)
}

combination_part_name <- function(expr, x) {
  names(name_models(list(x), exprs = list(expr)))
}

# Arithmetic on models (model definitions or model columns) combines them.
# `combine` creates the combination from its named models and weights.
combination_ops <- function(generic, e1, e2, e1_expr, e2_expr, combine,
                            is_mdl, call = caller_env()) {
  ok <- switch(generic, `+` = , `-` = , `*` = , `/` = TRUE, FALSE)
  if (!ok) {
    abort(sprintf("`%s` is not meaningful for models.", generic), call = call)
  }
  if(is.null(e2)) {
    if(generic == "+") return(e1)
    if(generic != "-") abort(sprintf("Unary `%s` is not meaningful for models.", generic), call = call)
    p <- combination_parts(e1, combination_part_name(e1_expr, e1))
    return(combine(p$models, -p$weights))
  }
  if(generic == "/" && is_mdl(e2)){
    abort("Models can't be divided by a model.", call = call)
  }
  if(generic == "*" && is_mdl(e1) && is_mdl(e2)){
    abort("Models can't be multiplied by a model.", call = call)
  }
  if(generic %in% c("+", "-")) {
    if(!is_mdl(e1) || !is_mdl(e2)) {
      abort(sprintf("Models can only be added to or subtracted from other models, not numbers."), call = call)
    }
    p1 <- combination_parts(e1, combination_part_name(e1_expr, e1))
    p2 <- combination_parts(e2, combination_part_name(e2_expr, e2))
    sign <- if(generic == "+") 1 else -1
    models <- c(p1$models, p2$models)
    names(models) <- make_unique_names(names(models))
    return(combine(models, c(p1$weights, p2$weights * sign)))
  }
  # Scaling by a number
  if(is_mdl(e2)) {
    tmp <- e1; e1 <- e2; e2 <- tmp; e1_expr <- e2_expr
  }
  if(!is.numeric(e2) || length(e2) != 1) {
    abort("Models can only be scaled by a single number.", call = call)
  }
  p <- combination_parts(e1, combination_part_name(e1_expr, e1))
  combine(p$models, p$weights * if(generic == "*") e2 else 1/e2)
}

#' @export
Ops.mdl_spec <- function(e1, e2){
  combination_ops(
    .Generic, e1, if(!missing(e2)) e2, substitute(e1), if(!missing(e2)) substitute(e2),
    combine = function(models, weights) {
      combination_model(!!!models, cmbn_fn = combination_arithmetic,
                        cmbn_args = list(weights = weights))
    },
    is_mdl = function(x) inherits(x, "mdl_spec")
  )
}

is_model_col_operand <- function(x) {
  inherits(x, "mdl_lst") || is_mdl_df(x)
}

# Model columns (`mdl_lst`) and composites (`mdl_df`) share the same method, so
# that they can be combined with each other.
ops_model_col <- function(e1, e2){
  # Mables can also have the `mdl_df` class (see `is_mdl_df()`)
  if(is_mable(e1) || (!missing(e2) && is_mable(e2))) return(NextMethod())
  combination_ops(
    .Generic, e1, if(!missing(e2)) e2, substitute(e1), if(!missing(e2)) substitute(e2),
    combine = new_combination, is_mdl = is_model_col_operand
  )
}

#' @export
Ops.mdl_lst <- ops_model_col
#' @export
Ops.mdl_df <- ops_model_col
#' @export
Ops.lst_mdl <- ops_model_col

#' @export
Ops.mdl_ts <- function(e1, e2){
  abort_model_arithmetic()
}

abort_model_arithmetic <- function(call = caller_env()) {
  abort(c(
    "Individual models can't be combined.",
    i = "Combine the model columns of a mable instead, e.g. `mutate(fit, cmbn = (ets + arima)/2)`."
  ), call = call)
}

# The weights of each model, inversely proportional to the variance of their
# residuals.
inv_var_weights <- function(models) {
  inv_var <- map_dbl(combination_terms(models), function(m) {
    1 / stats::var(residual_values(m, type = "response"), na.rm = TRUE)
  })
  inv_var / sum(inv_var)
}

#' @export
composite_row.mdl_df_combination <- function(x, i) {
  parts <- composite_row_parts(x, i)
  if(!is.null(null <- first_null_model(parts))) return(null)
  weights <- x%@%"weights"
  if(identical(weights, "inv_var")) weights <- inv_var_weights(parts)
  # The combined models of a specification (such as from combination_model())
  # are modified by its modifiers.
  new_model_combination(unname(parts), weights, spec = x%@%"spec")
}

#' @export
response_vars.mdl_df_combination <- function(x) {
  unique(unlist(map(unclass(x), model_col_response), use.names = FALSE))
}

# ---- Combined models (N-way convolution solved in one step) ----
# The models of each row of a combination (or decomposition) are combined into
# a temporary model with a `model_combination` fit, which computes its results
# from those of its models.

new_model_combination <- function(models, weights, spec = NULL) {
  # Weighted sum of back-transformed training responses for data slot
  resp_data <- map(combination_terms(models), function(m) response(m)[[".response"]])
  resp <- Reduce(`+`, map2(resp_data, weights, `*`))
  fit <- structure(list(models = models, weights = weights), class = "model_combination")
  new_composite_model(fit, models[[1]], resp, spec = spec)
}

# A temporary model combining the models of a composite, with fit `fit`. It is
# a model of the back-transformed response `resp`, with the response of
# `template` (one of its models). Its specification is `spec` (whose modifiers
# modify the combined model), else that of `template` without any of its
# modifiers (which apply to that model, not the combination).
new_composite_model <- function(fit, template, resp, spec = NULL) {
  if(is.null(spec)) {
    spec <- template[["model"]]
    if (any(grepl("^mdl_spec_", class(spec)))) {
      spec <- clone_model_definition(spec)
      class(spec) <- class(spec)[!grepl("^mdl_spec_", class(spec))]
    }
  }
  response <- template[["response"]]
  new_model(
    fit,
    model = spec,
    data = transmute(template[["data"]], !!expr_name(response[[1]]) := resp),
    response = response,
    transformation = list(new_transformation(identity, identity))
  )
}

# The models of the terms of a combination of `models`: each model, or each
# output of a conditional model with several outputs. Each term has a weight.
# In-sample results (such as residuals) are those of these models, while
# forecasts and sample paths supply the regressors of a conditional model's
# outputs once for all of them (see `term_forecasts()` and `term_sims()`).
combination_terms <- function(models) {
  unlist(lapply(models, function(m) {
    if(is_output_group(m)) conditional_output_models(m[["fit"]]) else list(m)
  }), recursive = FALSE)
}

# The forecast distributions of the terms of model `m`, with the forecast
# distributions of the regressors they are conditional on.
term_forecasts <- function(m, new_data, ...) {
  if(!is_output_group(m)) {
    fc <- as_forecast_distribution(forecast(m, new_data = new_data, ...))
    return(list(dists = list(fc), regressors = forecast_regressors(fc)))
  }
  inputs <- supply_regressors(m[["fit"]], new_data, paths = FALSE, ...)
  dists <- lapply(conditional_output_models(m[["fit"]]), function(o) {
    as_forecast_distribution(forecast(o, new_data = inputs$new_data, ...))
  })
  list(dists = dists, regressors = inputs$regressors)
}

# The simulated values of the terms of model `m`, whose outputs are simulated
# from the same sample paths of their regressors, with the sample paths of
# those regressors. Bootstrapped models draw the same time points for each of
# their models (see `bootstrap_combination()`).
term_sims <- function(m, new_data, ...) {
  if(!is_output_group(m)) {
    sim <- generate(m, new_data = new_data, ...)
    return(list(sims = list(sim_values(sim)), regressors = sim_regressors(sim, new_data)))
  }
  if(inherits(m, c("mdl_simulate_bootstrap_iid", "mdl_simulate_bootstrap_block"))) {
    m <- bootstrap_combination(m, new_data, block_size = m%@%"block_size")
  }
  inputs <- supply_regressors(m[["fit"]], new_data, paths = TRUE, ...)
  sims <- lapply(conditional_output_models(m[["fit"]]), function(o) {
    sim_values(generate(o, new_data = inputs$new_data, ...))
  })
  list(sims = sims, regressors = inputs$regressors)
}

sim_values <- function(x) {
  if(is_tsibble(x)) x[[".sim"]] else x
}

# Composite fits compute their results from those of their `models`.
is_composite_fit <- function(x) {
  inherits(x, c("model_combination", "model_conditional"))
}

# The fitted values and residuals of a model, as vectors.
fitted_values <- function(object, ...) {
  f <- fitted(object, ...)
  if(is_tsibble(f)) f[[".fitted"]] else f
}

# The fitted values of a model (`mdl_ts`), as its method for fitted() would
# give them for a model on the scale of its response: its back-transformed
# fitted distribution, or its point values if it doesn't give distributions.
fitted_distribution <- function(object, ...) {
  fits <- fitted_parts(object, ...)
  if(!fits$point_only) return(fits$dist)
  if(length(fits$mean) == 1) fits$mean[[1]] else do.call(cbind, fits$mean)
}

residual_values <- function(object, type = "innovation", ...) {
  r <- residuals(object, type = type, ...)
  if(is_tsibble(r)) r[[".resid"]] else r
}

# The glance of a composite's combined model: the variance of its residuals (on
# the scale its models are combined on). The estimates of each of its models
# are given by `tidy()`. A decomposition model with a single component is
# glanced by its component's model.
glance_composite_fit <- function(x, ...) {
  tibble(sigma2 = stats::var(residual_values(x, type = "response"), na.rm = TRUE))
}

#' @export
glance.model_combination <- glance_composite_fit
#' @export
glance.model_conditional <- glance_composite_fit

#' @export
model_sum.model_combination <- function(x) {
  "COMBINATION"
}

# The number of sample paths a model is forecast from (0 if it isn't), including
# those of a decomposition model's components, and of the output of a
# conditional model (whose regressors are then also simulated).
sim_times <- function(m) {
  if(inherits(m, "mdl_ts_sim")) return(m%@%"times")
  fit <- m[["fit"]]
  if(inherits(fit, "decomposition_model_single")) {
    return(sim_times(attr(fit, "component_model")))
  }
  if(inherits(fit, "model_conditional")) {
    return(max(0, map_dbl(conditional_output_models(fit), sim_times)))
  }
  if(!inherits(fit, "model_combination")) return(0)
  max(0, map_dbl(fit[["models"]], sim_times))
}

# The forecast distribution of a composite's fit from `n_paths` simulated
# sample paths, as forecast distributions can't be combined with sample paths.
# The sample paths of the regressors they are conditional on are also kept.
# (The deprecated `times` argument of forecast() can be in `...`.)
forecast_from_paths <- function(object, new_data, n_paths, ...) {
  sim <- generate(object, new_data = draw_regressors(replicate_new_data(new_data, n_paths)), ...)
  with_forecast_regressors(
    paths_distribution(sim[[".sim"]], sim),
    lapply(sim_regressors(sim, new_data), paths_distribution, sim)
  )
}

# The sample distribution of the values `x` of sample paths `sim` at each time.
paths_distribution <- function(x, sim) {
  distributional::dist_sample(vctrs::vec_split(x, sim[[index_var(sim)]])$val)
}

#' @importFrom stats var
#' @export
forecast.model_combination <- function(object, new_data, specials, ...) {
  models  <- object$models
  weights <- object$weights

  # Combine the sample paths of models forecast from them (such as with
  # simulate_bootstrap_iid()), as their forecast distributions can't be combined.
  times <- map_dbl(models, sim_times)
  if(any(times > 0)) return(forecast_from_paths(object, new_data, max(times), ...))

  terms <- map(models, term_forecasts, new_data = new_data, ...)
  dists <- unlist(map(terms, `[[`, "dists"), recursive = FALSE)
  regressors <- common_regressors(map(terms, `[[`, "regressors"))
  
  is_normal <- map_lgl(dists, function(x) !anyNA(x) && all(stats::family(x) == "normal"))
  
  if(all(is_normal)) {
    fc_means <- map(dists, mean)
    fc_vars  <- map(dists, distributional::variance)
    
    # Estimate correlation structure from in-sample residuals
    resids    <- map(combination_terms(models), residual_values, type = "response")
    resid_mat <- do.call(cbind, resids)
    fc_cov    <- var(resid_mat, na.rm = TRUE)
    fc_cor    <- suppressWarnings(stats::cov2cor(fc_cov))
    fc_cor[!is.finite(fc_cor)] <- 0
    
    h <- length(dists[[1]])
    
    # mu_h  = sum_i  w_i * mu_i_h
    # var_h = sum_ij w_i * w_j * sigma_i_h * sigma_j_h * rho_ij
    #       = (w * sigma_h)^T Cor (w * sigma_h)   [avoids diag() scalar issue]
    mu <- map_dbl(seq_len(h), function(t) {
      sum(weights * map_dbl(fc_means, `[`, t))
    })
    sigma2 <- map_dbl(seq_len(h), function(t) {
      ws <- weights * sqrt(map_dbl(fc_vars, `[`, t))
      as.numeric(ws %*% fc_cor %*% ws)
    })
    
    fc <- distributional::dist_normal(mu, sqrt(pmax(sigma2, 0)))
  } else {
    pt_means <- map(dists, mean)
    h <- length(pt_means[[1]])
    mu <- map_dbl(seq_len(h), function(t) sum(weights * map_dbl(pt_means, `[`, t)))
    fc <- distributional::dist_degenerate(mu)
  }
  with_forecast_regressors(fc, regressors)
}

#' @export
generate.model_combination <- function(x, new_data, specials, ...) {
  if(".innov" %in% names(new_data)) {
    abort(c(
      "Innovations can't be given for a combination of models.",
      "i" = "Each model of the combination is simulated with its own innovations."
    ))
  }
  terms <- map(x$models, term_sims, new_data = new_data, ...)
  sims <- unlist(map(terms, `[[`, "sims"), recursive = FALSE)
  regressors <- common_regressors(map(terms, `[[`, "regressors"))
  new_data[names(regressors)] <- regressors
  new_data[[".sim"]] <- Reduce(`+`, map2(sims, x$weights, `*`))
  new_data
}

#' @export
fitted.model_combination <- function(object, ...) {
  fits <- map(combination_terms(object$models), fitted_values, ...)
  Reduce(`+`, map2(fits, object$weights, `*`))
}

#' @export
residuals.model_combination <- function(object, type = "response", ...) {
  res <- map(combination_terms(object$models), residual_values, type = "response", ...)
  Reduce(`+`, map2(res, object$weights, `*`))
}

# ---- sum / mean / weighted.mean for model columns ----

#' Combine model columns via sum, mean, or weighted mean
#' 
#' These methods combine model columns of a mable (within
#' [dplyr::mutate()]) into a combination of their models, as a
#' [model data frame][model_data_frame]. The forecast distributions of the
#' combination are found from all of its models jointly, using the
#' covariance of their residuals, so the result doesn't depend on the order
#' in which models are listed.
#' 
#' @param x The first model column.
#' @param ... Additional model columns to include in the combination.
#' @param w A numeric vector of weights, one per model (will be normalised to
#'   sum to 1).
#' @param na.rm Ignored; present for compatibility with the `Summary` generic.
#' 
#' @return A combination of the models, as a model data frame.
#' 
#' @seealso [combination_ensemble()], [combination_weighted()]
#' @keywords internal
#' @name model_combination_ops
NULL

#' @rdname model_combination_ops
#' @export
Summary.mdl_lst <- function(..., na.rm = FALSE) {
  if(.Generic != "sum") {
    abort(paste0("`", .Generic, "` is not meaningful for models."))
  }
  cols <- name_models(list(...), exprs = as.list(substitute(list(...)))[-1L])
  new_combination(cols, rep(1, length(cols)))
}

#' @rdname model_combination_ops
#' @export
mean.mdl_lst <- function(x, ...) {
  cols <- name_models(list(x, ...), exprs = as.list(substitute(list(x, ...)))[-1L])
  new_combination(cols, rep(1 / length(cols), length(cols)))
}

#' @rdname model_combination_ops
#' @importFrom stats weighted.mean
#' @export
weighted.mean.mdl_lst <- function(x, w, ...) {
  if(!is.numeric(w)) {
    cli::cli_abort(
      c("{.arg w} must be a numeric vector of weights.",
        "i" = "Did you forget to name the argument? Use {.code weighted.mean(..., w = <weights>)}.")
    )
  }
  cols <- name_models(list(x, ...), exprs = as.list(substitute(list(x, ...)))[-1L])
  if(length(w) != length(cols)) {
    cli::cli_abort(
      c("{.arg w} must have length {length(cols)} (one weight per model column), but has length {length(w)}.")
    )
  }
  new_combination(cols, w / sum(w))
}

#' @export
Summary.mdl_ts <- function(..., na.rm = FALSE) abort_model_arithmetic()
#' @export
mean.mdl_ts <- function(x, ...) abort_model_arithmetic()
#' @export
weighted.mean.mdl_ts <- function(x, w, ...) abort_model_arithmetic()
