# Model data frames whose models forecast the regressors of other models
#
# `cbind()` on model specifications gives a model data frame specification,
# which is estimated into a model data frame with a column for each of its
# models (named by the names given, else their response). When a model uses a
# variable that another model models (such as a regressor), the model of that
# variable supplies its future values when forecasting. This factorises the
# joint model of the variables into a conditional model of the response given
# its regressors, and marginal models of the regressors: p(y, x) = p(y | x) p(x).
#
# This applies to every model data frame, whether estimated from a
# specification or combined from the model columns of a mable with `cbind()`.
# The dependencies are found from the variables each model uses and models (see
# `mdl_df_depends()`): a list with an element for each model column, naming the
# column supplying each variable it uses. They are found from the model columns
# whenever they're needed, rather than stored, so that they follow the columns
# (when renamed or subset). The outputs of the model data frame are the models that no other model
# uses, which give its response and results:
#
# * With dependencies and one output, it is a composite (see `is_composite()`),
#   whose results are those of its output, forecast with its regressors forecast
#   by their models.
# * Otherwise its results are those of each output (labelled
#   `<name>$<output>`). An output using other models gives the results of the
#   composite of the output and the models it uses (see `result_cols()`).
#
# In a model data frame without any dependencies (such as alternative models of
# the response), every model is an output.

#' @rdname model_data_frame
#' @export
cbind.mdl_spec <- function(..., deparse.level = 1){
  specs <- list(...)
  if(!all(map_lgl(specs, inherits, "mdl_spec"))) {
    abort("Model specifications can only be combined with other model specifications.")
  }
  # The default names of models sharing a response are found from their
  # expressions (e.g. `naive` for `NAIVE(y)`, which is estimated as a `RW()`).
  # cbind() is dispatched internally, so these are recovered from the
  # caller's expressions (as with cbind.data.frame()).
  exprs <- as.list(substitute(list(...)))[-1L]
  defaults <- map2_chr(specs, exprs, function(x, expr) {
    spec_call_name(expr, x) %||% default_model_name(x)
  })

  # Unnamed model data frame specifications are extended with their models
  nms <- names2(specs)
  models <- list()
  for(i in seq_along(specs)) {
    if(nms[i] == "" && is_mdl_df_spec(specs[[i]])) {
      parts <- specs[[i]]$extra$models
      parts_defaults <- specs[[i]]$extra$default_names
    } else {
      parts <- set_names(specs[i], nms[i])
      parts_defaults <- defaults[i]
    }
    models <- c(models, set_names(
      map2(parts, parts_defaults, function(m, d) structure(list(m), default_name = d)),
      names2(parts)
    ))
  }
  new_mdl_df_spec(
    map(models, `[[`, 1L),
    map_chr(models, function(x) x%@%"default_name")
  )
}

is_mdl_df_spec <- function(x) {
  inherits(x, "mdl_spec") && isTRUE(x$mdl_df_spec)
}

# A model data frame specification of model specifications `models`, with the
# names of models sharing a response defaulting to `default_names`.
new_mdl_df_spec <- function(models, default_names) {
  # The specification is of the response of its output: the first model whose
  # response isn't used by another model.
  output <- models[[spec_output(models)]]
  mdl_df_model <- new_model_class(
    "model data frame",
    train = function(...) abort("Model data frame specifications are estimated as a model data frame of their models."),
    specials = new_specials(xreg = function(...) NULL),
    composite = function(.data) estimate_mdl_df_spec(.data, self),
    composite_name = default_model_name(output),
    mdl_df_spec = TRUE
  )
  new_model_definition(
    mdl_df_model, !!new_quosure(model_lhs(output), formula_env(output$formula)),
    models = set_names(models, names2(models)), default_names = unname(default_names)
  )
}

formula_env <- function(f) {
  if(is_quosure(f)) quo_get_env(f) else environment(f) %||% empty_env()
}

# The position of the first model specification whose response variables aren't
# used by the other models, found from the variables of their formulas.
spec_output <- function(models) {
  rhs_vars <- function(x) {
    if(is_composite_spec(x)) return(unlist(lapply(x$extra$models, rhs_vars)))
    all.vars(model_rhs(x))
  }
  used <- lapply(seq_along(models), function(i) unlist(lapply(models[-i], rhs_vars)))
  is_output <- map2_lgl(models, used, function(m, u) !any(all.vars(model_lhs(m)) %in% u))
  if(any(is_output)) which(is_output)[[1L]] else 1L
}

# Estimate a model data frame specification for a single series, as a model
# data frame with one row.
estimate_mdl_df_spec <- function(.data, .model) {
  fits <- map(.model$extra$models, function(x) check_single_model(estimate(.data, x)))
  fits <- name_parts(fits, defaults = .model$extra$default_names)
  new_mdl_df_graph(map(fits, as_model_col), spec = .model)
}

# A model data frame of model columns `cols`, checking the dependencies between
# its models (see `model_depends()`). A model data frame with dependencies and a
# single output is a composite (see `is_composite()`), whose results are those
# of its output (see `composite_row.mdl_df()`). Its specification (`spec`) is
# that of the model data frame it was estimated from, if any.
new_mdl_df_graph <- function(cols, spec = NULL, call = caller_env()) {
  depends <- model_depends(cols, call = call)
  check_output_responses(cols, depends, call = call)
  x <- new_mdl_df(cols)
  if(has_depends(depends)) attr(x, "spec") <- spec
  x
}

# The variables of the data that a model (or the models of a model column)
# uses, other than its response: the variables of its formula's right hand side
# (such as regressors) and the time-varying parameters of its transformation.
# Specials such as `trend()` don't use any variables of the data. The variables
# used by the models of a model data frame are those that its models don't model.
model_inputs <- function(x) {
  if(is_mdl_df(x)) {
    cols <- unclass(x)
    return(setdiff(
      unlist(lapply(cols, model_inputs)),
      unlist(lapply(cols, model_col_response))
    ))
  }
  if(inherits(x, "mdl_lst")) x <- detect_model(vec_data(x))
  if(is.null(x) || is_null_model(x)) return(character())
  vars <- c(all.vars(model_rhs(x$model)), model_transformation_params(x))
  setdiff(unique(vars), part_response(x))
}

# The model columns (named) supplying the variables used by each of the model
# columns `cols`. A model supplies a variable if it is its response, so
# `ARIMA(log(GDP))` supplies `GDP` (and a model using `log(GDP)` applies the
# transformation itself).
model_depends <- function(cols, call = caller_env()) {
  resp <- map(cols, model_col_response)
  depends <- map2(map(cols, model_inputs), resp, function(vars, own) {
    vars <- setdiff(vars, own)
    suppliers <- map(vars, function(v) names(resp)[map_lgl(resp, function(r) v %in% r)])
    names(suppliers) <- vars
    if(any(lengths(suppliers) > 1L)) {
      v <- vars[lengths(suppliers) > 1L][[1L]]
      abort(c(
        sprintf("`%s` is modelled by more than one model (%s), so its forecasts are ambiguous.",
                v, paste0("`", suppliers[[v]], "`", collapse = ", ")),
        i = "Use a single model for each regressor of the other models."
      ), call = call)
    }
    unlist(suppliers[lengths(suppliers) == 1L])
  })
  depends <- map(depends, function(x) x %||% set_names(character(), character()))
  graph_order(depends, on_cycle = function(path) {
    abort(c(
      sprintf("The models depend on each other's variables (%s).", paste0("`", path, "`", collapse = " uses ")),
      i = "Use a multivariate model (such as `VAR()`) for variables that depend on each other."
    ), call = call)
  })
  depends
}

# The outputs of a model data frame must model the same response, as the
# models of a mable do.
check_output_responses <- function(cols, depends, call = caller_env()) {
  outputs <- graph_outputs(depends)
  resp <- compact(map(cols[outputs], model_col_response))
  if(length(unique(resp)) > 1L) {
    abort(c(
      "The models of a model data frame must model the same response, unless they model the regressors of another model.",
      i = sprintf(
        "%s aren't used by the other models, but model %s.",
        paste0("`", outputs, "`", collapse = ", "),
        paste0("`", unique(unlist(resp)), "`", collapse = ", ")
      )
    ), call = call)
  }
}

# The dependencies between the models of a model data frame (see
# `model_depends()`), found from its model columns.
mdl_df_depends <- function(x, call = caller_env()) {
  model_depends(unclass(x), call = call)
}

has_depends <- function(depends) {
  any(lengths(depends) > 0L)
}

# The outputs of a model data frame: the models that no other model uses.
mdl_df_outputs <- function(x) {
  graph_outputs(mdl_df_depends(x))
}

# The model columns giving the results of a model data frame, named by their
# model. These are its outputs, each a composite of the output and the models
# supplying its variables (or the output alone if it uses none). Applied to
# results (a data frame of results for each model), these are its columns.
result_cols <- function(x) {
  if(!is_mdl_df(x)) return(unclass(x))
  depends <- mdl_df_depends(x)
  if(!has_depends(depends)) return(unclass(x))
  outputs <- graph_outputs(depends)
  set_names(lapply(outputs, output_view, x = x, depends = depends), outputs)
}

output_view <- function(x, output, depends) {
  nodes <- intersect(names(x), graph_reach(depends, output))
  if(length(nodes) == 1L) return(x[[output]])
  view <- new_mdl_df(unclass(x)[nodes])
  attr(view, "spec") <- x%@%"spec"
  view
}

# The models of row `i` of a model data frame, combined into a model of its
# outputs' response, without any variables supplied by its other models. A
# model data frame with a single output (a composite) gives a model of its
# output. With several outputs, it gives a model of each output (sharing the
# models of their regressors), which is only part of a combination (see
# `combination_terms()`).
#' @export
composite_row.mdl_df <- function(x, i) {
  parts <- composite_row_parts(x, i)
  if(!is.null(null <- first_null_model(parts))) return(null)
  depends <- mdl_df_depends(x)
  outputs <- graph_outputs(depends)
  fit <- structure(
    list(models = parts, depends = depends, outputs = outputs),
    class = "model_conditional"
  )
  output <- parts[[outputs[[1L]]]]
  spec <- x%@%"spec" %||% new_mdl_df_spec(list(output$model), default_model_name(output))
  new_composite_model(fit, output, response(output)[[".response"]], spec = spec)
}

# ---- Conditional models ----
# The models of each row of a conditional composite are combined into a
# temporary model with a `model_conditional` fit, which forecasts its output
# with the future values of its regressors supplied by their models.

conditional_output_models <- function(x) {
  x$models[x$outputs]
}

# The output of a conditional model with a single output. Conditional models
# with several outputs are only part of combinations, which use each output.
conditional_output_model <- function(x) {
  if(length(x$outputs) != 1L) {
    abort("A model with several outputs can only be used within a combination of its outputs.", call = caller_env())
  }
  x$models[[x$outputs]]
}

# Whether a model (`mdl_ts`) is a conditional model with several outputs, each
# a term of a combination.
is_output_group <- function(m) {
  inherits(m[["fit"]], "model_conditional") && length(m[["fit"]][["outputs"]]) > 1L
}

#' @export
model_sum.model_conditional <- function(x) {
  paste(map_chr(conditional_output_models(x), model_sum), collapse = ", ")
}

#' @export
report.model_conditional <- function(object, ...) {
  for(nm in names(object$models)) {
    cat(sprintf("Model `%s`:\n", nm))
    report(object$models[[nm]], ...)
    cat("\n")
  }
  invisible(object)
}

#' @export
forecast.model_conditional <- function(object, new_data, specials, ...) {
  output <- conditional_output_model(object)
  # The regressors of outputs forecast from sample paths are also simulated,
  # so that each sample path uses its own path of the regressors.
  times <- sim_times(output)
  if(times > 0) return(forecast_from_paths(object, new_data, times, ...))
  inputs <- supply_regressors(object, new_data, paths = FALSE, ...)
  fc <- as_forecast_distribution(forecast(output, new_data = inputs$new_data, ...))
  with_forecast_regressors(fc, inputs$regressors)
}

# The sample paths of the output, with the sample paths of the regressors
# supplied for them.
#' @export
generate.model_conditional <- function(x, new_data, specials, ...) {
  inputs <- supply_regressors(x, new_data, paths = TRUE, ...)
  sim <- generate(conditional_output_model(x), new_data = inputs$new_data, ...)
  if(length(inputs$regressors) == 0L) return(sim)
  key <- c(".rep", index_var(new_data))
  pos <- vec_match(as_tibble(sim)[key], as_tibble(new_data)[key])
  sim[names(inputs$regressors)] <- lapply(inputs$regressors, vec_slice, pos)
  sim
}

#' @export
fitted.model_conditional <- function(object, ...) {
  fitted_distribution(conditional_output_model(object), ...)
}

#' @export
residuals.model_conditional <- function(object, type = "innovation", ...) {
  residual_values(conditional_output_model(object), type = type, ...)
}

# Add the future values of the regressors used by a conditional model's output
# to `new_data`, from the models supplying them (in order, so that the models of
# a regressor's own regressors are used first). These are the simulated sample
# paths of the models (`paths = TRUE`, for replicated `new_data`), or else the
# means of their forecasts, with a warning that the forecasts of the output
# don't include their uncertainty. Regressors in `new_data` are used as given,
# and their models aren't used.
# Returns the `new_data` for the outputs, and the `regressors` supplied for the
# results: their sample paths, or their forecast distributions.
supply_regressors <- function(object, new_data, paths, ...) {
  given <- names(new_data)
  parts <- graph_reach(object$depends, object$outputs, follow = function(var, part) !var %in% given)
  parts <- setdiff(parts, object$outputs)
  if(length(parts) == 0L) return(list(new_data = new_data, regressors = list()))

  # Innovations given in `new_data` are those of the output
  innov <- new_data[[".innov"]]
  new_data[[".innov"]] <- NULL
  regressors <- list()
  for(part in parts) {
    model <- object$models[[part]]
    vars <- setdiff(part_response(model), given)
    if(paths) {
      new_data[vars] <- regressors[vars] <- sample_path_values(model, new_data, vars, ...)
    } else {
      fc <- as_forecast_distribution(forecast(model, new_data = new_data, ...))
      new_data[vars] <- distribution_means(fc, vars)
      regressors[vars] <- marginal_distributions(fc, vars)
    }
  }
  new_data[[".innov"]] <- innov

  if(!paths) {
    response <- unique(unlist(lapply(conditional_output_models(object), part_response)))
    warn_regressor_means(response, names(regressors))
  }
  list(new_data = new_data, regressors = compact(regressors))
}

# The values of `vars` in sample paths simulated from `model`, matched to the
# rows of the replicated `new_data`.
sample_path_values <- function(model, new_data, vars, ...) {
  sim <- generate(model, new_data = new_data, ...)
  key <- c(".rep", index_var(new_data))
  pos <- vec_match(as_tibble(new_data)[key], as_tibble(sim)[key])
  values <- if(".sim" %in% names(sim)) set_names(list(sim[[".sim"]]), vars) else as.list(sim)[vars]
  lapply(values, vec_slice, pos)
}

# The means of the variables `vars` of forecast distribution `fc`.
distribution_means <- function(fc, vars) {
  mu <- mean(fc)
  if(is.matrix(mu)) as.list(as.data.frame(mu))[vars] else set_names(list(mu), vars)
}

# The distributions of the variables `vars` of forecast distribution `fc`. The
# marginal distributions of multivariate normal distributions are found, while
# those of other multivariate distributions are left out (as NULL).
marginal_distributions <- function(fc, vars) {
  mu <- mean(fc)
  if(!is.matrix(mu)) return(set_names(list(fc), vars))
  if(!all(stats::family(fc) == "mvnorm")) return(set_names(vector("list", length(vars)), vars))
  sigma <- lapply(distributional::covariance(fc), diag)
  sigma <- do.call(rbind, sigma)
  colnames(mu) <- colnames(sigma) <- colnames(mu) %||% variate_names(fc)
  set_names(lapply(vars, function(v) distributional::dist_normal(mu[, v], sqrt(sigma[, v]))), vars)
}

# ---- Regressors of forecasts ----
# The future values of the regressors that a model's forecasts are conditional
# on, and which aren't in `new_data` (such as those forecast by the models of a
# model data frame), are attached to its forecast distribution. They are added
# to the fable of the forecasts alongside the regressors in `new_data`.

with_forecast_regressors <- function(fc, regressors) {
  regressors <- c(forecast_regressors(fc), regressors)
  attr(fc, "forecast_regressors") <- if(length(regressors) > 0L) regressors[!duplicated(names(regressors))]
  fc
}

forecast_regressors <- function(fc) {
  attr(fc, "forecast_regressors") %||% list()
}

# The regressors of several forecasts (or sample paths) which are the same for
# all of them, for the results of their combination. A regressor supplied with
# different values (such as from different models) is left out, as its values
# in the results would be ambiguous.
common_regressors <- function(regressors) {
  regressors <- unlist(regressors, recursive = FALSE)
  if(length(regressors) == 0L) return(list())
  groups <- split(regressors, factor(names(regressors), unique(names(regressors))))
  same <- map_lgl(groups, function(x) all(map_lgl(x[-1L], identical, x[[1L]])))
  lapply(groups[same], `[[`, 1L)
}

# The regressors simulated alongside sample paths `sim`, which aren't the
# columns of `new_data` or of the results.
sim_regressors <- function(sim, new_data, resp_vars = character()) {
  if(!is.data.frame(sim)) return(list())
  as.list(sim)[setdiff(names(sim), c(names(new_data), ".rep", ".innov", ".sim", resp_vars))]
}

# Future values of regressors in `new_data` can be distributions, which are
# drawn from for each sample path of the replicated `new_data` (`.rep`). The
# samples of sample distributions are drawn in order for each sample path, so
# that the paths of the regressors are kept when using the sample paths of
# earlier forecasts.
draw_regressors <- function(new_data) {
  is_dist <- map_lgl(new_data, inherits, "distribution")
  if(!any(is_dist)) return(new_data)
  path <- vec_group_id(new_data[[".rep"]] %||% rep(1L, NROW(new_data)))
  new_data[is_dist] <- lapply(new_data[is_dist], function(x) {
    out <- numeric(length(x))
    is_sample <- stats::family(x) == "sample"
    if(any(is_sample)) {
      samples <- distributional::parameters(x[is_sample])$x
      out[is_sample] <- map2_dbl(samples, path[is_sample], function(s, i) s[(i - 1L) %% length(s) + 1L])
    }
    if(any(!is_sample)) out[!is_sample] <- unlist(distributional::generate(x[!is_sample], 1L))
    out
  })
  new_data
}

# Parametric forecasts use the means of the distributions of regressors given
# in `new_data` (for forecasts of `resp_vars`), with a warning that the
# forecasts don't include their uncertainty.
regressor_means <- function(new_data, resp_vars) {
  is_dist <- map_lgl(new_data, inherits, "distribution") & !names(new_data) %in% resp_vars
  if(!any(is_dist)) return(new_data)
  new_data[is_dist] <- lapply(new_data[is_dist], mean)
  warn_regressor_means(resp_vars, names(new_data)[is_dist])
  new_data
}

warn_regressor_means <- function(response, regressors) {
  warn(c(
    sprintf(
      "Forecasts of %s use the means of %s, so their distributions don't include the regressors' uncertainty.",
      paste0("`", response, "`", collapse = ", "),
      paste0("`", regressors, "`", collapse = ", ")
    ),
    i = "Forecast from sample paths to include it, for example by modifying the model with `simulate_bootstrap_iid()` or `simulate_analytical_iid()`."
  ), class = "fabletools_warning_regressor_means",
  response = response, regressors = regressors)
}

# Evaluate `expr`, combining the warnings about regressors forecast from their
# means into a single warning (rather than one for every series and model).
combine_regressor_warnings <- function(expr) {
  found <- list()
  out <- withCallingHandlers(expr, fabletools_warning_regressor_means = function(w) {
    found[[length(found) + 1L]] <<- w
    tryInvokeRestart("muffleWarning")
  })
  if(length(found) > 0L) {
    warn_regressor_means(
      unique(unlist(lapply(found, `[[`, "response"))),
      unique(unlist(lapply(found, `[[`, "regressors")))
    )
  }
  out
}
