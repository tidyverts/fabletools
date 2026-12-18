# A `mdl_df` is a model data frame: a data frame whose rows are series
# and whose columns are model columns (`mdl_lst`, or nested `mdl_df`), cut
# from the same mable. Unlike a mable (`mbl_df`) it has no key of its own; row
# identity is positional, inherited from the mable it came from.
#
# While mables still carry "mdl_df" as a trailing class (dropped in v1.1.0),
# and mables saved with fabletools <= 0.8.0 lead with it, `.mdl_df` methods
# can also catch mables. These are dispatched again as mables instead.
new_mdl_df <- function(x = list()){
  x <- as.list(x)
  if(any(names2(x) == "")) {
    abort("All model columns of a model data frame must be named.")
  }
  if(anyDuplicated(names(x))) {
    abort("Model columns of a model data frame must have unique names.")
  }
  if(!all(map_lgl(x, is_model_col))) {
    abort("A model data frame can only contain model columns (`mdl_lst` or `mdl_df`).")
  }
  n <- unique(map_int(x, vec_size))
  if(length(n) > 1) {
    abort("Model columns of a model data frame must contain the same number of models.")
  }
  tibble::new_tibble(x, nrow = if(length(n)) n else 0L, class = "mdl_df")
}

is_mdl_df <- function(x){
  inherits(x, "mdl_df") && !is_mable(x) && !is_mable_shaped(x)
}

is_model_col <- function(x){
  inherits(x, "mdl_lst") || is_mdl_df(x)
}

# The response variable(s) of a model column, or NULL if it contains no models
model_col_response <- function(x){
  if(is_mdl_df(x)) return(response_vars(x))
  mdl <- detect_model(x)
  if(is.null(mdl)) NULL else response_vars(mdl)
}

#' Model data frames
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Model columns of a mable can be combined with `cbind()` into a model data
#' frame: a data frame of model columns (with the `mdl_df` class) holding
#' several models for each series. A model data frame is created within
#' [dplyr::mutate()] (e.g. `mutate(fit, grp = cbind(ets, arima))`), and is
#' stored in the mable as a single model column. `rbind()` stacks the rows of
#' model data frames with the same model columns, which are matched by name.
#'
#' @details
#' Unnamed model columns are named after their expression, with `fit$ets`
#' named `ets`. Unnamed model data frames are extended with their model
#' columns, while named model data frames are nested within the new one, so
#' `cbind(grp, arima)` adds `arima` to the models of `grp`, and
#' `cbind(grp = grp, arima)` gives a model data frame containing `grp` and
#' `arima`. The model columns must all contain the same number of models (one
#' for each series in the mable).
#'
#' When printed within a mable, a model data frame is shown as a column for
#' each of its models, under the name of its column (such as `grp$ets`
#' followed by `$arima`).
#'
#' Results computed from a mable include each model of a model data frame (or
#' each of its outputs, see "Forecasting regressors" below), labelled in the `.model` column by the string `"<name>$<model>"` (e.g.
#' `"grp$ets"`). This applies to
#' [forecast()], [generate()], [accuracy()], [fitted()], [residuals()],
#' [augment()], [glance()], [tidy()], [components()] and [hypothesize()].
#' These labels must be unique, so results can't be computed from a mable that
#' also has a model column named `grp$ets`.
#' Generics that modify the models, such as [refit()] and [stream()], return
#' the model data frame with its models replaced. Model data frames can also
#' be used with:
#'
#' * [report()] and [equation()], for a mable with a single model.
#' * [tidyr::pivot_longer()] and [tidyr::gather()], which replace the model
#'   data frames being pivoted with their models (named `<name>$<model>`).
#' * [simulate_analytical_iid()] and [conformal_scp()], which are applied to each of its
#'   models.
#' * [simulate_bootstrap_iid()] and [simulate_bootstrap_block()], which sample jointly across
#'   all of its models: the same historical time point (or block) is
#'   drawn for each model and series at a given step of each path, so their
#'   forecasts share the same resampled residuals. This includes the models of
#'   bootstrapped or reconciled columns within the model data frame.
#'
#' The reconciliation functions (such as [reconcile_mint()]) are applied to
#' each of its model columns separately, as reconciliation is across the series
#' of a model, not across models.
#'
#' [interpolate()] requires a mable with a single model column, which can't be
#' a model data frame (other than a composite model).
#'
#' @section Composite models:
#' Composite models, such as [decomposition_model()] and [combination_model()]
#' (or model columns combined with arithmetic, e.g. `(ets + arima)/2`), are
#' model data frames of the models they are made from. Unlike other model data
#' frames, the results computed from a composite are those of the combined
#' model, labelled by its column name (e.g. `"dcmp"`), and its models are
#' modified, refit and printed as for other model data frames. [tidy()] and
#' [coef()] give the estimates of each of its models (such as
#' `"dcmp$season_adjust"`), while [glance()] summarises the combined model
#' with the variance of its residuals (`sigma2`), or with the glance of its
#' model if it has one (such as a decomposition model with one component). A
#' composite can contain other composites, but not model data frames with
#' several outputs.
#'
#' @section Forecasting regressors:
#' Model specifications can also be combined with `cbind()`, giving a model
#' data frame specification which [model()] estimates into a model data frame
#' column, such as `model(data, sys = cbind(TSLM(Trips ~ GDP), ARIMA(GDP)))`.
#' Its models are named by the names given, else their response (`Trips` and
#' `GDP`), and models with the same response are named after their model (such
#' as `ets` and `ets_2`).
#'
#' When a model uses a variable (such as a regressor) that another model of
#' a model data frame models, that model supplies its future values. This
#' applies to every model data frame, so model columns combined with `cbind()`
#' give the same model as the specification (e.g.
#' `mutate(fit, sys2 = cbind(arima, sys$GDP))` forecasts the regressor of
#' `arima` with the model of `GDP` from `sys`). As the model columns of a
#' mable model its response, models of regressors are only found within model
#' data frames. Its
#' forecasts are then ex-ante forecasts, which use forecasts of the regressors
#' rather than their observed future values. This is a conditional model of
#' the response given its regressors, together with marginal models of the
#' regressors, and the models of regressors can themselves use regressors
#' supplied by other models. Regressors are matched by variable, so
#' `ARIMA(log(GDP))` supplies `GDP`. A variable can't be modelled by more than
#' one model, and models can't use each other's variables (use a multivariate
#' model such as `VAR()` instead).
#'
#' The outputs of a model data frame are the models that no other model uses,
#' and they must all model the same response (that of the mable). Its results
#' are those of its outputs: with one output (such as `TSLM(Trips ~ GDP)`), the
#' results are labelled by its column name (`"sys"`), as for composite models,
#' and with several (such as alternative models of `Trips` which share a model
#' of `GDP`), they are labelled `"sys$<output>"`. [tidy()] and [coef()] give
#' the estimates of every model, and [refit()] and [stream()] modify every
#' model.
#'
#' Regressors given in `new_data` are used as given, rather than forecast by
#' their models, which allows forecasts conditional on scenarios of the
#' regressors. Otherwise:
#'
#' * Outputs forecast from sample paths (such as those modified by
#'   [simulate_bootstrap_iid()] or [simulate_analytical_iid()], or within a model data frame
#'   modified by them) simulate each sample path from simulated sample paths of
#'   their regressors, so their forecasts include the regressors' uncertainty.
#'   [generate()] always simulates the regressors.
#' * Other outputs are forecast from the means of the forecasts of their
#'   regressors, with a warning that their forecast distributions don't include
#'   the regressors' uncertainty.
#'
#' The forecasts of the regressors are added to the fable as distributions,
#' like regressors given in `new_data`: the forecast distributions of their
#' models, or the sample distributions of the paths of the regressors used by
#' the sample paths of the response (matched by position). The results of
#' [generate()] include the sample paths of the regressors. A combination of
#' outputs includes a regressor only if its outputs use the same forecasts (or
#' paths) of it. Regressors given in `new_data` can also be distributions, such
#' as the forecasts of regressors from an earlier fable (see [forecast()]).
#'
#' Bootstrapping the model data frame jointly with [simulate_bootstrap_iid()] keeps the
#' correlation between the residuals of the response and its regressors, and
#' outputs sharing a model of their regressors are simulated from the same
#' paths of their regressors. Outputs can be ensembled with
#' [combination_ensemble()] (e.g. `mutate(fit, ens = combination_ensemble(sys))`),
#' which combines each output together with the models of its regressors. The
#' models of regressors shared by several outputs are forecast once for all of
#' them, so each sample path of the ensemble uses the same path of the
#' regressors for every output.
#'
#' Model data frame specifications can be part of composite models, such as
#' `decomposition_model(STL(Trips), cbind(TSLM(season_adjust ~ GDP), ARIMA(GDP)))`
#' and `(cbind(TSLM(Trips ~ GDP), ARIMA(GDP)) + ETS(Trips))/2`, if they have a
#' single output. The models of a regressor are estimated for each series, so a
#' regressor shared by several series (such as national GDP for regional
#' series) is currently modelled, and simulated, separately for each of them.
#'
#' As model data frames are data frames, they are spliced into columns by
#' [dplyr::mutate()] unless named (so use `mutate(fit, avg = mean(ets, arima))`
#' rather than `mutate(fit, mean(ets, arima))`).
#'
#' @param ... Model columns (`mdl_lst`) or model data frames (`mdl_df`) to
#' combine.
#' @param deparse.level For `cbind()`, how unnamed arguments are named. With
#' `1` (the default) unnamed symbols (or `fit$model`) are used as names, and
#' with `2` other expressions are also deparsed into names. With `0`, unnamed
#' model columns aren't allowed. Unused by `rbind()`.
#'
#' @return A model data frame, with the `mdl_df` class.
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE) && requireNamespace("tsibbledata", quietly = TRUE)
#' library(fable)
#' library(dplyr)
#' fit <- as_tsibble(cbind(mdeaths, fdeaths), pivot_longer = TRUE) %>%
#'   model(ets = ETS(value), lm = TSLM(value ~ trend() + season()))
#'
#' # Combine the models of each series
#' fit_grp <- fit %>%
#'   transmute(grp = cbind(ets, lm))
#' fit_grp
#'
#' # The results include each model of the model data frame
#' fit_grp %>%
#'   forecast(h = "1 year")
#' accuracy(fit_grp)
#'
#' # Forecast the regressors of a model with models of the regressors
#' aus_economy <- tsibbledata::global_economy %>%
#'   filter(Country == "Australia")
#' fit <- aus_economy %>%
#'   model(sys = cbind(TSLM(log(GDP) ~ log(Population)), ARIMA(log(Population))))
#' fit
#'
#' # Forecast from sample paths, including the uncertainty of the regressors
#' fit %>%
#'   mutate(sys = simulate_bootstrap_iid(sys, times = 1000)) %>%
#'   forecast(h = 10)
#'
#' @name model_data_frame
#' @export
cbind.mdl_lst <- function(..., deparse.level = 1){
  dots <- list(...)
  if(any(map_lgl(dots, is_mable))) {
    if(any(map_lgl(dots, inherits, "mdl_lst"))) {
      abort(c(
        "Model columns can't be added to a mable with `cbind()`.",
        i = "Use `mutate()` to add model columns, e.g. `mutate(fit, ets2 = ets)`."
      ))
    }
    return(base::cbind.data.frame(..., deparse.level = deparse.level))
  }

  # cbind() is dispatched internally, so the names of unnamed arguments are
  # recovered from the caller's expressions (as with cbind.data.frame()).
  exprs <- as.list(substitute(list(...)))[-1L]
  nms <- names2(dots)
  cols <- list()
  for(i in seq_along(dots)) {
    x <- dots[[i]]
    if(!is_model_col(x)) {
      abort(sprintf(
        "Only model columns (`mdl_lst` or `mdl_df`) can be combined into a model data frame, not <%s>.",
        vec_ptype_full(x)
      ))
    }
    if(nms[i] == "" && is_mdl_df(x)) {
      # Unnamed model data frames are extended with their component columns
      cols <- c(cols, as.list(x))
      next
    }
    if(nms[i] == "") {
      expr <- exprs[[i]]
      # Name `fit$ets` as `ets`, as it would be if used within the mable.
      if(is_call(expr, "$", n = 2) && is.symbol(expr[[3]])) expr <- expr[[3]]
      nms[i] <- if(deparse.level >= 1 && is.symbol(expr)) {
        as_string(expr)
      } else if(deparse.level == 2) {
        paste(deparse(exprs[[i]]), collapse = " ")
      } else {
        abort("All model columns being combined into a model data frame must be named.")
      }
    }
    cols <- c(cols, set_names(list(x), nms[i]))
  }
  # Models of the regressors of other models forecast them (see
  # `new_mdl_df_graph()`).
  new_mdl_df_graph(cols)
}

#' @rdname model_data_frame
#' @export
cbind.mdl_df <- cbind.mdl_lst

#' @rdname model_data_frame
#' @export
rbind.mdl_df <- function(..., deparse.level = 1){
  dots <- list(...)
  if(any(map_lgl(dots, is_mable_shaped))) {
    return(base::rbind.data.frame(..., deparse.level = deparse.level))
  }
  vec_rbind(!!!unname(dots))
}

#' @export
vec_ptype2.mdl_df.mdl_df <- function(x, y, ...){
  if(is_legacy_mable(x) || is_legacy_mable(y)) return(vec_ptype2(upgrade_mable(x), upgrade_mable(y), ...))
  if(!setequal(names(x), names(y))) {
    abort("Can't combine model data frames with different model columns.")
  }
  restore_spec(new_mdl_df(vctrs::tib_ptype2(x, y, ...)), x)
}

#' @export
vec_cast.mdl_df.mdl_df <- function(x, to, ...){
  if(is_legacy_mable(x) || is_legacy_mable(to)) return(vec_cast(upgrade_mable(x), upgrade_mable(to), ...))
  if(!setequal(names(x), names(to))) {
    abort("Can't convert between model data frames with different model columns.")
  }
  restore_spec(new_mdl_df(vctrs::tib_cast(x, to, ...)), to)
}

# The specification a model data frame was estimated from (if any) is kept
restore_spec <- function(x, from) {
  attr(x, "spec") <- from%@%"spec"
  x
}

# Model data frames modified jointly (by the bootstrap modifiers) can only be
# combined with those modified in the same way.
#' @rawNamespace S3method(vec_ptype2, mdl_df.mdl_df_simulate_bootstrap_iid, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df.mdl_df_simulate_bootstrap_block, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_iid.mdl_df, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_iid.mdl_df_simulate_bootstrap_iid, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_iid.mdl_df_simulate_bootstrap_block, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_block.mdl_df, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_block.mdl_df_simulate_bootstrap_iid, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_ptype2, mdl_df_simulate_bootstrap_block.mdl_df_simulate_bootstrap_block, vec_ptype2_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df.mdl_df_simulate_bootstrap_iid, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df.mdl_df_simulate_bootstrap_block, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_iid.mdl_df, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_iid.mdl_df_simulate_bootstrap_iid, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_iid.mdl_df_simulate_bootstrap_block, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_block.mdl_df, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_block.mdl_df_simulate_bootstrap_iid, vec_cast_mdl_df_modified)
#' @rawNamespace S3method(vec_cast, mdl_df_simulate_bootstrap_block.mdl_df_simulate_bootstrap_block, vec_cast_mdl_df_modified)
NULL

vec_ptype2_mdl_df_modified <- function(x, y, ...){
  if(!identical(class(x), class(y))) {
    vctrs::stop_incompatible_type(x, y, ..., details = "Model data frames with different modifiers can't be combined.")
  }
  restore_mdl_df_modifier(vec_ptype2.mdl_df.mdl_df(x, y, ...), x)
}

vec_cast_mdl_df_modified <- function(x, to, ...){
  if(!identical(class(x), class(to))) {
    vctrs::stop_incompatible_cast(x, to, ..., details = "Model data frames with different modifiers can't be combined.")
  }
  restore_mdl_df_modifier(vec_cast.mdl_df.mdl_df(x, to, ...), to)
}

# Keep the classes and attributes of a modified (or composite) model data frame
restore_mdl_df_modifier <- function(x, from){
  attrs <- attributes(from)
  for (nm in setdiff(names(attrs), c("names", "row.names"))) attr(x, nm) <- attrs[[nm]]
  x
}

#' @export
mable_vars.mdl_df <- function(x){
  if(is_legacy_mable(x)) return(mable_vars(upgrade_mable(x)))
  if(is_mable(x)) return(NextMethod())
  names(x)
}

#' @export
response_vars.mdl_df <- function(x){
  if(is_legacy_mable(x)) return(response_vars(upgrade_mable(x)))
  if(is_mable(x)) return(NextMethod())
  # The response of its outputs (the models no other model uses)
  unique(unlist(map(unclass(x)[mdl_df_outputs(x)], model_col_response), use.names = FALSE))
}

#' @export
model_sum.mdl_df <- function(x){
  if(is_legacy_mable(x)) return(model_sum(upgrade_mable(x)))
  if(is_mable(x)) return(NextMethod())
  if(is_composite(x)) return(map_chr(vec_data(composite_models(x)), model_sum))
  # One summary per row, combining the summaries of each model in the model data frame.
  row_sum <- map(unclass(x), function(col) {
    if(is_mdl_df(col)) paste0("<", model_sum(col), ">") else map_chr(col, model_sum)
  })
  if(length(row_sum) == 0) return(character(NROW(x)))
  do.call(paste, c(unname(row_sum), sep = " + "))
}

type_sum.mdl_df <- function(x){
  if(is_legacy_mable(x)) return(pillar::type_sum(upgrade_mable(x)))
  if(is_mable(x)) return(NextMethod())
  "models"
}

tbl_sum.mdl_df <- function(x){
  if(is_legacy_mable(x)) return(tibble::tbl_sum(upgrade_mable(x)))
  if(is_mable(x)) return(NextMethod())
  c(`A model data frame` = paste(map_chr(dim(x), big_mark), collapse = " x "))
}

# Modifiers only apply to model data frames, not to mables (which can also have
# the `mdl_df` class)
check_mdl_df <- function(model, fn, call = caller_env()) {
  if(!is_mdl_df(model)) {
    abort(sprintf(
      "`%s()` must be applied to a model column, such as within `mutate()`, not to a mable.", fn
    ), call = call)
  }
}

# Apply a modifier to each model column of a model data frame
modify_mdl_df <- function(model, .f, ..., call = caller_env()) {
  check_mdl_df(model, as_string(substitute(.f)), call = call)
  out <- unclass(model)
  parts <- model_parts(model)
  out[parts] <- lapply(out[parts], .f, ...)
  attributes(out) <- attributes(model)
  out
}

# The model columns of a mable, with model data frames replaced by their columns
mable_model_cols <- function(x){
  unpack_model_results(as.list(x)[mable_vars(x)])
}

# Splice the data frame results of `mdl_df` columns (from `dispatch_mdl_df()`)
# into top-level columns named `<name>$<model>`, so
# every model's results can be pivoted into a single `.model` column.
unpack_model_results <- function(x, call = caller_env()){
  unpack <- function(x) {
    out <- map2(x, names(x), function(col, nm) {
      # Composites (such as decomposition models) are a single model
      if(!is.data.frame(col) || is_composite(col)) return(set_names(list(col), nm))
      res <- unpack(result_cols(col))
      set_names(res, paste0(nm, "$", names(res)))
    })
    unlist(unname(out), recursive = FALSE) %||% list()
  }
  out <- unpack(x)
  check_model_labels(names(out), names(x), call = call)
  out
}

# Models of a model data frame column are labelled `<name>$<model>`, which can match the name
# of another model column.
check_model_labels <- function(labels, cols, call = caller_env()){
  dup <- unique(labels[duplicated(labels)])
  if(length(dup) == 0L) return(invisible(labels))
  dup <- dup[1]
  grp <- sub("\\$.*", "", dup)
  abort(if(dup %in% cols && grp %in% cols) {
    sprintf("Model labels must be unique; `%s` is both a column and a model of `%s`.", dup, grp)
  } else {
    sprintf("Model labels must be unique; `%s` labels more than one model.", dup)
  }, call = call)
}
