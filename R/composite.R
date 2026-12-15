# Composite models
#
# A composite model (such as a decomposition or combination model) is stored as
# a model data frame (`mdl_df`) of the models it is made from, with a subclass
# (`mdl_df_decomposition`, `mdl_df_combination`) saying how they combine. In a
# mable, its model columns are shown as its parts (such as `dcmp$dcmp
# $season_adjust $season_year`), and modifiers (such as `bootstrap_iid()`)
# apply to its parts jointly as for any other model data frame.
#
# Unlike other model data frames, results computed from a composite (such as
# forecasts) are those of the combined model, labelled by the name of its
# column. These are computed from the models of each row, which are combined
# into a temporary model (`mdl_ts`) by `composite_row()`. Methods for generics
# that don't modify the models apply the generic to these combined models.
#
# Attributes common to composites:
# * `spec`: the composite's model specification, if it was estimated from one.
#   It is the specification of each combined model, so modifiers of the
#   specification (such as `bootstrap_iid(decomposition_model(...))`) modify
#   each combined model, independently across series.

new_composite <- function(x, class, ...) {
  mdl_wrap_col(new_mdl_df(x), c(class, "mdl_df_composite"), ...)
}

is_composite <- function(x) {
  inherits(x, "mdl_df_composite")
}

# Composite model specifications provide a `composite()` method, which
# estimates the composite for a single series, returning a composite with one
# row.
is_composite_spec <- function(x) {
  inherits(x, "mdl_spec") && is.function(x$composite)
}

# Combine the models of row `i` of a composite into a model (`mdl_ts`).
composite_row <- function(x, i) {
  UseMethod("composite_row")
}

# The model of row `i` of a model column, combining the models of composites.
col_row_model <- function(x, i) {
  if (is_composite(x)) composite_row(x, i) else vec_data(x)[[i]]
}

# The models of each row of a composite, combined, as a list of models.
composite_models <- function(x) {
  new_mdl_lst(lapply(seq_len(vec_size(x)), composite_row, x = x))
}

# The models of a row of a composite, combined into a NULL model if any of them
# is one (such as from failed estimation), as they give missing results.
composite_row_parts <- function(x, i) {
  lapply(unclass(x), col_row_model, i = i)
}

first_null_model <- function(models) {
  for (m in models) if (is_null_model(m)) return(m)
  NULL
}

# Restore the attributes of a composite after modifying its model columns.
restore_composite <- function(x, from) {
  attributes(x) <- attributes(from)
  x
}

# The names of a model data frame's model columns that modifiers apply to. The
# decomposition of a decomposition model isn't forecast, and so isn't modified.
model_parts <- function(x) {
  if (inherits(x, "mdl_df_decomposition")) setdiff(names(x), dcmp_col) else names(x)
}

# A model column from an estimated model (`mdl_ts`) or composite.
as_model_col <- function(x) {
  if (is_mdl_df(x)) x else new_mdl_lst(list(x))
}

# Models that are part of another model (such as the components of a
# decomposition model) must be a single model, rather than a model data frame
# of alternative models.
check_single_model <- function(x, call = caller_env()) {
  if (is_mdl_df(x) && !is_composite(x)) {
    abort(c(
      "A model data frame with several outputs can't be part of another model.",
      i = sprintf(
        "Its outputs %s are each a model of the response.",
        paste0("`", mdl_df_outputs(x), "`", collapse = ", ")
      )
    ), call = call)
  }
  x
}

# Combine the model data frames (with one row each, such as composites)
# estimated for each series into a model column. Series whose model data frame
# failed to estimate (giving a NULL model with `.safely`) have that NULL model
# for every model of the model data frame.
bind_composite_rows <- function(rows, call = caller_env()) {
  is_df <- vapply(rows, is_mdl_df, logical(1L))
  if (!any(is_df)) return(new_mdl_lst(rows))
  template <- rows[[which(is_df)[1L]]]
  rows[!is_df] <- lapply(rows[!is_df], null_composite_row, template = template)
  rbind_composite(rows, call = call)
}

null_composite_row <- function(null, template) {
  cols <- lapply(unclass(template), function(col) {
    if (is_mdl_df(col)) null_composite_row(null, col) else new_mdl_lst(list(null))
  })
  restore_composite(cols, template)
}

rbind_composite <- function(rows, call = caller_env()) {
  template <- rows[[1L]]
  nms <- names(template)
  for (row in rows) {
    if (!identical(names(row), nms)) {
      abort(c(
        "The models of a composite must be the same for every series.",
        i = sprintf(
          "Models %s and %s were estimated for different series.",
          paste0("`", nms, "`", collapse = ", "),
          paste0("`", names(row), "`", collapse = ", ")
        )
      ), call = call)
    }
  }
  cols <- lapply(set_names(nms), function(nm) {
    parts <- lapply(rows, `[[`, nm)
    if (is_mdl_df(parts[[1L]])) return(rbind_composite(parts, call = call))
    out <- new_mdl_lst(unlist(lapply(parts, vec_data), recursive = FALSE))
    attributes(out) <- attributes(parts[[1L]])
    out
  })
  out <- new_mdl_df(cols)
  attrs <- attributes(template)
  attrs <- attrs[setdiff(names(attrs), c("names", "row.names"))]
  for (nm in names(attrs)) attr(out, nm) <- attrs[[nm]]
  out
}

# A default name for a model column, specification or model in a composite:
# the lowercase name of its model (e.g. `ets`).
default_model_name <- function(x) {
  if (inherits(x, "mdl_df_decomposition")) return("dcmp")
  if (inherits(x, "mdl_df_combination")) return("cmbn")
  if (is_mdl_df(x) && !is.null(x %@% "depends")) {
    return(default_model_name(x[[mdl_df_outputs(x)[[1L]]]]))
  }
  if (inherits(x, "mdl_lst")) {
    for (m in vec_data(x)) if (!is_null_model(m)) return(default_model_name(m))
    return("model")
  }
  if (is_model(x)) x <- x$model
  if (is_composite_spec(x)) return(x$composite_name)
  if (inherits(x, "mdl_spec") && is.character(x$model)) {
    return(make.names(tolower(x$model)))
  }
  "model"
}

# Names for the models of a composite, from their names (`nms`), else their
# expressions (`exprs`) if they're symbols (or `fit$model`), else their
# default names. Duplicated names are made unique with a suffix (`_2`).
name_models <- function(x, nms = names2(x), exprs = NULL) {
  nms <- nms %||% rep("", length(x))
  for (i in seq_along(x)) {
    if (nms[i] != "") next
    expr <- exprs[[i]]
    if (is_call(expr, "$", n = 2) && is.symbol(expr[[3]])) expr <- expr[[3]]
    nms[i] <- if (is.symbol(expr) && !inherits(x[[i]], "mdl_spec")) {
      as_string(expr)
    } else {
      spec_call_name(expr, x[[i]]) %||% default_model_name(x[[i]])
    }
  }
  set_names(x, make_unique_names(nms))
}

# The lowercase name of the function creating a model definition (e.g.
# `snaive` for `fable::SNAIVE(value)`), within any modifiers.
spec_call_name <- function(expr, x) {
  if (!inherits(x, "mdl_spec") || is_composite_spec(x) || !is_call(expr)) return(NULL)
  fn <- call_name(expr)
  if (is.null(fn)) return(NULL)
  if (fn %in% c("bootstrap_iid", "bootstrap_block", "simulate_iid", "conformal_scp") &&
      length(expr) > 1) {
    return(spec_call_name(expr[[2]], x))
  }
  if (!identical(make.names(fn), fn)) return(NULL)
  tolower(fn)
}

# Names for the models of a model data frame estimated from specifications
# (such as the components of a decomposition model): their names (`nms`), else
# their response, or their default name if another model has the same response
# (such as alternative models of one variable). Duplicated names are made
# unique with a suffix (`_2`).
name_parts <- function(models, nms = names2(models),
                       defaults = map_chr(models, default_model_name)) {
  resp <- map_chr(models, function(m) part_response(m)[[1L]])
  shared <- resp %in% resp[duplicated(resp)]
  auto <- nms == ""
  nms[auto & !shared] <- resp[auto & !shared]
  nms[auto & shared] <- defaults[auto & shared]
  set_names(models, make_unique_names(nms))
}

make_unique_names <- function(x) {
  out <- x
  for (i in seq_along(x)) {
    if (!(out[i] %in% out[seq_len(i - 1L)])) next
    n <- 2L
    while (paste0(x[i], "_", n) %in% out) n <- n + 1L
    out[i] <- paste0(x[i], "_", n)
  }
  out
}

# Generics that don't modify the models are applied to the combined models of
# each row, giving the results of the composite (labelled by its column).
composite_method <- function(generic, env = caller_env()) {
  generic <- ensym(generic)
  new_function(
    exprs(object = , ... = ),
    expr((!!generic)(composite_models(object), ...)),
    env = env
  )
}

#' @export
forecast.mdl_df_composite <- composite_method(forecast)
#' @export
generate.mdl_df_composite <- composite_method(generate)
#' @export
fitted.mdl_df_composite <- composite_method(fitted)
#' @export
residuals.mdl_df_composite <- composite_method(residuals)
#' @export
response.mdl_df_composite <- composite_method(response)
#' @export
accuracy.mdl_df_composite <- composite_method(accuracy)
#' @export
augment.mdl_df_composite <- composite_method(augment)
#' @export
glance.mdl_df_composite <- composite_method(glance)
#' @export
components.mdl_df_composite <- composite_method(components)
#' @export
hypothesize.mdl_df_composite <- composite_method(hypothesize)
#' @export
interpolate.mdl_df_composite <- composite_method(interpolate)
#' @export
IRF.mdl_df_composite <- composite_method(IRF)
#' @export
outliers.mdl_df_composite <- composite_method(outliers)

#' @export
model_sum.mdl_df_composite <- function(x) {
  map_chr(vec_data(composite_models(x)), model_sum)
}

#' @export
conformal_scp.mdl_df_composite <- function(model, n_quantiles = 5000, min_calibration = 20, initial = 10) {
  abort("`conformal_scp()` doesn't support composite models (such as decomposition or combination models) yet.")
}

# Composites can only be combined with composites of the same structure,
# whose attributes are kept.
vec_ptype2_composite <- function(x, y, ...) {
  check_composite_compatible(x, y, ...)
  restore_mdl_df_modifier(vec_ptype2.mdl_df.mdl_df(x, y, ...), x)
}

vec_cast_composite <- function(x, to, ...) {
  check_composite_compatible(x, to, ...)
  restore_mdl_df_modifier(vec_cast.mdl_df.mdl_df(x, to, ...), to)
}

check_composite_compatible <- function(x, y, ...) {
  same <- identical(class(x), class(y)) && identical(names(x), names(y)) &&
    identical(x %@% "weights", y %@% "weights") &&
    identical(x %@% "depends", y %@% "depends")
  if (!same) {
    vctrs::stop_incompatible_type(
      x, y, ..., details = "Composite models can only be combined with composites of the same models."
    )
  }
}

#' @rawNamespace S3method(vec_ptype2, mdl_df_composite.mdl_df_composite, vec_ptype2_composite)
#' @rawNamespace S3method(vec_cast, mdl_df_composite.mdl_df_composite, vec_cast_composite)
#' @rawNamespace S3method(vec_ptype2, mdl_df_combination.mdl_df_combination, vec_ptype2_composite)
#' @rawNamespace S3method(vec_ptype2, mdl_df_decomposition.mdl_df_decomposition, vec_ptype2_composite)
#' @rawNamespace S3method(vec_cast, mdl_df_combination.mdl_df_combination, vec_cast_composite)
#' @rawNamespace S3method(vec_cast, mdl_df_decomposition.mdl_df_decomposition, vec_cast_composite)
NULL
