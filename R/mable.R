#' Create a new mable
#' 
#' A mable (model table) data class (`mbl_df`) is a tibble-like data structure 
#' for applying multiple models to a dataset. Each row of the mable refers to a
#' different time series from the data (identified by the key columns). A mable
#' must contain at least one column of time series models (`mdl_ts`), where the
#' list column itself (`mdl_lst`) describes how these models are related.
#' 
#' @inheritParams tsibble::tsibble
#' 
#' @param key Structural variable(s) that identify each model.
#' @param model Identifiers for the columns containing model(s).
#'
#' @export
mable <- function(..., key = NULL, model = NULL){
  as_mable(tibble(...), key = !!enquo(key), model = !!enquo(model))
}

#' Is the object a mable
#' 
#' @param x An object.
#' 
#' @export
is_mable <- function(x){
  inherits(x, "mbl_df")
}

#' Coerce a dataset to a mable
#' 
#' @param x A dataset containing a list model column.
#' @param ... Additional arguments passed to other methods.
#' 
#' @rdname as_mable
#' @export
as_mable <- function(x, ...){
  UseMethod("as_mable")
}

#' @rdname as_mable
#' 
#' @inheritParams mable
#' @param response A character vector of the response variable(s) of the
#' models. If `NULL`, the response variable(s) are taken from the models (and
#' must be provided if the mable contains no models).
#' 
#' @export
as_mable.data.frame <- function(x, key = NULL, model = NULL, response = NULL, ...){
  build_mable(x, key = !!enquo(key), model = model, response = response)
}

# The mable's `response` attribute is authoritative. If `response` is not
# provided it is taken from the `ptype` model, the `template` mable, or the
# models of `x` (#313).
#
# A mable without any models also keeps a prototype model (`ptype`), which
# gives the structure of results computed from it (see `mable_ptype()`).
build_mable <- function (x, key = NULL, key_data = NULL, model = NULL,
                         response = NULL, ptype = NULL, template = NULL) {
  if(!is.null(template)) {
    response <- response %||% response_vars(template)
    if(NROW(x) == 0) ptype <- ptype %||% mable_ptype(template)
  }
  if(!is.null(ptype)) response <- response %||% response_vars(ptype)

  model <- names(tidyselect::eval_select(all_of(model), data = x))
  if(length(model) == 0) {
    abort("A mable must contain at least one model.")
  }

  resp_var <- unique(compact(c(list(response), map(x[model], model_col_response))))
  if(length(resp_var) > 1){
    abort("A mable can only contain models with the same response variable(s).")
  }
  if(length(resp_var) == 0) {
    abort("The response variable(s) of a mable without any models must be specified with `response`.")
  }
  
  if (!is_null(key_data)){
    assert_key_data(key_data)
    key <- utils::head(names(key_data), -1L)
  }
  else {
    key <- names(tidyselect::eval_select(enquo(key), data = x))
    key_data <- group_data(group_by(x, !!!syms(key)))
  }
  
  if(any(map_int(key_data[[length(key_data)]], length) > 1)){
    abort("The result is not a valid mable. The key variables must uniquely identify each row.")
  }
  
  build_mable_meta(x, key_data, model, response = resp_var[[1]], ptype = ptype)
}

build_mable_meta <- function(x, key_data, model, response, ptype = NULL){
  # The models are kept in the order of their columns
  model <- intersect(names(x), model)
  # "mdl_df" is kept as a trailing class for one more release cycle so old
  # `inherits(x, "mdl_df")` checks in downstream code keep working; it will
  # be dropped in v1.1.0 per the NEWS.md deprecation notice.
  tibble::new_tibble(x, key = key_data, model = model, response = response,
                     ptype = if(NROW(x) == 0) ptype,
                     nrow = NROW(x), class = c("mbl_df", "mdl_df"), subclass = "mbl_df")
}

# A model without any data, used to give the structure of the results (such as
# forecasts) of a mable without any models (#313). It is kept by mables
# without any models, and otherwise obtained from the first model.
mable_ptype <- function(x){
  if(!is.null(ptype <- x%@%"ptype")) return(ptype)
  mdl <- first_model(as_tibble(x)[mable_vars(x)])
  if(is.null(mdl)) NULL else model_ptype(mdl)
}

first_model <- function(x){
  for(col in x) {
    mdl <- if(is_composite(col)) {
      if(vec_size(col) > 0) composite_row(col, 1L)
    } else if(is.data.frame(col)) first_model(result_cols(col)) else detect_model(col)
    if(!is.null(mdl)) return(mdl)
  }
  NULL
}

detect_model <- function(x){
  for(mdl in x) if(!is.null(mdl)) return(mdl)
  NULL
}

model_ptype <- function(x){
  data <- x$data[0,]
  fit <- structure(list(n = 0L, vars = model_response_cols(x)), class = "null_mdl")
  new_model.default(fit, x$model, data, x$response, x$transformation)
}

#' @export
as_tibble.mbl_df <- function(x, ...){
  attr(x, "key") <- attr(x, "model") <- attr(x, "ptype") <- NULL
  class(x) <- c("tbl_df", "tbl", "data.frame")
  as_tibble(x, ...)
}

tbl_sum.mbl_df <- function(x){
  out <- c(`A mable` = paste(map_chr(dim(x), big_mark), collapse = " x "))
  
  if(!is_empty(key(x))){
    out <- c(out, c("Key" = sprintf("%s [%s]",
                                    paste0(key_vars(x), collapse = ", "),
                                    map_chr(n_keys(x), big_mark))))
  }
  
  out
}

restore_mable <- function(data, template){
  data <- as_tibble(data)
  data_cols <- names(data)
  
  # key_vars <- setdiff(key_vars(template), data_cols)
  # key_data <- select(key_data(template), key_vars)
  # if (vec_size(key_data) == 1) {
  #   template <- remove_key(template, setdiff(key_vars(template), key_vars))
  # }
  
  model_vars <- intersect(mable_vars(template), data_cols)
  # Variables to keep
  mbl_vars <- setdiff(key_vars(template), data_cols)
  res <- bind_cols(template[mbl_vars], data)
  
  build_mable(res, key = !!key_vars(template), model = model_vars,
              template = template)
}

#' @export
gather.mbl_df <- function(data, key = "key", value = "value", ..., na.rm = FALSE,
                          convert = FALSE, factor_key = FALSE){
  value <- enexpr(value)
  tbl <- as_tibble(data)
  cols <- if(...length() > 0) names(tidyselect::eval_select(expr(c(...)), tbl)) else names(tbl)
  tbl <- unpack_mdl_df_cols(tbl, cols)
  tbl <- gather(tbl, key = !!key, value = !!value, all_of(tbl %@% "unpacked"),
                na.rm = na.rm, convert = convert, factor_key = factor_key)
  mdls <- names(which(map_lgl(tbl, inherits, c("mdl_lst", "mdl_df"))))
  kv <- c(key_vars(data), key)
  build_mable(tbl, key = !!kv, model = mdls, template = data)
}

# Adapted from tsibble:::pivot_longer.tbl_ts
#' @importFrom tidyr pivot_longer
#' @export
pivot_longer.mbl_df <- function (data, cols, ..., names_to = "name") {
  if (!has_length(names_to)) {
    abort("`pivot_longer(<mable>)` can't accept zero-length `names_to`.")
  }
  if (".value" %in% names_to) {
    abort("`pivot_longer(<mable>)` can't accept the special \".value\" in `names_to`.")
  }
  new_key <- c(key_vars(data), names_to)
  tbl <- as_tibble(data)
  tbl <- unpack_mdl_df_cols(tbl, names(tidyselect::eval_select(enquo(cols), tbl)))
  tbl <- tidyr::pivot_longer(tbl, all_of(tbl %@% "unpacked"), ..., names_to = names_to)
  build_mable(tbl, key = !!new_key,
              model = which(vapply(tbl, inherits, logical(1L), c("mdl_lst", "mdl_df"))),
              template = data)
}

# Replace the model data frames among `cols` with their model columns, named
# `<name>$<model>`. The resulting names of `cols` are kept as "unpacked".
unpack_mdl_df_cols <- function(x, cols, call = caller_env()){
  unpacked <- map(set_names(names(x)), function(nm) {
    col <- x[[nm]]
    if (nm %in% cols && is_mdl_df(col) && !is_composite(col)) unpack_model_results(list2(!!nm := col)) else list2(!!nm := col)
  })
  out <- unlist(unname(unpacked), recursive = FALSE)
  check_model_labels(names(out), names(x), call = call)
  out <- tibble::new_tibble(out, nrow = NROW(x))
  structure(out, unpacked = unlist(map(unpacked[cols], names), use.names = FALSE))
}

#' @export
select.mbl_df <- function (.data, ...){
  res <- NextMethod()
  
  loc <- tidyselect::eval_select(expr(c(...)), .data)
  
  kv <- key_vars(.data)
  rm_kv <- intersect(kv, names(.data)[-loc])
  key_data <- vec_unique(select(key_data(.data), all_of(rm_kv)))
  
  # Drop/keep redundant/necessary key variables
  if(vec_size(key_data) == 1) {
    .data%@%"key" <- key_data(.data)[c(setdiff(kv, rm_kv), ".rows")]
  } else {
    res <- bind_cols(.data[rm_kv], res)
  }
  names(.data)[loc] <- names(loc)
  
  restore_mable(res, .data)
}
#' @export
transmute.mbl_df <- function (.data, ...){
  nm <- names(enquos(..., .named = TRUE))
  res <- mutate(.data, ...)
  select(res, all_of(nm))
}

# Rebuild a mable after column assignment, registering any model columns
restore_mable_assign <- function(tbl, x) {
  mdls <- names(which(map_lgl(tbl, inherits, c("lst_mdl", "mdl_lst", "mdl_df"))))
  build_mable(tbl, key = !!key_vars(x), model = mdls, template = x)
}

#' @export
`$<-.mbl_df` <- function (x, name, value) {
  restore_mable_assign(NextMethod(), x)
}

#' @export
`[[<-.mbl_df` <- function (x, i, j, ..., value) {
  restore_mable_assign(NextMethod(), x)
}

#' @export
`[<-.mbl_df` <- function (x, i, j, ..., value) {
  restore_mable_assign(NextMethod(), x)
}

#' @export
`names<-.mbl_df` <- function(x, value) {
  if(anyDuplicated(value)) {
    abort("The column names of a mable must be unique.")
  }
  nm <- colnames(x)
  key_pos <- match(key_vars(x), nm)
  kd <- key_data(x)
  colnames(kd) <- c(value[key_pos], ".rows")
  mdl_pos <- match(mable_vars(x), nm)
  res <- NextMethod()
  build_mable_meta(res, key_data = kd, model = value[mdl_pos], 
                   response = response_vars(x), ptype = x%@%"ptype")
}

#' @export
`[.mbl_df` <- function (x, i, j, drop = FALSE){
  out <- as_tibble(NextMethod())
  cn <- names(out)
  new_kv <- intersect(old_kv <- key_vars(x), cn)
  mv <- intersect(mable_vars(x), cn)
  
  # If keys have changed, return a tibble
  if(!identical(old_kv, new_kv)){
    return(out)
  }
  
  # If all models are removed, return a tibble
  if(length(mv) == 0)
    return(out)
  
  build_mable(out, key = !!old_kv, model = mv, template = x)
}

#' @export
group_data.mbl_df <- function(.data){
  .data <- as_tibble(.data)
  NextMethod()
}

#' @export
key_data.mbl_df <- function(.data){
  .data%@%"key"
}

#' @export
key_vars.mbl_df <- function(x){
  keys <- key_data(x)
  names(keys)[-NCOL(keys)]
}

#' @export
key.mbl_df <- function(x){
  syms(key_vars(x))
}
