#' Check the suitability of data for a model
#'
#' These checks are suitable for the `check` function of a model class (see
#' [new_model_class()]), and abort with an informative error if the data:
#'
#' * `check_gaps()`: contains implicit gaps in time (see [tsibble::has_gaps()]).
#' * `check_regular()`: is irregular (see [tsibble::is_regular()]).
#' * `check_ordered()`: is not ordered in time (see [tsibble::is_ordered()]).
#'
#' When models are estimated with [model()], the gaps of every series are found
#' together, which is much faster than finding them for each series.
#'
#' @param x A tsibble.
#'
#' @rdname checks
#' @export
check_gaps <- function(x) {
  gaps <- attr(x, "gaps") %||% any(tsibble::has_gaps(x)[[".gaps"]])
  if (gaps) {
    cli::cli_abort(sprintf("%s contains implicit gaps in time. You should check your data and convert implicit gaps into explicit missing values using `tsibble::fill_gaps()` if required.", deparse(substitute(x))))
  }
}

#' @rdname checks
#' @export
check_regular <- function(x) {
  if (!is_regular(x)) {
    cli::cli_abort(sprintf("%s is an irregular time series, which this model does not support. You should consider if your data can be made regular, and use `tsibble::update_tsibble(%s, regular = TRUE)` if appropriate.", deparse(substitute(x)), deparse(substitute(x))))
  }
}

#' @rdname checks
#' @export
check_ordered <- function(x) {
  if (!is_ordered(x)) {
    cli::cli_abort(sprintf(
      "%s is an unordered time series. To use this model, you first must sort the data in time order using `dplyr::arrange(%s, %s)`",
      deparse(substitute(x)), paste(c(deparse(substitute(x)), key_vars(x)), collapse = ", "), index_var(x)
    ))
  }
}
