# The size of one interval step, measured in units of `as.double()` of the
# time index `x`.
index_time_units <- function(x, interval) {
  granules <- interval_granules(interval)
  if (inherits(x, "mixtime::mixtime") && !is.null(granules)) {
    # Count chronons (the units of `as.double()`) per interval step, since the
    # interval's time unit can differ from the index's chronon.
    chronon <- mixtime::chronon_glb(x)
    n <- tryCatch(
      sum(map_dbl(granules, function(g) mixtime::chronon_cardinality(chronon, g))),
      error = function(e) NULL
    )
    if (length(n) == 1 && is.finite(n)) return(n)
  }
  default_time_units(interval)
}

# Times (such as trend() knots and origin) as numbers on the same scale as
# `x_num`, the `as.double()` of the time index `x`, after checking they are
# compatible with the index.
index_time_as_double <- function(x, x_num, time, arg) {
  if (inherits(x, "mixtime::mixtime")) {
    # mixtime values of the same class can have a different chronon (e.g. a
    # date and a year-month), and casting can silently round to the index's
    # chronon, so check the chronon of the time as it was given
    value <- if (inherits(time, "mixtime::mixtime")) time else vctrs::vec_cast(time, vctrs::vec_ptype(x), x_arg = arg)
    idx_chronon <- mixtime::chronon_glb(x)
    time_chronon <- if (length(value) > 0) mixtime::chronon_glb(value) else idx_chronon
    if (!identical(class(time_chronon), class(idx_chronon)) ||
        time_chronon@n != idx_chronon@n) {
      abort(sprintf(
        "`%s` must have the same time resolution as the index (%s), not %s.",
        arg, format_granule(idx_chronon), format_granule(time_chronon)
      ))
    }
  } else if (identical(class(time), class(x))) {
    value <- time
  } else {
    ptype <- vctrs::vec_ptype(x)
    # Allow fractional times (e.g. knots between years) for integer indices
    if (is.integer(ptype) && !is.object(ptype)) ptype <- double()
    value <- vctrs::vec_cast(time, ptype, x_arg = arg)
  }
  # Times found in the index reuse its numbers, as as.double() can be slow
  pos <- if (identical(class(value), class(x))) match(vctrs::vec_data(value), vctrs::vec_data(x))
  if (length(pos) == length(value) && !anyNA(pos)) x_num[pos] else as.double(value)
}

format_granule <- function(x) {
  paste(x@n, sub("^mixtime::(tu_)?", "", class(x)[1]))
}

# The interval of a tsibble, or the interval itself
data_interval <- function(data) {
  if (is_tsibble(data)) tsibble::interval(data) else data
}

# Linear trend regressors of a time index `x`, counting interval steps from
# `origin`, with a piecewise linear trend through `knots`.
time_trend <- function(x, knots = NULL, origin = NULL, interval = tsibble::interval_pull(x)) {
  x_num <- as.double(x)
  units <- index_time_units(x, interval)
  if (!isTRUE(units > 0)) {
    # Without a known interval (e.g. irregular data), the trend is
    # proportional to elapsed time in the units of the index
    units <- 1
  }
  trend <- x_num / units
  knots_num <- if (!is.null(knots)) index_time_as_double(x, x_num, knots, "knots") / units
  if (!is.null(origin)) {
    # trend should count from 1
    origin <- index_time_as_double(x, x_num, origin, "origin") / units - 1
    trend <- trend - origin
    knots_num <- knots_num - origin
  }
  out <- matrix(c(trend, vapply(knots_num, function(k) pmax(0, trend - k), numeric(length(trend)))), nrow = length(trend))
  colnames(out) <- c("trend", if (length(knots_num)) paste0("trend_", format(knots_num)))
  out
}

# Seasonal dummy variables of a time index `x`, for each of its seasonal periods
time_season <- function(x, period = NULL, interval = tsibble::interval_pull(x)) {
  pos <- as.double(x) / index_time_units(x, interval)
  period <- get_frequencies(period, interval, .auto = "smallest")
  if (any(period < 2)) {
    abort(sprintf("Seasonal dummies need a period of at least 2 observations, not %s.", format(min(period))))
  }
  nm <- names(period) %||% paste0("season_", period)
  out <- lapply(seq_along(period), function(i) {
    season <- floor(pos %% period[[i]]) + 1
    levels <- seq_len(period[[i]])[-1]
    dummies <- outer(season, levels, "==") * 1
    # Seasons beyond the last whole period are unknown, as for a factor
    dummies[season > length(levels) + 1, ] <- NA
    colnames(dummies) <- paste0(nm[[i]], levels)
    dummies
  })
  do.call(cbind, out)
}

# Fourier terms of a time index `x` up to order `K` for each seasonal period
time_fourier <- function(x, period = NULL, K, interval = tsibble::interval_pull(x)) {
  pos <- as.double(x) / index_time_units(x, interval)
  period <- get_frequencies(period, interval, .auto = "smallest")
  
  if (length(period) != length(K)) {
    abort("Number of periods does not match number of orders")
  }
  if (any(2 * K > period)) {
    abort("K must be not be greater than period/2")
  }
  
  freq <- unlist(map2(as.numeric(period), K, function(period, K) {
    set_names(seq_len(K) / period, paste0(seq_len(K), "_", round(period)))
  }))
  freq <- freq[!duplicated(freq)]
  out <- lapply(seq_along(freq), function(i) {
    p <- freq[[i]]
    terms <- cbind(cospi(2 * p * pos))
    colnames(terms) <- paste0("C", names(freq)[[i]])
    if (abs(2 * p - round(2 * p)) > .Machine$double.eps) {
      terms <- cbind(terms, sinpi(2 * p * pos))
      colnames(terms)[2] <- paste0("S", names(freq)[[i]])
    }
    terms
  })
  do.call(cbind, out)
}

#' Common exogenous regressors
#'
#' These special functions provide interfaces to more complicated functions within
#' the model formulae interface.
#'
#' @aliases trend season fourier
#' 
#' @section Specials:
#'
#' \subsection{trend}{
#' The `trend` special includes common linear trend regressors in the model. It also supports piecewise linear trend via the `knots` argument. For irregular time series, the trend is proportional to elapsed time, measured in the units of the time index (e.g. days for `Date`, seconds for `POSIXct`).
#' \preformatted{
#' trend(knots = NULL, origin = NULL)
#' }
#'
#' \tabular{ll}{
#'   `knots`    \tab A vector of times (same class as the data's time index) identifying the position of knots for a piecewise linear trend.\cr
#'   `origin`   \tab An optional time value (same class as the data's time index) to act as the starting time for the trend.
#' }
#' }
#'
#' \subsection{season}{
#' The `season` special includes seasonal dummy variables in the model.
#' \preformatted{
#' season(period = NULL)
#' }
#'
#' \tabular{ll}{
#'   `period`   \tab The periodic nature of the seasonality. This can be either a number indicating the number of observations in each seasonal period, or text to indicate the duration of the seasonal window (for example, annual seasonality would be "1 year").
#' }
#' }
#'
#' \subsection{fourier}{
#' The `fourier` special includes seasonal fourier terms in the model. The maximum order of the fourier terms must be specified using `K`.
#' \preformatted{
#' fourier(period = NULL, K, origin = NULL)
#' }
#'
#' \tabular{ll}{
#'   `period`   \tab The periodic nature of the seasonality. This can be either a number indicating the number of observations in each seasonal period, or text to indicate the duration of the seasonal window (for example, annual seasonality would be "1 year"). \cr
#'   `K`        \tab The maximum order of the fourier terms.\cr
#'   `origin`   \tab `r lifecycle::badge("deprecated")` This argument had no effect and is ignored. Fourier terms are anchored to the time index's epoch.
#' }
#' }
#'
#' @format NULL
#' 
#' @export
common_xregs <- list(
  trend = function(knots = NULL, origin = NULL) {
    idx <- self$data[[index_var(self$data)]]
    if (is.null(origin)) {
      if (is.null(self$origin)) {
        self$origin <- idx[1]
      }
      origin <- self$origin
    }
    fabletools:::time_trend(idx, knots, origin, tsibble::interval(self$data))
  },
  season = function(period = NULL) {
    fabletools:::time_season(self$data[[index_var(self$data)]], period, tsibble::interval(self$data))
  },
  fourier = function(period = NULL, K, origin = NULL) {
    if (!is.null(origin)) {
      lifecycle::deprecate_warn(
        "1.0.0", "fourier(origin)",
        details = "The `origin` argument had no effect and is ignored."
      )
    }
    fabletools:::time_fourier(self$data[[index_var(self$data)]], period, K, tsibble::interval(self$data))
  }
)
