#' Forecast reconciliation
#'
#' `r lifecycle::badge('deprecated')`
#'
#' `reconcile()` is deprecated in favour of [`dplyr::mutate()`] with the
#' `reconcile_*()` functions ([`reconcile_bu()`], [`reconcile_td()`],
#' [`reconcile_mo()`] and [`reconcile_mint()`]).
#'
#' @param .data A mable.
#' @param ... Reconciliation methods applied to model columns within `.data`.
#'
#' @seealso
#' [`aggregate_key()`]
#'
#' [*Forecasting: Principles and Practice* - Forecasting hierarchical and grouped time series](https://otexts.com/fpp3/hierarchical-forecasting.html)
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' lung_deaths_agg <- as_tsibble(cbind(mdeaths, fdeaths)) %>%
#'   aggregate_key(key, value = sum(value))
#' 
#' lung_deaths_agg %>%
#'   model(lm = TSLM(value ~ trend() + season())) %>%
#'   dplyr::mutate(lm = reconcile_mint(lm)) %>% 
#'   forecast()
#' 
#' @export
reconcile <- function(.data, ...){
  UseMethod("reconcile")
}

#' @rdname reconcile
#' @export
reconcile.mbl_df <- function(.data, ...){
  lifecycle::deprecate_soft(
    "1.0.0", "reconcile()",
    details = "Please use `mutate()` with the `reconcile_*()` functions instead."
  )
  mutate(.data, ...)
}

# Reconciliation applies to a column of models across the series of a hierarchy
reconcile_hint <- "Reconciliation applies to the models of a column across the series of a hierarchy (see `aggregate_key()`)."

# Reconciling a column that is already reconciled can't apply both
check_not_reconciled <- function(model, fn, call = caller_env()) {
  if(inherits(model, c("mdl_lst_reconcile", "mdl_spec_reconcile"))) {
    abort(c(
      sprintf("`%s()` can't be applied to models that are already reconciled.", fn),
      "i" = "Models can only be reconciled by one method."
    ), call = call)
  }
}

# Reconciling a model specification reconciles the models it estimates for
# each series, which model() does after all the series are estimated.
wrap_reconcile_spec <- function(model, variant, fn, ..., call = caller_env(2)) {
  check_not_reconciled(model, paste0("reconcile_", variant), call = call)
  args <- list(...)
  mdl_wrap(
    model, c(paste0("mdl_spec_reconcile_", variant), "mdl_spec_reconcile"),
    mdl_lst_modifier = function(x) inject(fn(x, !!!args))
  )
}

#' Minimum trace forecast reconciliation
#'
#' Reconciles a hierarchy using the minimum trace combination method. The
#' response variable of the hierarchy must be aggregated using sums. The
#' forecasted time points must match for all series in the hierarchy (caution:
#' this is not yet tested for beyond the series length).
#'
#' The `"wls_var"`, `"mint_cov"` and `"mint_shrink"` methods require a positive
#' definite covariance matrix, which is not the case if two series in the
#' hierarchy are identical (e.g. an aggregate with only one child). Use
#' `"wls_struct"` or `"ols"` in these situations.
#'
#' @param model A column of models in a mable (e.g. `mutate(ets = reconcile_mint(ets))`),
#' a model data frame, or a model specification (e.g. `model(ets = reconcile_mint(ETS(y)))`).
#' @param models Used instead of `model` by the superseded names.
#' @param method The reconciliation method to use, which determines how the
#' base forecast error covariance matrix is estimated.
#' @param sparse If TRUE, the reconciliation will be computed using sparse
#' matrix algebra? By default, sparse matrices will be used if the Matrix
#' package is installed.
#'
#' @seealso
#' [`reconcile_bu()`], [`reconcile_td()`], [`reconcile_mo()`], [`aggregate_key()`]
#'
#' [*Forecasting: Principles and Practice* - Forecast reconciliation](https://otexts.com/fpp3/hierarchical-forecasting.html#sec-reconciliation)
#'
#' @references 
#' Wickramasuriya, S. L., Athanasopoulos, G., & Hyndman, R. J. (2019). Optimal forecast reconciliation for hierarchical and grouped time series through trace minimization. Journal of the American Statistical Association, 1-45. https://doi.org/10.1080/01621459.2018.1448825 
#' 
#' @section Superseded names:
#' `r lifecycle::badge('superseded')`
#'
#' `min_trace()` is the original name of `reconcile_mint()`, and is kept for existing code.
#' New code should use `reconcile_mint()`, consistent with the other `reconcile_*()`
#' functions.
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' lung_deaths_agg <- as_tsibble(cbind(mdeaths, fdeaths)) %>%
#'   aggregate_key(key, value = sum(value))
#' 
#' lung_deaths_agg %>%
#'   model(lm = TSLM(value ~ trend() + season())) %>%
#'   dplyr::mutate(lm = reconcile_mint(lm, method = "mint_shrink")) %>%
#'   forecast()
#'
#' @export
reconcile_mint <- function(model, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                           sparse = NULL){
  match.arg(method)
  UseMethod("reconcile_mint")
}

#' @export
reconcile_mint.default <- function(model, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                                   sparse = NULL){
  abort_invalid_modifier(model, "reconcile_mint", hint = reconcile_hint)
}

#' @export
reconcile_mint.mdl_ts <- reconcile_mint.default

#' @export
reconcile_mint.mdl_lst <- function(model, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                                   sparse = NULL){
  check_not_reconciled(model, "reconcile_mint")
  if(is.null(sparse)){
    sparse <- requireNamespace("Matrix", quietly = TRUE)
  }
  mdl_wrap_col(model, c("mdl_lst_reconcile_mint", "mdl_lst_reconcile"),
               method = match.arg(method), sparse = sparse)
}

#' @export
reconcile_mint.mdl_df <- function(model, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                                  sparse = NULL){
  modify_mdl_df(model, reconcile_mint, method = match.arg(method), sparse = sparse)
}

#' @export
reconcile_mint.mdl_spec <- function(model, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                                    sparse = NULL){
  wrap_reconcile_spec(model, "mint", reconcile_mint, method = match.arg(method), sparse = sparse)
}

#' @rdname reconcile_mint
#' @export
min_trace <- function(models, method = c("wls_var", "ols", "wls_struct", "mint_cov", "mint_shrink"),
                 sparse = NULL){
  reconcile_mint(models, method = match.arg(method), sparse = sparse)
}

#' @export
forecast.mdl_lst_reconcile_mint <- function(object, key_data, 
                                  new_data = NULL, h = NULL, ...){
  method <- object%@%"method"
  sparse <- object%@%"sparse"
  if(sparse){
    check_installed("Matrix")
    as.matrix <- Matrix::as.matrix
    t <- Matrix::t
    diag <- function(x) if(is.vector(x)) Matrix::Diagonal(x = x) else Matrix::diag(x)
    solve <- Matrix::solve
    cov2cor <- Matrix::cov2cor
  } else {
    cov2cor <- stats::cov2cor
  }
  
  check_reconcile_interval(object, new_data)
  # Get forecasts
  fc <- NextMethod()
  
  # Compute weights (sample covariance)
  res <- map(object, function(x, ...) residuals(x, ...), type = "response")
  if(length(unique(map_dbl(res, nrow))) > 1){
    # Join residuals by index #199
    res <- unname(as.matrix(reduce(res, full_join, by = index_var(res[[1]]))[,-1]))
  } else {
    res <- matrix(invoke(c, map(res, `[[`, 2)), ncol = length(object))
  }
  
  # Construct S matrix - ??GA: have moved this here as I need it for Structural scaling
  agg_data <- build_key_data_smat(key_data)
  
  n <- nrow(res)
  covm <- crossprod(stats::na.omit(res)) / n
  if(method == "ols"){
    # OLS
    W <- diag(rep(1L, nrow(covm)))
  } else if(method == "wls_var"){
    # WLS variance scaling
    W <- diag(diag(covm))
  } else if (method == "wls_struct"){
    # WLS structural scaling
    W <- diag(vapply(agg_data$agg,length,integer(1L)))
  } else if (method == "mint_cov"){
    # min_trace covariance
    W <- covm
  } else if (method == "mint_shrink"){
    # min_trace shrink
    tar <- diag(apply(res, 2, compose(crossprod, stats::na.omit))/n)
    corm <- cov2cor(covm)
    xs <- scale(res, center = FALSE, scale = sqrt(diag(covm)))
    xs <- xs[stats::complete.cases(xs),]
    v <- (1/(n * (n - 1))) * (crossprod(xs^2) - 1/n * (crossprod(xs))^2)
    diag(v) <- 0
    corapn <- cov2cor(tar)
    d <- (corm - corapn)^2
    lambda <- sum(v)/sum(d)
    lambda <- max(min(lambda, 1), 0)
    W <- lambda * tar + (1 - lambda) * covm
  } else {
    abort("Unknown reconciliation method")
  }
  
  # The weights must be symmetric positive definite: diagonal weights must be
  # positive, and full matrices are checked on the correlation scale so the
  # check doesn't depend on the scale of each series (#358).
  w_diag <- diag(W)
  is_pd <- all(is.finite(w_diag) & w_diag > 0)
  if (is_pd && method %in% c("mint_cov", "mint_shrink")) {
    eigenvalues <- eigen(stats::cov2cor(as.matrix(W)), symmetric = TRUE, only.values = TRUE)[["values"]]
    is_pd <- min(eigenvalues) > length(eigenvalues) * .Machine$double.eps * max(eigenvalues)
  }
  if (!is_pd) {
    abort(c(
      sprintf("`reconcile_mint(method = \"%s\")` requires a positive definite covariance matrix, but the estimated matrix is (near) singular.", method),
      i = "This commonly occurs when two series in the hierarchy are identical, such as an aggregate with a single child series (e.g. a state containing only one region).",
      i = "It can also occur when some series have constant or all-zero residuals.",
      i = "Consider removing redundant series from the hierarchy, or use a method that does not estimate the covariance matrix, such as `method = \"wls_struct\"` or `method = \"ols\"`."
    ), call = NULL)
  }
  
  # Reconciliation matrices
  if(sparse){ 
    row_btm <- agg_data$leaf
    row_agg <- seq_len(nrow(key_data))[-row_btm]
    S <- Matrix::sparseMatrix(
      i = rep(seq_along(agg_data$agg), lengths(agg_data$agg)),
      j = vec_c(!!!agg_data$agg),
      x = rep(1, sum(lengths(agg_data$agg))))
    J <- Matrix::sparseMatrix(i = S[row_btm,,drop = FALSE]@i+1, j = row_btm, x = 1L, 
                              dims = rev(dim(S)))
    if (length(row_agg) == 0) {
      # Simple case of no constraints, to avoid unnecessary matrix algebra
      P <- J
    } else {
      U <- cbind(
        Matrix::Diagonal(diff(dim(J))),
        -S[row_agg,,drop = FALSE]
      )
      U <- U[, order(c(row_agg, row_btm)), drop = FALSE]
      Ut <- t(U)
      WUt <- W %*% Ut
      P <- J - J %*% WUt %*% solve(U %*% WUt, U)
      # P <- J - J%*%W%*%t(U)%*%solve(U%*%W%*%t(U))%*%U
    }
  }
  else {
    S <- matrix(0L, nrow = length(agg_data$agg), ncol = max(vec_c(!!!agg_data$agg)))
    S[length(agg_data$agg)*(vec_c(!!!agg_data$agg)-1) + rep(seq_along(agg_data$agg), lengths(agg_data$agg))] <- 1L
    R <- t(S)%*%solve(W)
    P <- solve(R%*%S)%*%R
  }
  
  reconcile_fc_list(fc, S, P, W)
}

#' Bottom up forecast reconciliation
#' 
#' Reconciles a hierarchy using the bottom up reconciliation method. The
#' response variable of the hierarchy must be aggregated using sums. The
#' forecasted time points must match for all series in the hierarchy.
#'
#' @param model A column of models in a mable (e.g. `mutate(ets = reconcile_mint(ets))`),
#' a model data frame, or a model specification (e.g. `model(ets = reconcile_mint(ETS(y)))`).
#' @param models Used instead of `model` by the superseded names.
#'
#' @seealso
#' [`reconcile_td()`], [`reconcile_mo()`], [`reconcile_mint()`], [`aggregate_key()`]
#'
#' [*Forecasting: Principles and Practice* - Bottom-up approach](https://otexts.com/fpp3/hierarchical-forecasting.html#sec-single-level)
#'
#' @section Superseded names:
#' `r lifecycle::badge('superseded')`
#'
#' `bottom_up()` is the original name of `reconcile_bu()`, and is kept for existing code.
#' New code should use `reconcile_bu()`, consistent with the other `reconcile_*()`
#' functions.
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' lung_deaths_agg <- as_tsibble(cbind(mdeaths, fdeaths)) %>%
#'   aggregate_key(key, value = sum(value))
#' 
#' lung_deaths_agg %>%
#'   model(ets = ETS(value)) %>%
#'   dplyr::mutate(ets = reconcile_bu(ets)) %>%
#'   forecast()
#'
#' @export
reconcile_bu <- function(model){
  UseMethod("reconcile_bu")
}

#' @export
reconcile_bu.default <- function(model){
  abort_invalid_modifier(model, "reconcile_bu", hint = reconcile_hint)
}

#' @export
reconcile_bu.mdl_ts <- reconcile_bu.default

#' @export
reconcile_bu.mdl_lst <- function(model){
  check_not_reconciled(model, "reconcile_bu")
  mdl_wrap_col(model, c("mdl_lst_reconcile_bu", "mdl_lst_reconcile"))
}

#' @export
reconcile_bu.mdl_df <- function(model){
  modify_mdl_df(model, reconcile_bu)
}

#' @export
reconcile_bu.mdl_spec <- function(model){
  wrap_reconcile_spec(model, "bu", reconcile_bu)
}

#' @rdname reconcile_bu
#' @export
bottom_up <- function(models){
  reconcile_bu(models)
}

#' @export
forecast.mdl_lst_reconcile_bu <- function(object, key_data, new_data = NULL, ...){
  check_reconcile_interval(object, new_data)
  # Keep only bottom layer
  agg_data <- build_key_data_smat(key_data)
  
  S <- matrix(0L, nrow = length(agg_data$agg), ncol = max(vec_c(!!!agg_data$agg)))
  S[length(agg_data$agg)*(vec_c(!!!agg_data$agg)-1) + rep(seq_along(agg_data$agg), lengths(agg_data$agg))] <- 1L
  
  btm <- agg_data$leaf
  # object <- object[btm]
  # if(!is.null(new_data)){
  #   new_data <- new_data[btm]
  # }
  
  # Get base forecasts
  # fc <- vector("list", nrow(S))
  # fc[btm] <- NextMethod()
  fc <- NextMethod()
  
  # Add dummy forecasts to unused levels
  # fc[seq_along(fc)[-btm]] <- fc[btm[1]]
  
  P <- matrix(0L, nrow = ncol(S), ncol = nrow(S))
  P[(btm-1L)*nrow(P) + seq_len(nrow(P))] <- 1L
  
  reconcile_fc_list(fc, S, P, W = diag(nrow(S)))
}


#' Top down forecast reconciliation
#' 
#' Reconciles a hierarchy using the top down reconciliation method. The
#' response variable of the hierarchy must be aggregated using sums. The
#' forecasted time points must match for all series in the hierarchy, which
#' must be strictly hierarchical.
#'
#' The forecasts of the top level are disaggregated by proportions, so only
#' its forecast distribution is used. Normal distributions and sample paths
#' are disaggregated as such, while other distributions give degenerate
#' (point) forecasts.
#'
#' @param model A column of models in a mable (e.g. `mutate(ets = reconcile_mint(ets))`),
#' a model data frame, or a model specification (e.g. `model(ets = reconcile_mint(ETS(y)))`).
#' @param models Used instead of `model` by the superseded names.
#' @param method The method used to compute the disaggregation proportions:
#' the proportions of the forecasts (`"forecast_proportions"`), the average of
#' the historical proportions (`"average_proportions"`), or the proportions of
#' the historical averages (`"proportion_averages"`).
#'
#' @seealso
#' [`reconcile_bu()`], [`reconcile_mo()`], [`reconcile_mint()`], [`aggregate_key()`]
#'
#' [*Forecasting: Principles and Practice* - Top-down approaches](https://otexts.com/fpp3/hierarchical-forecasting.html#sec-single-level)
#'
#' @section Superseded names:
#' `r lifecycle::badge('superseded')`
#'
#' `top_down()` is the original name of `reconcile_td()`, and is kept for existing code.
#' New code should use `reconcile_td()`, consistent with the other `reconcile_*()`
#' functions.
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' lung_deaths_agg <- as_tsibble(cbind(mdeaths, fdeaths)) %>%
#'   aggregate_key(key, value = sum(value))
#' 
#' lung_deaths_agg %>%
#'   model(ets = ETS(value)) %>%
#'   dplyr::mutate(ets = reconcile_td(ets, method = "average_proportions")) %>%
#'   forecast()
#'
#' @export
reconcile_td <- function(model, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  match.arg(method)
  UseMethod("reconcile_td")
}

#' @export
reconcile_td.default <- function(model, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  abort_invalid_modifier(model, "reconcile_td", hint = reconcile_hint)
}

#' @export
reconcile_td.mdl_ts <- reconcile_td.default

#' @export
reconcile_td.mdl_lst <- function(model, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  check_not_reconciled(model, "reconcile_td")
  mdl_wrap_col(model, c("mdl_lst_reconcile_td", "mdl_lst_reconcile"), method = match.arg(method))
}

#' @export
reconcile_td.mdl_df <- function(model, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  modify_mdl_df(model, reconcile_td, method = match.arg(method))
}

#' @export
reconcile_td.mdl_spec <- function(model, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  wrap_reconcile_spec(model, "td", reconcile_td, method = match.arg(method))
}

#' @rdname reconcile_td
#' @export
top_down <- function(models, method = c("forecast_proportions", "average_proportions", "proportion_averages")){
  reconcile_td(models, method = match.arg(method))
}

#' @export
forecast.mdl_lst_reconcile_td <- function(object, key_data, new_data = NULL, ...){
  check_reconcile_interval(object, new_data)
  method <- object%@%"method"
  
  agg_data <- build_key_data_smat(key_data)
  S <- matrix(0L, nrow = length(agg_data$agg), ncol = max(vec_c(!!!agg_data$agg)))
  S[length(agg_data$agg)*(vec_c(!!!agg_data$agg)-1) + rep(seq_along(agg_data$agg), lengths(agg_data$agg))] <- 1L
  # Identify top and bottom level
  top <- which.max(rowSums(S))
  btm <- agg_data$leaf
  
  kv <- names(key_data)[-ncol(key_data)]
  agg_shadow <- as_tibble(map(key_data[kv], is_aggregated))
  agg_struct <- vctrs::vec_unique(agg_shadow)
  agg_depth <- nrow(agg_struct)
  if(length(kv) != (agg_depth - 1)) {
    abort("Top down reconciliation requires strictly hierarchical structures.")
  }
  agg_order <- kv[order(vapply(agg_struct, sum, integer(1L)))]
  
  if(method == "forecast_proportions") {
    fc <- NextMethod()
    fc_dist <- fc
    fc_mean <- lapply(fc_dist, mean)
    fc_mean <- do.call(cbind, fc_mean)
    # Ensure key structure matches order of fc object
    key_data <- key_data[order(vec_c(!!!key_data$.rows)),]
    level_id <- rowSums(agg_shadow)
    td <- propagate_forecast_proportions(
      fc_mean, key_data, agg_order, level_id,
      start_nodes = which(level_id == length(kv))
    )
    fc_prop <- td$fc_prop
    # Code adapted from reconcile_fc_list to handle changing weights over horizon
    # This will need to be refactored later so that reconcile_fc_list is broken up into more sub-problems
    # As the weight matrix is an identity, this code and computation is much simpler.
    # Only the top level distribution is disaggregated
    is_normal <- !anyNA(fc_dist[[top]]) && all(stats::family(fc_dist[[top]]) == "normal")
    # Point forecast means can be computed in one step
    fc_mean <- split(fc_mean[,top]*fc_prop,col(fc_prop))
    if(is_normal) {
      fc_var <- map(fc_dist, distributional::variance)
      fc_var <- fc_prop * fc_var[[top]] * fc_prop
      fc_var <- split(fc_var, col(fc_var))
      fc_dist <- map2(fc_mean, map(fc_var, sqrt), distributional::dist_normal)
    } else if (!anyNA(fc_dist[[top]]) && all(stats::family(fc_dist[[top]]) == "sample")) {
      # Disaggregate each sample path of the top level forecasts
      top_x <- distributional::parameters(fc_dist[[top]])$x
      fc_dist <- lapply(seq_len(ncol(fc_prop)), function(j) {
        unname(distributional::dist_sample(map2(top_x, fc_prop[,j], `*`)))
      })
    } else {
      fc_dist <- lapply(fc_mean, distributional::dist_degenerate)
    }
    # Name the distributions by their response
    return(map2(fc, fc_dist, function(fc, dist){
      variate_names(dist) <- variate_names(fc)
      dist
    }))
    
  } else {
    # Compute dis-aggregation matrix
    history <- lapply(object, function(x) response(x)[[".response"]])
    top_y <- history[[top]]
    btm_y <- history[btm]
    if (method == "average_proportions") { 
      prop <- map_dbl(btm_y, function(y) mean(y/top_y))
    } else if (method == "proportion_averages") {
      prop <- map_dbl(btm_y, mean) / mean(top_y)
    } else {
      abort("Unkown `top_down()` reconciliation `method`.")
    }
    
    # Keep only top layer
    object <- object[top]
    if(!is.null(new_data)){
      new_data <- new_data[top]
    }
    
    # Get base forecasts
    fc <- vector("list", nrow(S))
    fc[top] <- NextMethod()
    
    # Add dummy forecasts to unused levels
    fc[seq_along(fc)[-top]] <- fc[top]
  }
  
  P <- matrix(0L, nrow = ncol(S), ncol = nrow(S))
  P[,top] <- prop
  
  reconcile_fc_list(fc, S, P, W = diag(nrow(S)))
}


# Propagate top-down forecast proportions from a set of start nodes to all
# descendants, one level at a time.
#
# Returns a list with:
#   fc_prop  - (h x n_all) matrix: 1 at start_nodes, P(j | root_j) for
#              descendants, 0 for nodes above the start level
#   root_idx - integer vector (n_all): position within start_nodes for each
#              node's root; 0 for nodes not descended from start_nodes
propagate_forecast_proportions <- function(fc_mean, key_data, agg_order,
                                           level_id, start_nodes) {
  h        <- nrow(fc_mean)
  n_all    <- ncol(fc_mean)
  n_start  <- length(start_nodes)
  start_level <- level_id[[start_nodes[[1L]]]]

  fc_prop <- matrix(0, h, n_all)
  fc_prop[, start_nodes] <- 1
  root_idx <- integer(n_all)
  root_idx[start_nodes] <- seq_len(n_start)

  # Compact (h x current-layer) proportions, replaced at each level
  fc_prop_layer <- matrix(1, h, n_start)
  parent_loc <- start_nodes

  for (i in seq.int(length(agg_order) - start_level + 1L, length(agg_order))) {
    child_loc  <- which(level_id == (length(agg_order) - i))
    agg_parent <- vec_match(
      key_data[child_loc,  agg_order[seq_len(i - 1L)], drop = FALSE],
      key_data[parent_loc, agg_order[seq_len(i - 1L)], drop = FALSE]
    )
    if (anyNA(agg_parent)) {
      abort("An error has occurred when reconciling the hierarchy.\nPlease report this bug here: https://github.com/tidyverts/fabletools/issues")
    }
    fc_prop_layer <- fc_prop_layer[, agg_parent, drop = FALSE] *
      fc_mean[, child_loc, drop = FALSE] /
      t(rowsum(t(fc_mean[, child_loc, drop = FALSE]), agg_parent))[, agg_parent]
    fc_prop[, child_loc] <- fc_prop_layer
    root_idx[child_loc]  <- root_idx[parent_loc][agg_parent]
    parent_loc <- child_loc
  }

  list(fc_prop = fc_prop, root_idx = root_idx)
}

#' Middle out forecast reconciliation
#' 
#' Reconciles a hierarchy using the middle out reconciliation method. The
#' response variable of the hierarchy must be aggregated using sums. The
#' forecasted time points must match for all series in the hierarchy, which
#' must be strictly hierarchical.
#'
#' The forecasts of the split level are aggregated bottom-up for the levels
#' above it, and disaggregated top-down (using the forecast proportions) for
#' the levels below it. Splitting at the bottom level is bottom-up
#' reconciliation.
#'
#' @param model A column of models in a mable (e.g. `mutate(ets = reconcile_mint(ets))`),
#' a model data frame, or a model specification (e.g. `model(ets = reconcile_mint(ETS(y)))`).
#' @param models Used instead of `model` by the superseded names.
#' @param split The middle level of the hierarchy from which the bottom-up and
#' top-down approaches are used above and below respectively. Either the
#' number of levels below the top level (starting from `1` for the level just
#' below the total), or the name of the key variable of that level.
#' 
#' @seealso 
#' [`reconcile_bu()`], [`reconcile_td()`], [`reconcile_mint()`], [`aggregate_key()`]
#'
#' [*Forecasting: Principles and Practice* - Middle-out approach](https://otexts.com/fpp3/hierarchical-forecasting.html#sec-single-level)
#' 
#' @section Superseded names:
#' `r lifecycle::badge('superseded')`
#'
#' `middle_out()` is the original name of `reconcile_mo()`, and is kept for existing code.
#' New code should use `reconcile_mo()`, consistent with the other `reconcile_*()`
#' functions.
#'
#' @examplesIf requireNamespace("fable", quietly = TRUE)
#' library(fable)
#' tourism_agg <- tsibble::tourism %>%
#'   dplyr::filter(State %in% c("Tasmania", "Northern Territory")) %>%
#'   aggregate_key(State / Region, Trips = sum(Trips))
#'
#' tourism_agg %>%
#'   model(snaive = SNAIVE(Trips)) %>%
#'   dplyr::mutate(snaive = reconcile_mo(snaive, split = "State")) %>%
#'   forecast(h = 4)
#'
#' @export
reconcile_mo <- function(model, split = 1){
  UseMethod("reconcile_mo")
}

#' @export
reconcile_mo.default <- function(model, split = 1){
  abort_invalid_modifier(model, "reconcile_mo", hint = reconcile_hint)
}

#' @export
reconcile_mo.mdl_ts <- reconcile_mo.default

#' @export
reconcile_mo.mdl_lst <- function(model, split = 1){
  check_not_reconciled(model, "reconcile_mo")
  mdl_wrap_col(model, c("mdl_lst_reconcile_mo", "mdl_lst_reconcile"), split = split)
}

#' @export
reconcile_mo.mdl_df <- function(model, split = 1){
  modify_mdl_df(model, reconcile_mo, split = split)
}

#' @export
reconcile_mo.mdl_spec <- function(model, split = 1){
  wrap_reconcile_spec(model, "mo", reconcile_mo, split = split)
}

#' @rdname reconcile_mo
#' @export
middle_out <- function(models, split = 1){
  reconcile_mo(models, split = split)
}

#' @export
forecast.mdl_lst_reconcile_mo <- function(object, key_data, new_data = NULL, ...){
  check_reconcile_interval(object, new_data)
  split <- object%@%"split"
  
  agg_data <- build_key_data_smat(key_data)
  S <- matrix(0L, nrow = length(agg_data$agg), ncol = max(vec_c(!!!agg_data$agg)))
  S[length(agg_data$agg)*(vec_c(!!!agg_data$agg)-1) + rep(seq_along(agg_data$agg), lengths(agg_data$agg))] <- 1L
  
  # Identify top and bottom level
  top <- which.max(rowSums(S))
  btm <- agg_data$leaf
  
  key_data <- key_data[order(vec_c(!!!key_data$.rows)),]
  object <- object[order(vec_c(!!!key_data$.rows))]
  if(!is.null(new_data)){
    new_data <- new_data[order(vec_c(!!!key_data$.rows))]
  }
  
  kv <- names(key_data)[-ncol(key_data)]
  agg_shadow <- as_tibble(map(key_data[kv], is_aggregated))
  agg_struct <- vctrs::vec_unique(agg_shadow)
  agg_depth <- nrow(agg_struct)
  if(length(kv) != (agg_depth - 1)) {
    abort("Middle out reconciliation requires strictly hierarchical structures.")
  }
  agg_order <- kv[order(vapply(agg_struct, sum, integer(1L)))]
  if(is.character(split)) {
    split <- match(split, agg_order)
  }
  if(is.na(split) || split < 1L || split > length(agg_order)) {
    abort("`split` must identify one of the hierarchy levels.")
  }
  # Splitting at the bottom level is bottom-up reconciliation
  if(split == length(agg_order)) {
    class(object) <- c("mdl_lst_reconcile_bu", setdiff(class(object), "mdl_lst_reconcile_mo"))
    attr(object, "split") <- NULL
    return(forecast(object, key_data = key_data, new_data = new_data, ...))
  }
  
  level_id <- rowSums(agg_shadow)
  split_level <- length(agg_order) - split
  split_nodes <- which(level_id == split_level)
  nodes_above <- which(level_id > split_level)
  object <- object[-nodes_above]
  if(!is.null(new_data)){
    new_data <- new_data[-nodes_above]
  }
  fc <- NextMethod()
  
  fc_dist <- fc
  h <- vec_size(fc_dist[[1]])
  fc_mean <- matrix(0, h, nrow(key_data))
  fc_mean[,-nodes_above] <- do.call(cbind, lapply(fc_dist, mean))
  
  td <- propagate_forecast_proportions(
    fc_mean, key_data, agg_order, level_id,
    start_nodes = split_nodes
  )
  btm_loc        <- which(level_id == 0L)
  mid_root_nodes <- split_nodes[td$root_idx[btm_loc]]
  fc_prop        <- td$fc_prop[, btm_loc, drop = FALSE]

  fc_mean <- (fc_prop * fc_mean[, mid_root_nodes]) %*% t(S)
  # Code adapted from reconcile_fc_list to handle changing weights over horizon
  # This will need to be refactored later so that reconcile_fc_list is broken up into more sub-problems
  # As the weight matrix is an identity, this code and computation is much simpler.
  # Only the split level distributions are disaggregated
  fc_pos <- seq_len(nrow(key_data))[-nodes_above]
  split_dist <- fc_dist[match(split_nodes, fc_pos)]
  is_normal <- all(map_lgl(split_dist, function(x) !anyNA(x) && all(stats::family(x) == "normal")))
  # Point forecast means can be computed in one step
  fc_mean <- split(fc_mean,col(fc_mean))
  if(is_normal) {
    fc_var <- vector("list", nrow(key_data))
    fc_var[-nodes_above] <- map(fc_dist, distributional::variance)
    fc_var[nodes_above] <- rep_len(list(double(h)), length(nodes_above))
    
    P <- matrix(0L, nrow = ncol(S), ncol = nrow(S))
    
    # (S%*%P)%*%t(fc_mean)
    fc_var <- map(seq_len(h), function(i) {
      # Add top down structure
      P[seq_along(mid_root_nodes) + (mid_root_nodes-1)*nrow(P)] <- fc_prop[i,]
      SP <- S%*%P
      diag(SP%*%diag(map_dbl(fc_var, `[[`, i))%*%t(SP))
    })
    fc_dist <- map2(fc_mean, transpose_dbl(map(fc_var, sqrt)), distributional::dist_normal)

  } else if (all(map_lgl(split_dist, function(x) !anyNA(x) && all(stats::family(x) == "sample")))) {
    # Sample paths of the middle level series for each bottom level series
    mid_x <- lapply(fc_dist[match(mid_root_nodes, fc_pos)],
                    function(x) distributional::parameters(x)$x)
    sample_size <- unique(unlist(lapply(mid_x, lengths)))
    if(length(sample_size) != 1L) abort("Cannot reconcile sample paths with different replication sizes.")
    # Disaggregate to bottom level, then aggregate with S: [samples, nodes] per horizon
    samples <- lapply(seq_len(h), function(i) {
      btm_x <- do.call(cbind, lapply(mid_x, `[[`, i))
      btm_x <- btm_x * rep(fc_prop[i,], each = sample_size)
      btm_x %*% t(S)
    })
    fc_dist <- lapply(seq_len(nrow(S)), function(j) {
      unname(distributional::dist_sample(lapply(samples, function(x) x[,j])))
    })
  } else {
    fc_dist <- lapply(fc_mean, distributional::dist_degenerate)
  }
  
  # Name the distributions by their response
  map(fc_dist, function(dist){
    variate_names(dist) <- variate_names(fc[[1]])
    dist
  })
}

# The forecasts of a hierarchy must be for the same time points
check_reconcile_interval <- function(object, new_data = NULL) {
  intervals <- if (is.null(new_data)) {
    map(object, function(x) interval(x$data))
  } else {
    map(new_data, interval)
  }
  if(length(unique(intervals)) > 1){
    abort("Reconciliation of temporal hierarchies is not yet supported.", call = NULL)
  }
}

reconcile_fc_list <- function(fc, S, P, W, SP = NULL) {
  if(!inherits(S, "matrix")) {
    # Use sparse functions
    check_installed("Matrix")
    as.matrix <- Matrix::as.matrix
    t <- Matrix::t
    diag <- function(x) if(is.vector(x)) Matrix::Diagonal(x = x) else Matrix::diag(x)
    cov2cor <- Matrix::cov2cor
  } else {
    cov2cor <- stats::cov2cor
  }
  if(is.null(SP)) {
    SP <- S%*%P
  }
  
  fc_dist <- fc
  is_normal <- all(map_lgl(fc_dist, function(x) !anyNA(x) && all(stats::family(x) == "normal")))
  is_sample <- all(map_lgl(fc_dist, function(x) !anyNA(x) && all(stats::family(x) == "sample")))
  
  fc_mean <- as.matrix(invoke(cbind, map(fc_dist, mean)))
  fc_var <- transpose_dbl(map(fc_dist, distributional::variance))
  
  # Apply to forecasts
  fc_mean <- as.matrix(SP%*%t(fc_mean))
  fc_mean <- split(fc_mean, row(fc_mean))
  if(is_normal){
    R1 <- cov2cor(W)
    W_h <- map(fc_var, function(var) diag(sqrt(var))%*%R1%*%t(diag(sqrt(var))))
    fc_var <- map(W_h, function(W) diag(SP%*%W%*%t(SP)))
    fc_dist <- map2(fc_mean, transpose_dbl(map(fc_var, sqrt)), distributional::dist_normal)
  } else if (is_sample) {
    sample_size <- unique(unlist(lapply(fc_dist, function(x) unique(lengths(distributional::parameters(x)$x)))))
    if(length(sample_size) != 1L) abort("Cannot reconcile sample paths with different replication sizes.")
    sample_horizon <- unique(lengths(fc_dist))
    if(length(sample_horizon) != 1L) abort("Cannot reconcile sample paths with different forecast horizon lengths.")
    # Extract sample paths
    samples <- lapply(fc_dist, function(x) distributional::parameters(x)$x)
    # Convert to array [samples,horizon,nodes]
    samples <- array(unlist(samples, use.names = FALSE), dim = c(sample_size, sample_horizon, length(fc_dist)))
    # Reconcile
    samples <- apply(samples, 1, function(x) as.matrix(SP%*%t(x)), simplify = FALSE)
    # Convert to array [nodes, horizon, samples]
    samples <- array(unlist(samples), dim = c(length(fc_dist), sample_horizon, sample_size))
    # Convert to distributions
    fc_dist <- apply(
      samples, 1L, simplify = FALSE,
      function(x) distributional::dist_sample(unname(split(x, row(x))))
    )
  } else {
    fc_dist <- map(fc_mean, distributional::dist_degenerate)
  }
  
  # Name the distributions by their response
  map2(fc, fc_dist, function(fc, dist){
    variate_names(dist) <- variate_names(fc)
    dist
  })
}

build_key_data_smat <- function(x){
  if (any(lengths(x[[ncol(x)]]) > 1L)) {
    # Find the order based on the first entry position of each key
    x[[ncol(x)]] <- as.list(rank(vapply(x[[ncol(x)]], min, integer(1L))))
  }

  kv <- names(x)[-ncol(x)]
  agg_shadow <- as_tibble(map(x[kv], is_aggregated))
  grp <- as_tibble(vctrs::vec_group_loc(agg_shadow))
  num_agg <- rowSums(grp$key)
  # Initialise comparison leafs with known/guaranteed leafs
  x_leaf <- x[unlist(grp$loc[which(num_agg == min(num_agg))]),]
  
  # Sort by disaggregation to identify aggregated leafs in order
  grp <- grp[order(num_agg),]
  
  grp$match <- lapply(unname(split(grp, seq_len(nrow(grp)))), function(level){
    disagg_col <- which(!vec_c(!!!level$key))
    agg_idx <- level[["loc"]][[1]]
    pos <- vec_match(x_leaf[disagg_col], x[agg_idx, disagg_col])
    pos <- vec_group_loc(pos)
    pos <- pos[!is.na(pos$key),]
    # Add non-matches as leaf nodes
    agg_leaf <- setdiff(seq_along(agg_idx), pos$key)
    if(!is_empty(agg_leaf)){
      pos <- vec_rbind(
        pos,
        structure(list(key = agg_leaf, loc = as.list(seq_along(agg_leaf) + nrow(x_leaf))), 
                  class = "data.frame", row.names = agg_leaf)
      )
      x_leaf <<- vec_rbind(
        x_leaf, 
        x[agg_idx[agg_leaf],]
      )
    }
    pos$loc[order(pos$key)]
  })
  if(any(lengths(grp$loc) != lengths(grp$match))) {
    abort("An error has occurred when constructing the summation matrix.\nPlease report this bug here: https://github.com/tidyverts/fabletools/issues")
  }
  idx_leaf <- unlist(x_leaf$.rows)
  x$.rows[unlist(x$.rows)[unlist(grp$loc)]] <- unlist(grp$match, recursive = FALSE)
  return(list(agg = x$.rows, leaf = idx_leaf))
}
