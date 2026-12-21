#' Estimate models
#' 
#' Trains specified model definition(s) to a dataset. This function will 
#' estimate the a set of model definitions (passed via `...`) to each series
#' within `.data` (as identified by the key structure). The result will be a
#' mable (a model table), which neatly stores the estimated models in a tabular
#' structure. Rows of the data identify different series within the data, and
#' each model column contains all models from that model definition. Each cell
#' in the mable identifies a single model.
#' 
#' @param .data A data structure suitable for the models (such as a `tsibble`)
#' @param ... Definitions for the models to be used. All models must share the
#' same response variable.
#'
#' @rdname model
#' @export
model <- function(.data, ...){
  UseMethod("model")
}

#' @rdname model
#' 
#' @param .safely If a model encounters an error, rather than aborting the process a [NULL model][null_model()] will be returned instead. This allows for an error to occur when computing many models, without losing the results of the successful models.
#' @param .progress Whether to show a progress bar (`TRUE` or `FALSE`), or a
#' string to show a progress bar with that name. By default, progress bars are
#' only shown in interactive sessions (see [rlang::is_interactive()]). How
#' progress bars are shown is configured with cli's options (see
#' [cli::cli-config]).
#' 
#' @section Parallel:
#' 
#' Models can be estimated in parallel with the
#' [mirai](https://cran.r-project.org/package=mirai) package. Start parallel
#' workers with `mirai::daemons()` (for example, `mirai::daemons(4)`), and the
#' models for each series are then estimated in parallel. The same applies to
#' other computations on the models of a mable, such as [forecast()],
#' [generate()], [fitted()] and [residuals()]. Use `mirai::daemons(0)` to stop
#' the workers and compute sequentially again. Workers can also be started on
#' other machines; see `mirai::daemons()`.
#' 
#' Results computed in parallel are reproducible from [set.seed()], whatever
#' the number of workers: each series is given its own random number stream
#' (any `seed` given to `mirai::daemons()` is not used). These streams differ
#' from those used sequentially, so random results (such as sample paths from
#' [generate()]) differ between parallel and sequential computation.
#' 
#' Warnings and messages from the workers are shown once their results are
#' returned. Printed output (such as tracing) from models is only shown if the
#' workers are started with `mirai::daemons(output = TRUE)`.
#' 
#' Options:
#' 
#' * `fabletools.compute`: the mirai compute profile to use (the `.compute`
#'   argument of `mirai::daemons()`). The default profile is used if not set.
#' * `fabletools.chunk_size`: the number of models computed in each parallel
#'   task. By default the work is split into four tasks per worker.
#' 
#' Parallel processing with [future](https://cran.r-project.org/package=future)
#' (by setting a [`future::plan()`]) is `r lifecycle::badge("deprecated")`, and
#' is only used when mirai workers have not been started.
#' 
#' Workers load the installed versions of fabletools and model packages (such
#' as fable). Packages used in a model's formula are loaded as needed, and
#' objects from the global environment used in a formula are sent with the
#' model.
#' 
#' @section Progress:
#' 
#' In interactive sessions, a progress bar from the
#' [cli](https://cli.r-lib.org) package is shown while models are estimated if
#' this takes more than a few seconds. The same applies to other computations
#' on the models of a mable, such as [forecast()], [generate()], [fitted()] and
#' [residuals()]. Progress bars are not shown in non-interactive sessions (such
#' as when rendering documents or running scripts) unless requested.
#' 
#' The `.progress` argument shows or hides the progress bar of a single call,
#' and can give it a name.
#' How progress bars are shown is configured with cli's options (see
#' [cli::cli-config]). For example, `options(cli.progress_show_after = 10)`
#' only shows progress bars after 10 seconds (`Inf` hides them),
#' `options(cli.progress_clear = FALSE)` keeps them once finished, and
#' `options(cli.progress_handlers = "progressr")` reports progress with the
#' [progressr](https://cran.r-project.org/package=progressr) package instead.
#' 
#' With the deprecated future backend, progress is instead reported with the
#' progressr package (if installed), by wrapping the code with
#' `progressr::with_progress()`.
#' 
#' @examplesIf requireNamespace("fable", quietly = TRUE) && requireNamespace("tsibbledata", quietly = TRUE)
#' library(fable)
#' library(tsibbledata)
#' 
#' # Training an ETS(M,Ad,A) model to Australian beer production
#' aus_production %>%
#'   model(ets = ETS(log(Beer) ~ error("M") + trend("Ad") + season("A")))
#' 
#' # Training a seasonal naive and ETS(A,A,A) model to the monthly 
#' # "Food retailing" turnover for selected Australian states.
#' library(dplyr)
#' aus_retail %>% 
#'   filter(
#'     Industry == "Food retailing",
#'     State %in% c("Victoria", "New South Wales", "Queensland")
#'   ) %>% 
#'   model(
#'     snaive = SNAIVE(Turnover),
#'     ets = ETS(log(Turnover) ~ error("A") + trend("A") + season("A")),
#'   )
#' 
#' @export
model.tbl_ts <- function(.data, ..., .safely = TRUE, .progress = NULL){
  nm <- map(enexprs(...), expr_text)
  models <- dots_list(...)
  
  if(length(models) == 0){
    abort("At least one model must be specified.")
  }
  if(!all(is_mdl <- map_lgl(models, inherits, "mdl_spec"))){
    abort(sprintf("Model definition(s) incorrectly created: %s
Check that specified model(s) are model definitions.", nm[which(!is_mdl)[1]]))
  }
  
  # Modifiers applied to the whole column of models (such as reconciliation)
  # once every series is estimated.
  col_modifiers <- map(models, function(x) x %@% "mdl_lst_modifier")
  
  num_key <- n_keys(.data)
  num_mdl <- length(models)
  local_progress(.progress, num_mdl * num_key, "Estimating models")
  
  kv <- key_vars(.data)
  
  # Without any series to estimate, the structure of the mable (and its
  # results) is obtained from the model definitions (#313).
  ptype <- NULL
  if(num_key == 0){
    ptype <- map(models, model_definition_ptype, .data = .data)
    if(length(unique(map(ptype, response_vars))) > 1){
      abort("A mable can only contain models with the same response variable(s).")
    }
    ptype <- ptype[[1]]
  }
  
  data_cols <- names(.data)
  .data <- nest_keys(.data, "lst_data", gaps = TRUE)
  
  # Global variables used by the formulas aren't available to parallel
  # workers, so they are kept with each model definition (#412).
  if(num_key > 0 && parallel_backend() != "sequential"){
    models <- map(models, snapshot_model_globals, data_cols = data_cols)
  }
  
  # Each model definition is estimated for each series, in a single (possibly
  # parallel) map over both.
  lst_data <- .data[["lst_data"]]
  fits <- par_mapply(
    estimate_series,
    rep(lst_data, num_mdl),
    rep(models, each = num_key),
    MoreArgs = list(.safely = .safely)
  )
  mdl_id <- factor(rep(seq_len(num_mdl), each = num_key), levels = seq_len(num_mdl))
  fits <- unname(split(fits, mdl_id))
  names(fits) <- ifelse(nchar(names(models)), names(models), nm)
  
  # Report errors if estimated safely
  if(.safely){
    fits <- imap(fits, function(x, nm){
      err <- map_lgl(x, function(x) !is.null(x[["error"]]))
      if((tot_err <- sum(err)) > 0){
        err_msg <- table(map_chr(x[err], function(x) x[["error"]][["message"]]))
        warn(
          sprintf("%i error%s encountered for %s\n%s\n",
                  tot_err,
                  if(tot_err > 1) sprintf("s (%i unique)", length(err_msg)) else "", 
                  nm,
                  paste0("[", err_msg, "] ", names(err_msg), collapse = "\n")
          )
        )
      }
      map(x, function(x) x[["result"]])
    })
  }
  
  # Composite models of each series are combined into a model data frame
  fits <- map2(fits, models, function(x, spec) {
    if(is_composite_spec(spec)) bind_composite_rows(x) else new_mdl_lst(x)
  })
  fits <- map2(fits, col_modifiers, function(x, f) if(is.null(f)) x else f(x))
  
  .data %>% 
    transmute(
      !!!syms(kv),
      !!!fits
    ) %>% 
    build_mable(key = !!kv, model = names(fits), ptype = ptype)
}

# Estimate a model definition for one series. When estimated safely, the
# result is a list of the model (a null model if estimation failed) and the
# error.
estimate_series <- function(dt, mdl, .safely = TRUE){
  if(!.safely) return(estimate(dt, mdl))
  out <- safely(estimate)(dt, mdl)
  if(is.null(out$result)){
    f <- quo(!!mdl$formula)
    f <- set_env(f, mdl$env)
    out$result <- estimate(dt, null_model(!!f))
  }
  out
}

# A model without any data (see `mable_ptype()`) for a model definition and
# dataset without any series, found without estimating the model. The data is
# set directly as `add_data()` would apply the model's checks, which reject
# datasets without observations.
model_definition_ptype <- function(.model, .data){
  .data <- unkey_tsibble(.data)
  .model$stage <- "estimate"
  .model$data <- .data
  on.exit({
    .model$remove_data()
    .model$stage <- NULL
  })
  validate_formula(.model, .data)
  # Specials which need observations (such as trend()) aren't needed for the
  # structure of the model, so only the response is parsed if they fail.
  parsed <- tryCatch(
    parse_model(.model),
    error = function(e) list2(model = .model, !!!parse_model_lhs(.model))
  )
  params <- model_data_params(.data, parsed)
  .data <- model_data(.data, .model, parsed)
  .data[names(params)] <- params
  fit <- structure(
    list(n = 0L, vars = map_chr(parsed$expressions, expr_name)),
    class = "null_mdl"
  )
  new_model.default(fit, .model, .data, parsed$response, parsed$transformation)
}

#' Extract the left hand side of a model
#' 
#' @param model A formula
#' 
#' @export
model_lhs <- function(model){
  f <- model$formula
  if(is_quosure(f)){
    f <- get_expr(f)
  }
  if(is.formula(f)){
    return(f_lhs(f))
  }
  if(is.call(f)) {
    if(call_name(f) == "~")
      return(f[[2]])
  }
  f
}

#' Extract the right hand side of a model
#' 
#' @param model A formula
#' 
#' @export
model_rhs <- function(model){
  if(is.formula(model$formula)){
    f_rhs(model$formula)
  }
  else{
    expr(NULL)
  }
}
