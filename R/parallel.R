# Parallel processing
#
# Every parallel computation in fabletools goes through `par_mapply()`, which
# runs on one of three backends (in order of precedence):
#
# 1. mirai, when daemons are set with `mirai::daemons()` (on the compute
#    profile given by `options(fabletools.compute = )`).
# 2. future, when a non-sequential `future::plan()` is active. This is
#    soft-deprecated in favour of mirai.
# 3. sequential otherwise.
#
# mirai doesn't relay conditions, progress or reproducible seeds from its
# daemons, so these are handled here: seeds are made in the host for each
# element from the user's `set.seed()`, conditions are captured in the worker
# and re-signalled in the host, and progress is reported by the host as
# results are collected.

# Which backend parallel code in fabletools uses.
parallel_backend <- function() {
  if (isNamespaceLoaded("mirai") && mirai::daemons_set(.compute = par_compute())) {
    return("mirai")
  }
  if (use_future()) return("future")
  "sequential"
}

par_compute <- function() {
  getOption("fabletools.compute")
}

# Use future-based parallelism only when the future package is loaded and a
# non-sequential plan is active, regardless of whether future is attached
# (#363). This keeps the default sequential code path (and RNG) unchanged when
# future is merely attached under a sequential plan (#420).
use_future <- function() {
  isNamespaceLoaded("future") && !inherits(future::plan(), "sequential")
}

# Apply `.f` to each element of `...` (as `mapply(SIMPLIFY = FALSE)`), in
# parallel when a backend is set up. `.progress` is a progressr progressor to
# signal for each element (one is made if not given). `.seed` gives each element
# its own reproducible RNG stream when computed in parallel.
par_mapply <- function(.f, ..., MoreArgs = list(), .progress = NULL, .seed = TRUE) {
  args <- list(...)
  n <- length(args[[1L]])
  p <- .progress %||% progressr::progressor(n)
  switch(
    parallel_backend(),
    mirai = par_mapply_mirai(.f, args, MoreArgs, p, .seed),
    future = par_mapply_future(.f, args, MoreArgs, p, .seed),
    exec(mapply, FUN = par_with_progress(.f, p), !!!args,
         MoreArgs = MoreArgs, SIMPLIFY = FALSE)
  )
}

# Signal progress after each call of `.f`. This is created in its own frame so
# that the function sent to future workers only carries `.f` and `p`, rather
# than the frame of its caller (which holds all of the data or models).
par_with_progress <- function(.f, p) {
  force(.f)
  force(p)
  function(...) {
    on.exit(p())
    .f(...)
  }
}

par_mapply_future <- function(.f, args, MoreArgs, p, .seed) {
  check_installed("future.apply")
  lifecycle::deprecate_soft(
    "1.0.0", I("Parallel processing with `future::plan()`"),
    details = c(
      "Set up parallel workers with `mirai::daemons()` instead.",
      i = "For example, `plan(multisession, workers = 4)` becomes `mirai::daemons(4)`, and `plan(sequential)` becomes `mirai::daemons(0)`."
    ),
    user_env = global_env()
  )
  exec(
    future.apply::future_mapply,
    FUN = par_with_progress(.f, p),
    !!!args,
    MoreArgs = MoreArgs,
    SIMPLIFY = FALSE,
    future.globals = FALSE,
    future.seed = .seed
  )
}

par_mapply_mirai <- function(.f, args, MoreArgs, p, .seed) {
  n <- length(args[[1L]])
  out <- vector("list", n)
  if (n == 0L) return(out)
  compute <- par_compute()
  seeds <- if (.seed) par_seeds(n)
  idx <- par_chunks(n, mirai::info(.compute = compute)[["connections"]])
  tasks <- lapply(idx, function(i) {
    list(args = lapply(args, `[`, i), seeds = seeds[i])
  })
  mm <- unclass(mirai::mirai_map(
    tasks, par_worker,
    .args = list(.f = .f, MoreArgs = MoreArgs),
    .compute = compute
  ))
  # Cancel the outstanding tasks if interrupted, or if a task errors.
  on.exit(mirai::stop_mirai(mm), add = TRUE)
  todo <- seq_along(mm)
  while (length(todo)) {
    k <- todo[mirai::race_mirai(mm[todo], .compute = compute)]
    res <- mm[[k]]$data
    if (mirai::is_error_value(res)) {
      abort(c(
        "A parallel worker failed.",
        x = paste(format(res), collapse = "\n")
      ))
    }
    for (r in res) {
      lapply(r$conditions, par_resignal)
      if (!is.null(r$error)) stop(r$error)
    }
    out[idx[[k]]] <- lapply(res, `[[`, "value")
    p(amount = length(idx[[k]]))
    todo <- todo[todo != k]
  }
  on.exit()
  # Names as given by `mapply()`
  first <- args[[1L]]
  names(out) <- names(first) %||% if (is.character(first)) first
  out
}

# Computes a chunk of elements on a mirai daemon. As a namespace-level function
# its environment is sent by reference, so only the task and arguments are
# serialised.
par_worker <- function(task, .f, MoreArgs) {
  # Restore the RNG state afterwards, which matters when the task is computed
  # in the user's session (with `mirai::daemons(sync = TRUE)`).
  if (!is.null(task$seeds)) {
    old_seed <- globalenv()[[".Random.seed"]]
    on.exit(
      if (is.null(old_seed)) {
        rm(".Random.seed", envir = globalenv())
      } else {
        assign(".Random.seed", old_seed, envir = globalenv())
      },
      add = TRUE
    )
  }
  lapply(seq_along(task$args[[1L]]), function(i) {
    if (!is.null(task$seeds)) {
      assign(".Random.seed", task$seeds[[i]], envir = globalenv())
    }
    conditions <- list()
    error <- NULL
    keep <- function(cnd) conditions[[length(conditions) + 1L]] <<- cnd
    value <- withCallingHandlers(
      tryCatch(
        exec(.f, !!!lapply(task$args, `[[`, i), !!!MoreArgs),
        error = function(e) {
          error <<- e
          NULL
        }
      ),
      warning = function(w) {
        keep(w)
        tryInvokeRestart("muffleWarning")
      },
      message = function(m) {
        keep(m)
        tryInvokeRestart("muffleMessage")
      }
    )
    list(value = value, conditions = conditions, error = error)
  })
}

# Re-signal a condition from a worker in the host, so that handlers set up by
# the user see it as they would sequentially.
par_resignal <- function(cnd) {
  if (inherits(cnd, "warning")) {
    warning(cnd)
  } else if (inherits(cnd, "message")) {
    message(cnd)
  } else {
    signalCondition(cnd)
  }
  invisible()
}

# Reproducible L'Ecuyer-CMRG streams for `n` elements, from the user's RNG
# state. The ambient stream is advanced once (as `future.seed = TRUE` does),
# and the user's RNG kind is left unchanged.
par_seeds <- function(n) {
  if (!exists(".Random.seed", globalenv(), inherits = FALSE)) set.seed(NULL)
  s <- sample.int(.Machine$integer.max, 1L)
  old <- get(".Random.seed", globalenv(), inherits = FALSE)
  on.exit(assign(".Random.seed", old, envir = globalenv()))
  RNGkind("L'Ecuyer-CMRG")
  set.seed(s)
  seed <- get(".Random.seed", globalenv(), inherits = FALSE)
  out <- vector("list", n)
  for (i in seq_len(n)) {
    out[[i]] <- seed
    seed <- parallel::nextRNGStream(seed)
  }
  out
}

# Contiguous chunks of `seq_len(n)`. Several chunks per daemon keep the work
# balanced, while chunking limits the overhead of sending each task (and the
# function and its arguments with it). The chunk size can be set with
# `options(fabletools.chunk_size = )`.
par_chunks <- function(n, n_daemons, chunks_per_daemon = 4L) {
  size <- getOption("fabletools.chunk_size")
  n_chunks <- if (is.null(size)) {
    min(n, chunks_per_daemon * max(n_daemons, 1L))
  } else {
    ceiling(n / max(as.integer(size), 1L))
  }
  unname(split(seq_len(n), ceiling(seq_len(n) * n_chunks / n)))
}
