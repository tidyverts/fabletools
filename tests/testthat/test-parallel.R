# Run code with mirai daemons, stopping them afterwards. `sync = TRUE` computes
# the tasks in this session, testing the mirai code path without workers.
local_daemons <- function(..., .env = parent.frame()) {
  skip_if_not_installed("mirai", "2.6.0")
  mirai::daemons(...)
  withr::defer(mirai::daemons(0), envir = .env)
}

# Real daemons load the installed fabletools, which must include this code.
local_real_daemons <- function(n = 2, .env = parent.frame()) {
  skip_on_cran()
  local_daemons(n, .env = .env)
  has_par <- mirai::mirai(exists("par_mapply", envir = asNamespace("fabletools")))[]
  skip_if_not(isTRUE(has_par), "The installed fabletools predates mirai support.")
}

test_that("the backend is sequential unless daemons are set", {
  skip_if_not_installed("mirai", "2.6.0")
  expect_equal(parallel_backend(), "sequential")
  local({
    local_daemons(sync = TRUE)
    expect_equal(parallel_backend(), "mirai")
  })
  expect_equal(parallel_backend(), "sequential")
})

test_that("the compute profile is set with `fabletools.compute`", {
  local_daemons(sync = TRUE, .compute = "fbl_test")
  expect_equal(parallel_backend(), "sequential")
  withr::local_options(fabletools.compute = "fbl_test")
  expect_equal(parallel_backend(), "mirai")
})

test_that("par_mapply() keeps the order and names of its inputs", {
  local_daemons(sync = TRUE)
  x <- set_names(1:10, letters[1:10])
  expected <- mapply(function(x, y, z) x * y + z, x, 10:1, MoreArgs = list(z = 0.5), SIMPLIFY = FALSE)
  for (size in list(NULL, 1, 3, 20)) {
    withr::local_options(fabletools.chunk_size = size)
    expect_identical(
      par_mapply(function(x, y, z) x * y + z, x, 10:1, MoreArgs = list(z = 0.5)),
      expected
    )
  }
  expect_identical(par_mapply(identity, list()), list())
})

test_that("par_chunks() splits the elements into contiguous chunks", {
  expect_equal(par_chunks(10, 1), list(1:2, 3:5, 6:7, 8:10))
  expect_equal(par_chunks(3, 4), list(1L, 2L, 3L))
  expect_equal(par_chunks(1, 4), list(1L))
  expect_equal(par_chunks(10, 0), par_chunks(10, 1))
  withr::local_options(fabletools.chunk_size = 4)
  expect_equal(lengths(par_chunks(10, 8)), c(3, 3, 4))
  expect_equal(unlist(par_chunks(10, 8)), 1:10)
})

test_that("warnings and messages from workers are relayed", {
  local_daemons(sync = TRUE)
  f <- function(x) {
    if (x == 2) warning("warned ", x)
    if (x == 3) message("messaged ", x)
    x
  }
  expect_warning(
    expect_message(out <- par_mapply(f, 1:4), "messaged 3"),
    "warned 2"
  )
  expect_equal(out, as.list(1:4))
})

test_that("errors from workers are rethrown unchanged", {
  local_daemons(sync = TRUE)
  f <- function(x) {
    if (x == 3) abort("failed", class = "fbl_test_error")
    x
  }
  expect_error(par_mapply(f, 1:4), class = "fbl_test_error")
})

test_that("one progress bar covers every element", {
  withr::local_options(
    cli.progress_handlers_only = "logger",
    cli.progress_show_after = 0
  )
  f <- function(.f) {
    local_progress(TRUE, 20, "test")
    c(par_mapply(.f, 1:10), par_mapply(identity, 1:10))
  }
  # Calls nested in the elements report no progress of their own.
  log <- capture.output(out <- f(function(x) par_mapply(identity, 1:3)))
  expect_length(grep("created", log), 1)
  expect_match(log, "20/20 terminated (done)", fixed = TRUE, all = FALSE)

  local_daemons(sync = TRUE)
  withr::local_options(fabletools.chunk_size = 3)
  log <- capture.output(out <- f(identity))
  expect_length(grep("created", log), 1)
  expect_match(log, "20/20 terminated (done)", fixed = TRUE, all = FALSE)
})

test_that("progress is only shown when requested or interactive", {
  withr::local_options(
    cli.progress_handlers_only = "logger",
    cli.progress_show_after = 0
  )
  f <- function(.progress) {
    local_progress(.progress, 2)
    par_mapply(identity, 1:2)
  }
  expect_length(capture.output(out <- f(NULL)), 0)
  expect_length(capture.output(out <- f(FALSE)), 0)
  withr::local_options(rlang_interactive = TRUE)
  expect_match(capture.output(out <- f(NULL)), "created", all = FALSE)
  expect_length(capture.output(out <- f(FALSE)), 0)
  expect_error(f(1), "`.progress` must be")
})

test_that("progress bars can be named", {
  name <- NULL
  local_mocked_bindings(
    cli_progress_bar = function(name = NULL, ...) {
      name <<- name
      FALSE
    },
    .package = "cli"
  )
  f <- function(.progress) local_progress(.progress, 2, "default")
  f(TRUE)
  expect_equal(name, "default")
  f("named")
  expect_equal(name, "named")
})

test_that("the progress bar's total grows to cover every element", {
  withr::local_options(
    cli.progress_handlers_only = "logger",
    cli.progress_show_after = 0
  )
  f <- function() {
    local_progress(TRUE, 2)
    par_mapply(identity, 1:2)
    par_mapply(identity, 1:3)
  }
  expect_match(capture.output(out <- f()), "5/5 terminated (done)", fixed = TRUE, all = FALSE)
})

test_that("random results are reproducible whatever the chunking", {
  local_daemons(sync = TRUE)
  draw <- function(x) stats::runif(1)
  set.seed(42)
  a <- par_mapply(draw, 1:8)
  after_a <- stats::runif(1)
  withr::local_options(fabletools.chunk_size = 1)
  set.seed(42)
  b <- par_mapply(draw, 1:8)
  after_b <- stats::runif(1)
  expect_identical(a, b)
  expect_identical(after_a, after_b)
  expect_length(unique(unlist(a)), 8)
  # The RNG kind of the session is unchanged
  expect_equal(RNGkind()[1], "Mersenne-Twister")
})

test_that("model() and forecast() with mirai match sequential results", {
  skip_if_not_installed("fable")
  seq_fit <- model(lung_deaths_long_tr, ets = fable::ETS(value), snaive = fable::SNAIVE(value))
  seq_fc <- forecast(seq_fit, h = 3)
  local_daemons(sync = TRUE)
  withr::local_options(fabletools.chunk_size = 1)
  fit <- model(lung_deaths_long_tr, ets = fable::ETS(value), snaive = fable::SNAIVE(value))
  expect_equal(tidy(fit), tidy(seq_fit))
  expect_equal(forecast(fit, h = 3), seq_fc)
})

test_that("model() reports errors from parallel estimation", {
  skip_if_not_installed("fable")
  local_daemons(sync = TRUE)
  expect_warning(
    fit <- model(lung_deaths_long_tr, fable::ETS(value ~ not_a_variable)),
    "2 errors \\(1 unique\\)"
  )
  expect_s3_class(fit[[2]][[1]]$fit, "null_mdl")
  expect_error(
    model(lung_deaths_long_tr, fable::ETS(value ~ not_a_variable), .safely = FALSE),
    "Exogenous regressors are not supported"
  )
})

test_that("model() with mirai works without series", {
  skip_if_not_installed("fable")
  local_daemons(sync = TRUE)
  fit <- model(lung_deaths_long_tr[0, ], fable::SNAIVE(value), fable::NAIVE(value))
  expect_equal(dim(fit), c(0, 3))
})

test_that("mirai takes precedence over a future plan", {
  skip_if_not_installed("future")
  skip_on_cran()
  old_plan <- future::plan(future::multisession, workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  local_daemons(sync = TRUE)
  expect_equal(parallel_backend(), "mirai")
  withr::local_options(lifecycle_verbosity = "warning")
  expect_no_warning(par_mapply(identity, 1:3))
})

test_that("real daemons give reproducible results whatever their number", {
  skip_if_not_installed("fable")
  fit <- model(lung_deaths_long_tr, ets = fable::ETS(value))
  sims <- local({
    local_real_daemons(2)
    set.seed(1)
    generate(fit, h = 3, times = 2)$.sim
  })
  local({
    local_real_daemons(1)
    set.seed(1)
    expect_identical(generate(fit, h = 3, times = 2)$.sim, sims)
  })
})

test_that("real daemons see global objects used in formulas (#412)", {
  skip_if_not_installed("fable")
  local_real_daemons(2)
  assign("fbl_test_k", 1500, envir = globalenv())
  assign("fbl_test_data", lung_deaths_long_tr, envir = globalenv())
  withr::defer(rm("fbl_test_k", "fbl_test_data", envir = globalenv()))
  fit <- evalq(
    fabletools::model(fbl_test_data, fable::TSLM(value ~ trend() + I(value > fbl_test_k))),
    globalenv()
  )
  expect_false(any(map_lgl(fit[[2]], function(x) is_null_model(x$fit))))
})

test_that("parallel code within a daemon runs sequentially", {
  local_real_daemons(1)
  expect_equal(
    mirai::mirai(fabletools:::parallel_backend())[],
    "sequential"
  )
})

test_that("model() and mable methods show one progress bar when requested", {
  skip_if_not_installed("fable")
  withr::local_options(
    cli.progress_handlers_only = "logger",
    cli.progress_show_after = 0
  )
  log <- capture.output(
    fit <- model(lung_deaths_long_tr, ets = fable::ETS(value), snaive = fable::SNAIVE(value), .progress = TRUE)
  )
  expect_length(grep("created", log), 1)
  expect_match(log, "4/4 terminated (done)", fixed = TRUE, all = FALSE)
  log <- capture.output(fc <- forecast(fit, h = 2, .progress = TRUE))
  expect_length(grep("created", log), 1)
  expect_match(log, "4/4 terminated (done)", fixed = TRUE, all = FALSE)
  expect_length(capture.output(res <- residuals(fit)), 0)
})
