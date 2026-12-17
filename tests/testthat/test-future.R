test_that("use_future() depends on the active plan, not attachment (#363, #420)", {
  skip_if_not_installed("future")
  old_plan <- future::plan()
  on.exit(future::plan(old_plan), add = TRUE)

  future::plan(future::sequential)
  expect_false(use_future())

  future::plan(future::multisession, workers = 2)
  expect_true(use_future())

  future::plan(future::sequential)
  expect_false(use_future())
})

test_that("parallel processing with future is deprecated, and still works", {
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  skip_on_cran()
  old_plan <- future::plan(future::multisession, workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  withr::local_options(lifecycle_verbosity = "warning")
  expect_equal(parallel_backend(), "future")
  expect_warning(
    out <- par_mapply(function(x, y) x + y, 1:4, 4:1),
    class = "lifecycle_warning_deprecated"
  )
  expect_equal(out, as.list(rep(5L, 4)))
})
