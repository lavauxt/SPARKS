test_that(".parallel_settings: auto workers, bad values, multicore fallback", {
  skip_if_not_installed("future")
  ps <- SPARKS:::.parallel_settings(list(strategy = "multisession", workers = "auto"))
  expect_true(ps$workers >= 1L && ps$workers <= 8L)
  expect_equal(SPARKS:::.parallel_settings(list(workers = 0))$workers, 1L)
  expect_equal(SPARKS:::.parallel_settings(list(workers = 3))$workers, 3L)
  if (!future::supportsMulticore()) {
    expect_equal(SPARKS:::.parallel_settings(list(strategy = "multicore"))$strategy, "multisession")
  }
})

test_that(".bp_param is NULL when parallelism is off and picks a Windows-safe back-end", {
  skip_if_not_installed("future"); skip_if_not_installed("BiocParallel")
  expect_null(SPARKS:::.bp_param(list(enable = FALSE)))
  expect_s4_class(SPARKS:::.bp_param(list(enable = TRUE, workers = 1)), "SerialParam")
  p <- SPARKS:::.bp_param(list(enable = TRUE, workers = 2))
  if (.Platform$OS.type == "windows") expect_s4_class(p, "SnowParam")
  else expect_true(methods::is(p, "BiocParallelParam"))
})
