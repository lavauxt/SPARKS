test_that(".match_labels: @immune token, exact names and regular expressions", {
  v <- c("T cells", "Fibroblasts", "Macrophages", NA, "Epithelial cells", "b cells")
  expect_equal(SPARKS:::.match_labels(v, "@immune"), c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(SPARKS:::.match_labels(v, c("@immune", "Fibroblasts"), exact = TRUE),
               c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(SPARKS:::.match_labels(v, "fibro|epith"), c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(SPARKS:::.match_labels(v, "Fibroblasts", exact = TRUE), v %in% "Fibroblasts")
  expect_false(any(SPARKS:::.match_labels(c("Fibroblasts", "Endothelial cells", "Epithelial cells"), "@immune")))
})

test_that("filter_cells config: off by default, defaults filled, bad values rejected", {
  base <- system.file("config_template_mouse.yaml", package = "SPARKS")
  skip_if(!nzchar(base), "config template not installed")
  cfg <- SPARKS::load_pipeline_config(base)
  expect_false(cfg$filter_cells$run)
  expect_equal(cfg$filter_cells$mode, "exclude")
  expect_equal(cfg$filter_cells$pattern, "@immune")
  ov <- tempfile(fileext = ".yaml")
  writeLines(c("filter_cells:", "  run: true", "  mode: drop"), ov)
  expect_error(SPARKS::load_pipeline_config(base, ov), "mode")
})
