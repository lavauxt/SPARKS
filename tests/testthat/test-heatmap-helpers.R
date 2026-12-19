# Helpers shared by the expression / signature heatmaps and the correlation plots.
# They need ggplot2 and tidyr only (no Seurat).

test_that(".top_avg_genes drops junk genes and keeps the top genes of every column", {
  set.seed(1)
  avg <- matrix(rexp(60 * 4), 60, 4,
                dimnames = list(c("mt-co1", "Rps3", paste0("G", 1:58)), paste0("c", 1:4)))
  top <- .top_avg_genes(avg, "Mouse", 5L)
  expect_false(any(grepl(get_junk_pattern("Mouse"), rownames(top$avg))))
  expect_true(all(top$genes %in% rownames(top$avg)))
  expect_lte(length(top$genes), 5L * 4L)
  expect_equal(anyDuplicated(top$genes), 0L)
  for (j in seq_len(ncol(top$avg))) {
    best <- names(sort(top$avg[, j], decreasing = TRUE))[1L]
    expect_true(best %in% top$genes)
  }
  # nothing usable -> NULL, which callers turn into a skipped heatmap
  expect_null(.top_avg_genes(NULL, "Mouse", 5L))
  expect_null(.top_avg_genes(avg[0, , drop = FALSE], "Mouse", 5L))
  expect_null(.top_avg_genes(avg[1:3, , drop = FALSE], "Mouse", 5L))
})

test_that(".zscore_palette matches the [-2, 2] pheatmap breaks", {
  pal <- .zscore_palette()
  expect_length(pal$breaks, 101L)
  expect_length(pal$color, length(pal$breaks))
  expect_equal(range(pal$breaks), c(-2, 2))
})

test_that(".group_mean_matrix averages per group, with NA for empty groups", {
  set.seed(2)
  mat <- matrix(rnorm(5 * 12), 5, 12, dimnames = list(paste0("g", 1:5), paste0("cell", 1:12)))
  grp <- factor(rep(c("a", "b", "c"), each = 4), levels = c("a", "b", "c", "empty"))
  agg <- .group_mean_matrix(mat, colnames(mat), grp, levels(grp))
  expect_equal(dim(agg), c(5L, 4L))
  expect_equal(unname(agg[, "b"]), unname(rowMeans(mat[, 5:8])))
  expect_true(all(is.na(agg[, "empty"])))
  # a one-cell group is that cell's column
  one <- factor(c("u", rep("v", 11L)))
  agg1 <- .group_mean_matrix(mat, colnames(mat), one, levels(one))
  expect_equal(unname(agg1[, "u"]), unname(mat[, 1L]))
})

test_that(".zscore_tile_plot and .corr_heatmap_plot build renderable plots", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("tidyr")
  skip_if_not_installed("scales")
  set.seed(3)
  mat <- matrix(rnorm(20), 4, 5, dimnames = list(paste0("g", 1:4), paste0("grp", 1:5)))
  p <- .zscore_tile_plot(mat, rownames(mat), "title", ggplot2::element_text(face = "bold"))
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$data$Group), colnames(mat))
  expect_equal(levels(p$data$gene), rev(rownames(mat)))
  png <- tempfile(fileext = ".png")
  suppressWarnings(ggplot2::ggsave(png, p, width = 4, height = 3, dpi = 60))
  expect_gt(file.size(png), 500)

  cc <- stats::cor(matrix(rnorm(200), 40, 5, dimnames = list(NULL, paste0("A", 1:5))),
                   matrix(rnorm(160), 40, 4, dimnames = list(NULL, paste0("B", 1:4))))
  df <- as.data.frame(as.table(cc))
  colnames(df) <- c("Gene_X", "Gene_Y", "Correlation")
  p2 <- .corr_heatmap_plot(df, title = "T", subtitle = "S")
  expect_equal(p2$labels$title, "T")
  expect_equal(p2$labels$subtitle, "S")
  suppressWarnings(ggplot2::ggsave(png, p2, width = 4, height = 3, dpi = 60, bg = "white"))
  expect_gt(file.size(png), 500)
})
