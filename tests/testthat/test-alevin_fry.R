# alevin-fry input format: layout detection, USA collapsing, symbol mapping.

make_fry_sample <- function(root, with_annotation = TRUE) {
  data_dir <- file.path(root, "data")
  qdir <- file.path(data_dir, "S1", "quant", "alevin")
  dir.create(qdir, recursive = TRUE)
  # cells x features, features ordered S, U, A as alevin-fry writes them
  m <- matrix(c(1, 0, 2,   0, 3, 0,    # g1-S, g2-S
                5, 0, 0,   0, 0, 7,    # g1-U, g2-U
                10, 0, 0,  0, 20, 0),  # g1-A, g2-A
              nrow = 3)
  Matrix::writeMM(Matrix::Matrix(m, sparse = TRUE), file.path(qdir, "quants_mat.mtx"))
  writeLines(c("bc1", "bc2", "bc3"), file.path(qdir, "quants_mat_rows.txt"))
  writeLines(c("ENSMUSG00000000001", "ENSMUSG00000000002",
               "ENSMUSG00000000001-U", "ENSMUSG00000000002-U",
               "ENSMUSG00000000001-A", "ENSMUSG00000000002-A"),
             file.path(qdir, "quants_mat_cols.txt"))
  if (with_annotation) {
    utils::write.table(
      data.frame(GENEID = c("ENSMUSG00000000001", "ENSMUSG00000000002"),
                 GENENAME = c("Aaa", "Bbb"), GENEBIOTYPE = "protein_coding"),
      file.path(data_dir, "gene_annotation.tsv"),
      sep = "\t", quote = FALSE, row.names = FALSE)
  }
  data_dir
}

test_that("alevin-fry layout is auto-detected", {
  root <- tempfile("fry_"); on.exit(unlink(root, recursive = TRUE))
  data_dir <- make_fry_sample(root)
  expect_identical(.detect_quant_format(file.path(data_dir, "S1")), "alevin_fry")
})

test_that("USA matrix is collapsed and renamed to symbols", {
  root <- tempfile("fry_"); on.exit(unlink(root, recursive = TRUE))
  data_dir <- make_fry_sample(root)

  res <- .load_counts("S1", data_dir, cfg = list(input = list(format = "auto")))
  expect_identical(attr(res, "quant_format"), "alevin_fry")
  expect_identical(rownames(res), c("Aaa", "Bbb"))
  expect_identical(colnames(res), c("bc1", "bc2", "bc3"))
  expect_equal(unname(as.matrix(res)["Aaa", ]), c(11, 0, 2))   # S + A
  expect_equal(unname(as.matrix(res)["Bbb", ]), c(0, 23, 0))

  sn <- .load_counts("S1", data_dir,
                     cfg = list(input = list(alevin_fry_usa = "snRNA")), format = "alevin_fry")
  expect_equal(unname(as.matrix(sn)["Bbb", ]), c(0, 23, 7))    # S + A + U
  sp <- .load_counts("S1", data_dir,
                     cfg = list(input = list(alevin_fry_usa = "spliced")), format = "alevin_fry")
  expect_equal(unname(as.matrix(sp)["Aaa", ]), c(1, 0, 2))
})

test_that("missing gene_annotation.tsv gives an actionable error", {
  root <- tempfile("fry_"); on.exit(unlink(root, recursive = TRUE))
  data_dir <- make_fry_sample(root, with_annotation = FALSE)
  expect_error(.load_alevin_fry(file.path(data_dir, "S1"), data_dir, list()),
               "gene_annotation")
})
