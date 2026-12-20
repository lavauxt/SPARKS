# Extract the embedded JSON data block from a built report.
report_data <- function(html_path) {
  html <- paste(readLines(html_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  m <- regmatches(html, regexec('<script id="sparks-data" type="application/json">(.*?)</script>', html, perl = TRUE))[[1L]]
  jsonlite::fromJSON(gsub("<\\/", "</", m[[2L]], fixed = TRUE), simplifyVector = FALSE)
}

# Text of one lazily decoded block ("sd-<id>", "sf-<id>", "sr-files", "si-<id>", ...).
report_blob <- function(html, id, type = "application/json") {
  open <- sprintf('<script type="%s" id="%s">', type, id)
  start <- regexpr(open, html, fixed = TRUE)
  if (start < 0L) return(NULL)
  from <- start + nchar(open)
  substr(html, from, from + regexpr("</script>", substring(html, from), fixed = TRUE) - 2L)
}
report_blob_json <- function(html, id) {
  txt <- report_blob(html, id)
  if (is.null(txt)) NULL else jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

build_demo_report <- function() {
  skip_if_no_report_stack()
  dir <- demo_copy(parent.frame())
  out <- file.path(dir, "SPARKS_all_results.html")
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE))
  list(dir = dir, path = out, html = paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
}

test_that("sparks_report writes one self-contained HTML file", {
  r <- build_demo_report()
  expect_true(file.exists(r$path))
  expect_gt(file.size(r$path), 1e6)   # plotly.js is inlined
  # no external scripts, stylesheets or fonts: it must work offline
  expect_false(grepl("<script[^>]+src=", r$html))
  expect_false(grepl("<link[^>]+href=", r$html))
  expect_false(grepl("https?://[^\"' ]+\\.(js|css|woff2?)", r$html))
  # plotly.js ships exactly once (its bundle sets window.PLOTLYENV)
  expect_equal(lengths(regmatches(r$html, gregexpr("window.PLOTLYENV", r$html, fixed = TRUE))), 1L)
  # exactly two executable scripts (plotly.js and the report); the rest are inert data blocks
  expect_equal(lengths(regmatches(r$html, gregexpr("<script>", r$html, fixed = TRUE))), 2L)
  expect_match(r$html, "<title>SPARKS report - ", fixed = FALSE)
  expect_match(r$html, "Synthetic demo data", fixed = TRUE)
})

test_that("the report data block is valid JSON with every section", {
  r <- build_demo_report()
  d <- report_data(r$path)
  expect_named(d, c("meta", "theme_map", "kind_labels", "summary", "datasets", "tables",
                    "figures", "images", "files", "run", "identity_groups"), ignore.order = TRUE)
  expect_true(d$meta$demo)
  expect_equal(d$summary$cells, 240)
  expect_equal(d$summary$samples, 4)
  expect_gte(length(d$datasets), 1L)
  # the index only holds dataset heads; cells, coordinates and genes sit in "sd-<id>"
  expect_null(d$datasets[[1L]]$cells)
  ds <- report_blob_json(r$html, paste0("sd-", d$datasets[[1L]]$id))
  expect_length(ds$cells, 240L)
  expect_length(ds$x, 240L)
  expect_true(all(c("cell_type", "orig.ident", "condition") %in% names(ds$meta)))
  expect_equal(ds$meta$cell_type$type, "cat")
  expect_length(ds$meta$cell_type$codes, 240L)
  expect_true("CD3E" %in% names(ds$genes))
  # sparse gene entries are arrays even when they hold one value
  expect_true(is.list(ds$genes$CD3E$i))
  kinds <- vapply(d$tables, function(t) t$kind, character(1))
  expect_true(all(c("markers_all", "gsea", "proportions", "deg_counts") %in% kinds))
  tabs <- vapply(d$figures, function(f) f$tab, character(1))
  expect_true(all(c("overview", "qc", "de", "enrichment", "composition") %in% tabs))
  # figure payloads are kept out of the index and decoded on demand from "sf-<id>"
  expect_false(any(vapply(d$figures, function(f) any(c("spec", "by_pathway", "data") %in% names(f)), logical(1))))
  plotly_figs <- Filter(function(f) is.null(f$kind), d$figures)
  expect_gt(length(plotly_figs), 0L)
  spec <- report_blob_json(r$html, paste0("sf-", plotly_figs[[1L]]$id))$spec
  expect_true(is.list(spec) && !is.null(spec$data))      # an object, not a string
  expect_false(grepl("@@SPARKS_FIG", r$html, fixed = TRUE))
  # file list and run information are lazy too; the index keeps only their head
  expect_equal(d$files$n, length(report_blob_json(r$html, "sr-files")$rel))
  expect_false(is.null(report_blob_json(r$html, "sr-run")))
})

test_that("tables are column-oriented, rounded and capped", {
  skip_if_no_report_stack()
  dir <- demo_copy()
  out <- file.path(dir, "r.html")
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE, max_table_rows = 10L))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  d <- report_data(out)
  mk <- Filter(function(t) t$kind == "markers_all", d$tables)[[1L]]
  mk$data <- report_blob_json(html, paste0("sd-", mk$id))
  expect_lte(mk$n, 10L)
  expect_true(mk$truncated)
  expect_gt(mk$n_total, 10L)
  expect_true(all(c("gene", "cluster", "avg_log2FC", "p_val_adj") %in% unlist(mk$cols)))
  expect_length(mk$data$gene, mk$n)
  # a capped marker table keeps every cluster represented
  expect_length(unique(unlist(mk$data$cluster)), 3L)
})

test_that("a re-run of the report reflects interactive analyses", {
  skip_if_no_report_stack()
  skip_if_not_installed("targets")
  dir <- demo_copy()
  b <- sparks_read_results(dir)
  obj <- readRDS(b$objects$path[[1L]])
  sparks_interactive_submit(dir, sparks_spec("de", cells_a = colnames(obj)[obj$cell_type == "B cells"], label = "B vs rest"), b$objects$path[[1L]])
  sparks_interactive_run(dir, b$objects$path[[1L]])
  out <- file.path(dir, "r.html")
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE))
  d <- report_data(out)
  ex <- Filter(function(t) t$kind == "explorer", d$tables)
  expect_length(ex, 1L)
  expect_match(ex[[1L]]$label, "B vs rest")
  # the report indexes the file tree but never its own interactive store
  files <- report_blob_json(paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "sr-files")
  expect_false(any(grepl("_targets", unlist(files$rel))))
})

test_that("images are embedded within the budget and linked beyond it", {
  skip_if_no_report_stack()
  dir <- demo_copy()
  png_dir <- file.path(dir, "Demo", "QC")
  grDevices::png(file.path(png_dir, "VlnPlot_a.png"), width = 200, height = 200); graphics::plot(1); grDevices::dev.off()
  grDevices::png(file.path(png_dir, "VlnPlot_b.png"), width = 200, height = 200); graphics::plot(2); grDevices::dev.off()
  out <- file.path(dir, "r.html")
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  imgs <- report_data(out)$images
  expect_length(imgs, 2L)
  expect_true(all(vapply(imgs, function(i) isTRUE(i$embedded), logical(1))))
  expect_true(all(vapply(imgs, function(i) startsWith(
    report_blob(html, paste0("si-", i$id), "text/plain"), "data:image/png;base64,"), logical(1))))
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE, embed_images = FALSE))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  imgs <- report_data(out)$images
  expect_false(any(vapply(imgs, function(i) isTRUE(i$embedded), logical(1))))
  expect_false(grepl('id="si-', html, fixed = TRUE))
  expect_setequal(vapply(imgs, function(i) i$rel, character(1)),
                  c("Demo/QC/VlnPlot_a.png", "Demo/QC/VlnPlot_b.png"))
})

test_that("JSON stays inert inside the script element", {
  json <- .json(list(a = "</script><!-- x"))
  expect_false(grepl("</script", json, fixed = TRUE))
  expect_false(grepl("<!--", json, fixed = TRUE))
})

test_that("sparks_report needs its optional packages and says so", {
  testthat::local_mocked_bindings(.report_missing_packages = function() c("plotly", "jsonlite"))
  expect_error(sparks_report(tempdir()), "plotly, jsonlite")
})

test_that("the pipeline-level report falls back to the static page without the interactive stack", {
  skip_if_not_installed("htmltools")
  skip_if_not_installed("base64enc")
  dir <- tempfile("fallback_"); dir.create(dir)
  writeLines("a\tb\n1\t2", file.path(dir, "t.txt"))
  testthat::local_mocked_bindings(.report_missing_packages = function() "plotly")
  out <- file.path(dir, "SPARKS_all_results.html")
  res <- suppressMessages(.write_unified_report(dir, output_file = out))
  expect_true(file.exists(res))
  expect_false(grepl("sparks-data", paste(readLines(res, warn = FALSE), collapse = "")))
})

test_that("generate_all_results_report now writes the unified report", {
  skip_if_no_report_stack()
  dir <- demo_copy()
  out <- suppressMessages(generate_all_results_report(dir))
  expect_equal(basename(out), "SPARKS_all_results.html")
  expect_match(paste(readLines(out, warn = FALSE), collapse = ""), "sparks-data")
})

test_that("an empty results directory still yields a (mostly empty) report", {
  skip_if_no_report_stack()
  dir <- tempfile("empty_"); dir.create(dir)
  out <- file.path(dir, "r.html")
  suppressMessages(sparks_report(dir, output_file = out, quiet = TRUE))
  d <- report_data(out)
  expect_length(d$datasets, 0L)
  expect_length(d$tables, 0L)
})

test_that("the report: section of config_used.yaml sets report options; bad values are ignored", {
  skip_if_not_installed("yaml")
  dir <- tempfile("cfg_"); dir.create(dir)
  expect_equal(.report_options(dir), list())            # no config at all
  yaml::write_yaml(list(report = list(max_cells = 5000, max_genes = "many", embed_images = FALSE,
                                      max_table_rows = -1, image_budget_mb = 10, title = "My run",
                                      typo_key = 1)),
                   file.path(dir, "config_used.yaml"))
  opt <- .report_options(dir)
  expect_equal(opt, list(max_cells = 5000L, image_budget_mb = 10, embed_images = FALSE, title = "My run"))
  yaml::write_yaml(list(report = list(identity_presets = FALSE,
                                      identity_groups = list(Myeloid = c("macroph", "monocyt")))),
                   file.path(dir, "config_used.yaml"))
  opt <- .report_options(dir)
  expect_false(opt$identity_presets)
  expect_equal(unlist(opt$identity_groups$Myeloid), c("macroph", "monocyt"))
  yaml::write_yaml(list(report = NULL, other = 1), file.path(dir, "config_used.yaml"))
  expect_equal(.report_options(dir), list())
  writeLines("{ not: [yaml", file.path(dir, "config_used.yaml"))
  expect_equal(.report_options(dir), list())
})

test_that("identity groups: presets, user groups override, bad entries are dropped", {
  g <- .identity_groups()
  expect_true(all(c("Immune cells", "Endothelial", "Fibroblasts / stromal", "Epithelial") %in% names(g)))
  expect_length(.identity_groups(presets = FALSE), 0L)
  u <- .identity_groups(list("Immune cells" = "^only$", "Myeloid" = c("macroph", "monocyt"),
                             "empty" = character(0), "na" = NA_character_))
  expect_equal(as.character(u[["Immune cells"]]), "^only$")
  expect_equal(as.character(u$Myeloid), c("macroph", "monocyt"))
  expect_false(any(c("empty", "na") %in% names(u)))
  # presets recognise typical SingleR / cell_type labels (JS regex semantics, case-insensitive)
  hit <- function(group, x) any(vapply(g[[group]], function(p) grepl(p, x, ignore.case = TRUE, perl = TRUE), NA))
  for (x in c("T_cells", "B-cells", "NK_cell", "Monocytes", "Macrophages", "DC", "CD8+ T cells", "Plasma cells"))
    expect_true(hit("Immune cells", x), info = x)
  for (x in c("Fibroblasts", "Epithelial_cells", "Hepatocytes", "Tissue_stem_cells", "Smooth_muscle"))
    expect_false(hit("Immune cells", x), info = x)
  expect_true(hit("Endothelial", "Endothelial_cells"))
  expect_true(hit("Fibroblasts / stromal", "Fibroblasts"))
})

test_that("the identity groups reach the report, and the filter is off by default", {
  r <- build_demo_report()
  d <- report_data(r$path)
  expect_true("Immune cells" %in% names(d$identity_groups))
  js <- paste(.SPARKS_REPORT_JS, collapse = "\n")
  expect_match(js, "active: false", fixed = TRUE)   # filter state starts inactive
  expect_match(js, "function idGroupPass", fixed = TRUE)   # DE tables follow the filter
})

test_that("the pipeline-level report honours the configured options", {
  skip_if_no_report_stack()
  skip_if_not_installed("yaml")
  dir <- demo_copy()
  yaml::write_yaml(list(report = list(max_cells = 100, title = "Configured title")),
                   file.path(dir, "config_used.yaml"))
  out <- suppressMessages(.write_unified_report(dir))
  d <- report_data(out)
  expect_equal(d$meta$title, "Configured title")
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ds <- report_blob_json(html, paste0("sd-", d$datasets[[1L]]$id))
  expect_lte(length(ds$cells), 100L)
  expect_equal(d$datasets[[1L]]$n_total, 240)
})
