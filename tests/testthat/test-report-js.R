# The report's JavaScript and CSS live in R/report_assets.R (.SPARKS_REPORT_JS / _CSS)
# and are inlined into every report.

report_js_text <- function() paste(.SPARKS_REPORT_JS, collapse = "\n")

test_that("the report's JavaScript parses", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node is not available")
  js <- tempfile(fileext = ".js")
  writeLines(report_js_text(), js)
  # `node --check` is a syntax check only: it never runs the script.
  out <- suppressWarnings(system2(node, c("--check", shQuote(js)), stdout = TRUE, stderr = TRUE))
  expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
})

test_that("the report's CSS and JS are bundled in the package", {
  expect_true(nzchar(report_js_text()))
  expect_true(nzchar(.SPARKS_REPORT_CSS))
  # the raw-string delimiter must not occur inside either asset
  expect_false(grepl(")---\"", report_js_text(), fixed = TRUE))
  expect_false(grepl(")---\"", .SPARKS_REPORT_CSS, fixed = TRUE))
})

test_that("the JS only references data fields the R side writes", {
  js <- report_js_text()
  # top-level DATA.* members used by the client
  used <- unique(sub("^DATA\\.", "", regmatches(js, gregexpr("DATA\\.[a-z_]+", js))[[1L]]))
  written <- c("meta", "theme_map", "kind_labels", "summary", "settings", "qc", "notes",
               "datasets", "tables", "figures", "images", "files", "run", "theme", "identity_groups")
  expect_true(all(used %in% written), info = paste(setdiff(used, written), collapse = ", "))
})

test_that("every lazily decoded block the JS asks for is one the R side writes", {
  js <- report_js_text()
  prefixes <- unique(regmatches(js, gregexpr("'s[a-z]-", js))[[1L]])
  expect_setequal(prefixes, c("'sd-", "'sf-", "'sr-", "'si-"))
})

test_that("plots are drawn lazily (only once near the viewport)", {
  js <- report_js_text()
  expect_match(js, "function whenVisible", fixed = TRUE)
  expect_match(js, "IntersectionObserver", fixed = TRUE)
  # the plotting entry point defers through whenVisible()
  expect_match(js, "whenVisible(div, div._render)", fixed = TRUE)
})
