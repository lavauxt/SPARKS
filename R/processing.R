#' Detect the quantification format of a sample folder
#'
#' Looks for the on-disk layout of each supported format, in order:
#' AnnData (.h5ad) > Alevin > alevin-fry > Cell Ranger MEX > Cell Ranger HDF5 >
#' STARsolo > a bare MatrixMarket triplet.
#' @param sample_dir Character. Path to one sample's folder.
#' @return Character format code, or NA if nothing recognizable was found.
#' @keywords internal
.detect_quant_format <- function(sample_dir) {
  if (length(list.files(sample_dir, pattern = "\\.h5ad$", full.names = TRUE)) > 0L) {
    return("h5ad")
  }
  if (file.exists(file.path(sample_dir, "alevin", "quants_mat.gz"))) {
    return("alevin")
  }
  if (!is.null(.find_alevin_fry_matrix(sample_dir))) {
    return("alevin_fry")
  }
  if (dir.exists(file.path(sample_dir, "outs", "filtered_feature_bc_matrix"))) {
    return("10x")
  }
  if (length(list.files(file.path(sample_dir, "outs"), pattern = "\\.h5$", full.names = TRUE)) > 0L ||
      length(list.files(sample_dir, pattern = "\\.h5$", full.names = TRUE)) > 0L) {
    return("10x_h5")
  }
  if (dir.exists(file.path(sample_dir, "Solo.out"))) {
    return("starsolo")
  }
  if (any(file.exists(file.path(sample_dir, c("matrix.mtx", "matrix.mtx.gz"))))) {
    return("mtx")
  }
  NA_character_
}

#' Locate the quants_mat.mtx written by alevin-fry
#'
#' \code{alevin-fry quant} writes \code{quants_mat.mtx} (cells x features),
#' \code{quants_mat_rows.txt} (barcodes) and \code{quants_mat_cols.txt}
#' (features) into its output directory, under an \code{alevin/} sub-folder in
#' recent versions. The salmon R package's per-sample layout is
#' \code{<sample>/quant/alevin/}; the other candidates cover the same files copied
#' or moved up one or two levels.
#' @param sample_dir Character. Path to one sample's folder.
#' @return Path to quants_mat.mtx, or NULL.
#' @keywords internal
.find_alevin_fry_matrix <- function(sample_dir) {
  cands <- c(file.path(sample_dir, "quant", "alevin", "quants_mat.mtx"),
             file.path(sample_dir, "alevin", "quants_mat.mtx"),
             file.path(sample_dir, "quant", "quants_mat.mtx"),
             file.path(sample_dir, "quants_mat.mtx"))
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[[1L]] else NULL
}

#' Locate the Ensembl ID -> gene symbol table written by the salmon package
#'
#' alevin-fry matrices are keyed by Ensembl gene ID. The salmon package writes
#' \code{gene_annotation.tsv} (GENEID, GENENAME, GENEBIOTYPE) next to the
#' single-cell results (see \code{salmon::ensdb_gene_table()}). An explicit
#' \code{input$gene_annotation} wins; otherwise the sample folder, the data
#' directory and its parent are searched.
#' @keywords internal
.find_gene_annotation <- function(sample_dir, data_path, cfg = NULL) {
  explicit <- cfg$input$gene_annotation
  if (is.character(explicit) && length(explicit) == 1L && nzchar(explicit)) {
    if (!file.exists(explicit)) {
      stop("input$gene_annotation not found: ", explicit, call. = FALSE)
    }
    return(explicit)
  }
  cands <- c(file.path(sample_dir, "gene_annotation.tsv"),
             file.path(data_path, "gene_annotation.tsv"),
             file.path(dirname(data_path), "gene_annotation.tsv"))
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[[1L]] else NA_character_
}

#' Read the count matrix written by alevin-fry (piscem + alevin-fry)
#'
#' Reads \code{quants_mat.mtx} with its \code{_rows.txt} / \code{_cols.txt},
#' returns genes x cells, collapses the spliced / unspliced / ambiguous (USA)
#' features produced by a splici reference to one row per gene, and renames the
#' Ensembl IDs to gene symbols with the table from \code{.find_gene_annotation()}.
#' @param sample_dir Character. Path to one sample's folder.
#' @param data_path Character. Root data directory.
#' @param cfg Named list or NULL. Uses \code{input$alevin_fry_usa}:
#'   "scRNA" (default, spliced + ambiguous), "snRNA" (spliced + unspliced +
#'   ambiguous) or "spliced" (spliced only). Ignored when the matrix is not USA.
#' @return Sparse matrix, genes x cells.
#' @keywords internal
.load_alevin_fry <- function(sample_dir, data_path, cfg = NULL) {
  f <- .find_alevin_fry_matrix(sample_dir)
  if (is.null(f)) stop("quants_mat.mtx not found under ", sample_dir, call. = FALSE)
  base <- sub("\\.mtx$", "", f)
  rows_f <- paste0(base, "_rows.txt")
  cols_f <- paste0(base, "_cols.txt")
  if (!file.exists(rows_f) || !file.exists(cols_f)) {
    stop("Missing ", basename(rows_f), " / ", basename(cols_f), " next to ", f, call. = FALSE)
  }

  m <- Matrix::readMM(f)                       # alevin-fry writes cells x features
  barcodes <- readLines(rows_f, warn = FALSE)
  features <- readLines(cols_f, warn = FALSE)
  if (length(barcodes) != nrow(m) || length(features) != ncol(m)) {
    stop("quants_mat dimensions do not match its rows/cols files in ", dirname(f), call. = FALSE)
  }
  m <- methods::as(Matrix::t(m), "CsparseMatrix")  # features x cells
  dimnames(m) <- list(features, barcodes)

  # USA mode (3-column t2g): features are `gene`, `gene-U`, `gene-A`.
  usa <- cfg$input$alevin_fry_usa %||% "scRNA"
  if (!usa %in% c("scRNA", "snRNA", "spliced")) {
    stop("input$alevin_fry_usa must be one of scRNA, snRNA, spliced (got '", usa, "').",
         call. = FALSE)
  }
  is_u <- grepl("-U$", features)
  is_a <- grepl("-A$", features)
  if (any(is_u) && sum(is_u) == sum(is_a)) {
    s_idx <- which(!is_u & !is_a)
    genes <- features[s_idx]
    iu <- match(paste0(genes, "-U"), features)
    ia <- match(paste0(genes, "-A"), features)
    if (anyNA(iu) || anyNA(ia)) {
      stop("Unspliced/ambiguous features do not pair up with the spliced ones in ",
           basename(cols_f), call. = FALSE)
    }
    out <- m[s_idx, , drop = FALSE]
    if (usa %in% c("scRNA", "snRNA")) {
      a <- m[ia, , drop = FALSE]
      rownames(a) <- genes
      out <- out + a
    }
    if (identical(usa, "snRNA")) {
      u <- m[iu, , drop = FALSE]
      rownames(u) <- genes
      out <- out + u
    }
    message("      -> USA matrix collapsed to ", length(genes), " genes (", usa, ")")
    m <- out
  }

  # Ensembl ID -> symbol
  ids <- sub("\\.[0-9]+$", "", rownames(m))
  ann_f <- .find_gene_annotation(sample_dir, data_path, cfg)
  if (is.na(ann_f)) {
    if (any(grepl("^ENS[A-Z]*G[0-9]+$", ids))) {
      stop("alevin-fry features are Ensembl IDs but no gene_annotation.tsv was found.\n",
           "  Copy <results>/alevin/gene_annotation.tsv (written by salmon::alevin()) into '",
           data_path, "', or set input$gene_annotation. To create it:\n",
           "  salmon::ensdb_gene_table(\"EnsDb.Mmusculus.v110\", \"gene_annotation.tsv\")",
           call. = FALSE)
    }
  } else {
    ann <- utils::read.delim(ann_f, stringsAsFactors = FALSE, check.names = FALSE, quote = "")
    if (!all(c("GENEID", "GENENAME") %in% colnames(ann))) {
      stop(ann_f, " needs GENEID and GENENAME columns.", call. = FALSE)
    }
    sym <- ann$GENENAME[match(ids, sub("\\.[0-9]+$", "", ann$GENEID))]
    miss <- is.na(sym) | !nzchar(sym)
    if (all(miss)) {
      warning("No feature of ", basename(dirname(f)), " matched GENEID in ", ann_f,
              "; keeping the original feature names.", call. = FALSE)
    } else {
      message("      -> gene symbols from ", basename(ann_f), " (", sum(miss),
              " of ", length(sym), " IDs without symbol kept as IDs)")
      sym[miss] <- ids[miss]
      rownames(m) <- sym
    }
  }
  m
}

#' Read raw counts from an AnnData .h5ad file
#'
#' Tries \code{anndataR} first (pure R, no Python needed); falls back to
#' \code{zellkonverter} (Bioconductor, uses a managed Python env) if that
#' isn't installed. AnnData stores raw (pre-normalisation) counts in
#' different places depending on the pipeline that wrote the file, so
#' \code{raw_slot} controls where to look.
#' @param path Character. Path to the .h5ad file.
#' @param raw_slot Character. "auto" tries layers$counts, then raw.X, then X,
#'   in that order; or force one of "layers:counts", "raw", "X" explicitly.
#' @return Sparse matrix, genes x cells.
#' @keywords internal
.load_h5ad_counts <- function(path, raw_slot = "auto") {
  if (requireNamespace("anndataR", quietly = TRUE)) {
    adata <- anndataR::read_h5ad(path)
    search_order <- if (identical(raw_slot, "auto")) c("layers:counts", "raw", "X") else raw_slot
    mat <- NULL
    used <- NULL
    for (src in search_order) {
      mat <- switch(src,
        "layers:counts" = if (!is.null(adata$layers) && "counts" %in% names(adata$layers))
                             adata$layers[["counts"]] else NULL,
        "raw"           = if (!is.null(adata$raw)) adata$raw$X else NULL,
        "X"             = adata$X,
        NULL
      )
      if (!is.null(mat)) { used <- src; break }
    }
    if (is.null(mat)) {
      stop("Could not find a counts matrix in ", path,
           " (checked layers$counts, raw.X, X). Set input$h5ad_raw_slot explicitly.")
    }
    message("      -> using AnnData slot '", used, "' as raw counts")

    # AnnData is cells x genes (obs x var); Seurat wants genes x cells.
    mat <- Matrix::t(methods::as(mat, "CsparseMatrix"))
    rownames(mat) <- adata$var_names
    colnames(mat) <- adata$obs_names
    return(mat)
  }

  if (requireNamespace("zellkonverter", quietly = TRUE)) {
    sce <- zellkonverter::readH5AD(path)
    assay_name <- if (identical(raw_slot, "auto")) {
      an <- SummarizedExperiment::assayNames(sce)
      if ("counts" %in% an) "counts" else an[1L]
    } else raw_slot
    message("      -> using zellkonverter assay '", assay_name, "' as raw counts")
    return(methods::as(SummarizedExperiment::assay(sce, assay_name), "CsparseMatrix"))
  }

  stop(
    "Reading .h5ad files requires either the 'anndataR' or 'zellkonverter' package.\n",
    "  Install one of:\n",
    "    remotes::install_github('scverse/anndataR')\n",
    "    BiocManager::install('zellkonverter')"
  )
}

#' Read a generic MatrixMarket triplet that doesn't follow 10x file naming
#' @keywords internal
.load_generic_mtx <- function(sample_dir, matrix_file = "matrix.mtx",
                               barcodes_file = "barcodes.tsv",
                               features_file = "features.tsv") {
  .find <- function(name) {
    hits <- file.path(sample_dir, c(name, paste0(name, ".gz")))
    hits <- hits[file.exists(hits)]
    if (length(hits) == 0L) stop("Could not find ", name, " (or .gz) in ", sample_dir)
    hits[[1L]]
  }
  mtx      <- methods::as(Matrix::readMM(.find(matrix_file)), "CsparseMatrix")
  barcodes <- readLines(.find(barcodes_file))
  features <- utils::read.delim(.find(features_file), header = FALSE, stringsAsFactors = FALSE)

  if (nrow(mtx) == length(barcodes) && ncol(mtx) == nrow(features)) {
    mtx <- Matrix::t(mtx)  # was written cells x genes; transpose to genes x cells
  }
  rownames(mtx) <- features[[1L]]
  colnames(mtx) <- barcodes
  mtx
}

#' Warn if a "raw counts" matrix looks like it's actually already normalized
#' @keywords internal
.warn_if_noninteger_counts <- function(cnts, label = "") {
  vals <- if (methods::is(cnts, "sparseMatrix")) cnts@x else as.numeric(as.matrix(cnts))
  if (length(vals) == 0L) return(invisible(NULL))
  samp <- vals[sample.int(length(vals), size = min(length(vals), 20000L))]
  frac <- mean(abs(samp - round(samp)) > 1e-6)
  if (frac > 0.01) {
    warning(sprintf(
      "%s: %.1f%% of a sample of matrix values are non-integer. This usually means the matrix is already normalised/log-transformed rather than raw counts -- double check input$h5ad_raw_slot (for AnnData input) or the detected format.",
      label, 100 * frac))
  }
  invisible(NULL)
}

#' Export a raw count matrix as a standard, tool-agnostic scRNA-seq matrix
#'
#' Regardless of whether the sample was loaded from Alevin, Cell Ranger,
#' STARsolo, AnnData, or a generic MTX triplet, this writes a canonical
#' 10x-style artifact (readable by \code{Seurat::Read10X()}, Scanpy's
#' \code{read_10x_mtx()}, etc.) so every run has a portable raw-counts
#' snapshot, independent of the input format.
#' @param cnts Matrix or sparse Matrix, genes x cells.
#' @param out_dir Character. Directory to write into.
#' @param format Character. "mtx" (MatrixMarket triplet, default) or "h5"
#'   (10x-style HDF5). Both need the Bioconductor 'DropletUtils' package.
#' @return Invisible out_dir, or NULL if DropletUtils isn't installed.
#' @export
export_raw_matrix <- function(cnts, out_dir, format = "mtx") {
  if (!is.character(format) || length(format) != 1L || is.na(format) ||
      !format %in% c("mtx", "h5")) {
    stop("`format` must be either 'mtx' or 'h5'.", call. = FALSE)
  }

  if (!requireNamespace("DropletUtils", quietly = TRUE)) {
    message("   [SKIP] export_raw_matrix: 'DropletUtils' not installed. ",
            "Install with: BiocManager::install('DropletUtils')")
    return(invisible(NULL))
  }
  make_dir(out_dir)
  cnts <- methods::as(cnts, "CsparseMatrix")

  # write10xCounts() needs a *directory* for the MTX triplet but a *file* path
  # for HDF5. Passing the (already created) directory with type = "HDF5" made it
  # delete the directory and leave an extension-less file named after the
  # sample in its place, instead of <out_dir>/raw_feature_bc_matrix.h5.
  is_h5    <- identical(format, "h5")
  out_path <- if (is_h5) file.path(out_dir, "raw_feature_bc_matrix.h5") else out_dir

  ok <- safe_run({
    DropletUtils::write10xCounts(
      path        = out_path,
      x           = cnts,
      barcodes    = colnames(cnts),
      gene.id     = rownames(cnts),
      gene.symbol = rownames(cnts),
      type        = if (is_h5) "HDF5" else "sparse",
      version     = "3",
      overwrite   = TRUE
    )
    TRUE
  }, label = paste0("export_raw_matrix -> ", out_dir), fallback = FALSE)

  if (isTRUE(ok)) {
    message("   Raw matrix (", nrow(cnts), " genes x ", ncol(cnts),
            " cells) saved to: ", out_path, " [", format, "]")
  }
  invisible(out_dir)
}

#' Read a Cell Ranger HDF5 10x matrix, robust to extra/empty HDF5 groups
#'
#' Seurat v5's Read10X_h5() silently picks one HDF5 group and errors if it does
#' not contain a full 10x matrix. Files that have been round-tripped through
#' other tools can carry extra empty groups (e.g. /Control alongside /matrix),
#' which makes that reader fail. This helper inspects the file, picks the group
#' that actually contains data/indices/indptr/shape/barcodes/features, and
#' reads it. Works with any Seurat version (v4 or v5) because it never calls
#' Seurat's own HDF5 reader.
#'
#' 10x layout (per the 10x h5 spec): `shape = [n_features, n_barcodes]`.
#' `indptr` has length n_barcodes + 1 and holds column (barcode) pointers;
#' `indices` holds row (feature) indices. `sparseMatrix(i = indices + 1,
#' p = indptr, dims = shape)` therefore builds a features x barcodes matrix
#' directly -- no transpose needed.
#' @keywords internal
.read_10x_h5_flexible <- function(path, use_type = "RNA") {
  if (!requireNamespace("hdf5r", quietly = TRUE)) {
    stop("Reading Cell Ranger HDF5 files requires package 'hdf5r'. ",
         "Install it with install.packages('hdf5r').", call. = FALSE)
  }

  h5 <- hdf5r::H5File$new(path, mode = "r")
  on.exit({
    tryCatch({
      if (is.function(h5$close_all)) h5$close_all() else h5$close()
    }, error = function(e) NULL)
  }, add = TRUE)

  root   <- h5$ls()
  groups <- root$name[root$obj_type == "H5I_GROUP"]

  required <- c("data", "indices", "indptr", "shape", "barcodes", "features")
  valid <- character()
  for (g in groups) {
    kids <- tryCatch(h5[[g]]$ls()$name, error = function(e) character())
    if (all(required %in% kids)) valid <- c(valid, g)
  }

  if (length(valid) == 0L) {
    stop("No HDF5 group in '", basename(path),
         "' contains a complete 10x matrix (need ",
         paste(required, collapse = ", "), "). Groups found: ",
         if (length(groups)) paste(groups, collapse = ", ") else "<none>",
         call. = FALSE)
  }
  if (length(valid) > 1L) {
    message("   [WARN] Multiple 10x matrix groups in '", basename(path),
            "' (", paste(valid, collapse = ", "),
            "); using '", valid[[1L]], "'")
  }
  group <- valid[[1L]]
  message("   [INFO] Reading HDF5 matrix group '/", group, "'")

  grp <- h5[[group]]

  # `[[` on an hdf5r group returns either an H5D/H5Group handle (with $read),
  # or -- for compound datasets like `features` -- a value already read into
  # a data.frame/matrix by hdf5r. Handle both.
  read_obj <- function(name) {
    obj <- grp[[name]]
    if (is.null(obj)) {
      stop("HDF5 dataset '", name, "' not found under '", group, "'",
           call. = FALSE)
    }
    if (is.function(obj$read)) {
      val <- obj$read()
      tryCatch(obj$close(), error = function(e) NULL)
      return(val)
    }
    obj
  }

  data     <- as.numeric(read_obj("data"))
  indices  <- as.integer(read_obj("indices"))
  indptr   <- as.integer(read_obj("indptr"))
  shape    <- as.integer(read_obj("shape"))
  barcodes <- as.character(read_obj("barcodes"))
  features <- read_obj("features")

  # 10x 'features' can arrive as:
  #   * matrix / data.frame with columns [id, name/symbol, type]  (typical)
  #   * an H5Group with id / name / feature_type sub-datasets     (rare)
  #   * a 1-D vector of feature names                            (very rare)
  feature_symbols <- NULL
  feature_types   <- NULL

  if (is.matrix(features) || is.data.frame(features)) {
    features <- as.data.frame(features, stringsAsFactors = FALSE)
    feature_symbols <- as.character(features[[2L]])
    feature_types   <- if (ncol(features) >= 3L) as.character(features[[3L]]) else
      rep("Gene Expression", length(feature_symbols))
  } else if (is.function(features$ls)) {
    kids <- features$ls()$name
    grab <- function(k) {
      if (!k %in% kids) return(NULL)
      sub <- features[[k]]
      v <- if (is.function(sub$read)) sub$read() else sub
      tryCatch(sub$close(), error = function(e) NULL)
      as.character(v)
    }
    feature_symbols <- grab("name") %||% grab("id")
    feature_types   <- grab("feature_type") %||% rep("Gene Expression",
                                                     length(feature_symbols))
    tryCatch(features$close(), error = function(e) NULL)
  } else {
    feature_symbols <- as.character(features)
    feature_types   <- rep("Gene Expression", length(feature_symbols))
  }

  # 10x HDF5 layout: shape = [n_features, n_barcodes]. Column-major CSC with
  # indptr = column (barcode) pointers, indices = row (feature) indices.
  # sparseMatrix() with these dims gives a features x barcodes matrix --
  # exactly what Seurat wants. No transpose.
  mat <- Matrix::sparseMatrix(
    i    = indices + 1L,
    p    = indptr,
    x    = data,
    dims = shape
  )
  rownames(mat) <- feature_symbols
  colnames(mat) <- barcodes

  if (!is.null(use_type)) {
    wanted <- switch(use_type,
      RNA = "Gene Expression",
      ADT = "Antibody Capture",
      HTO = "Multiplexing Capture",
      use_type)
    keep <- feature_types == wanted
    if (any(keep)) mat <- mat[keep, , drop = FALSE]
  }

  mat
}


#' Load count matrix from Alevin, Cell Ranger (MEX or HDF5), STARsolo,
#' AnnData (.h5ad), or a generic MatrixMarket triplet
#' @param folder_id Character
#' @param data_path Character. Root data directory
#' @param format Character or NULL. "auto" (default when NULL) inspects the
#'   folder; or force one of "alevin", "alevin_fry", "10x", "10x_h5", "starsolo",
#'   "h5ad", "mtx".
#' @param cfg Named list or NULL. Full pipeline config, used for
#'   \code{input$format} / \code{input$starsolo_feature} / \code{input$h5ad_raw_slot}.
#' @return Raw count matrix (genes x cells), tagged with a "quant_format" attribute
#' @keywords internal
.load_counts <- function(folder_id, data_path, format = NULL, cfg = NULL) {
  sample_dir  <- file.path(data_path, folder_id)
  alevin_path <- file.path(sample_dir, "alevin", "quants_mat.gz")
  tenx_path   <- file.path(sample_dir, "outs", "filtered_feature_bc_matrix")

  format <- format %||% cfg$input$format %||% "auto"
  if (identical(format, "auto")) {
    format <- .detect_quant_format(sample_dir)
    if (is.na(format)) {
      stop("No valid input found in: ", sample_dir,
           "\n  Tried Alevin:      ", alevin_path,
           "\n  Tried alevin-fry:  ", file.path(sample_dir, "quant", "alevin", "quants_mat.mtx"),
           "\n  Tried Cell Ranger: ", tenx_path,
           "\n  Tried STARsolo:    ", file.path(sample_dir, "Solo.out"),
           "\n  Tried .h5ad / .h5 / bare matrix.mtx directly under: ", sample_dir,
           "\n  Set `input$format` in the config, or a `quant_format` column ",
           "in the sample table, to specify the format explicitly.")
    }
  }

  cnts <- switch(format,
    "alevin" = {
      message("   Input: Alevin  ", folder_id)
      tximport::tximport(files = alevin_path, type = "alevin")$counts
    },
    "alevin_fry" = {
      message("   Input: alevin-fry  ", folder_id)
      .load_alevin_fry(sample_dir, data_path, cfg)
    },
    "10x" = {
      message("   Input: Cell Ranger (MEX)  ", folder_id)
      Seurat::Read10X(data.dir = tenx_path)
    },
    "10x_h5" = {
      h5_candidates <- c(
        list.files(file.path(sample_dir, "outs"), pattern = "\\.h5$", full.names = TRUE),
        list.files(sample_dir, pattern = "\\.h5$", full.names = TRUE)
      )
      if (length(h5_candidates) == 0L) stop("No .h5 file found for ", folder_id, " in ", sample_dir)
      message("   Input: Cell Ranger (HDF5)  ", folder_id, " <- ", basename(h5_candidates[1L]))
      .read_10x_h5_flexible(h5_candidates[1L])
    },
    "starsolo" = {
      feature    <- cfg$input$starsolo_feature %||% "Gene"
      candidates <- file.path(sample_dir, "Solo.out", feature, c("filtered", "raw"))
      d          <- candidates[dir.exists(candidates)]
      if (length(d) == 0L) stop("No Solo.out/", feature, "/{filtered,raw} found for ", folder_id)
      message("   Input: STARsolo (", feature, ")  ", folder_id, " <- ", d[1L])
      Seurat::Read10X(data.dir = d[1L], gene.column = 2L)
    },
    "h5ad" = {
      h5ad_files <- list.files(sample_dir, pattern = "\\.h5ad$", full.names = TRUE)
      if (length(h5ad_files) == 0L) stop("No .h5ad file found for ", folder_id, " in ", sample_dir)
      message("   Input: AnnData (.h5ad)  ", folder_id, " <- ", basename(h5ad_files[1L]))
      .load_h5ad_counts(h5ad_files[1L], raw_slot = cfg$input$h5ad_raw_slot %||% "auto")
    },
    "mtx" = {
      message("   Input: generic MatrixMarket triplet  ", folder_id)
      .load_generic_mtx(sample_dir)
    },
    stop("Unknown quant_format '", format, "' for sample '", folder_id,
         "'. Supported: auto, alevin, alevin_fry, 10x, 10x_h5, starsolo, h5ad, mtx.")
  )

  if (is.list(cnts)) cnts <- cnts[["Gene Expression"]] %||% cnts[[1L]]
  attr(cnts, "quant_format") <- format
  cnts
}

#' Process a single sample: load, filter, doublet removal
#' @param folder_id Character
#' @param protocol Character. Condition label (e.g. "WT")
#' @param file_prefix Character
#' @param qc_dir Character
#' @param data_path Character
#' @param gene_removal_pattern Character regex
#' @param mt_pattern Character regex
#' @param genes_to_remove Character vector
#' @param min_features Integer. Cells need more than this many detected genes
#' @param max_features Integer. Cells need fewer than this many detected genes
#'   (config default 6000 when \code{qc$max_features} is not set)
#' @param max_counts Integer
#' @param max_mt_percent Numeric
#' @param min_cells Integer
#' @param cfg Named list. Full pipeline config
#' @param raw_matrix_dir Character or NULL. If given and
#'   \code{cfg$input$save_raw_matrix} is TRUE, the as-loaded (pre-QC) counts
#'   matrix is exported here in standard 10x-style format via
#'   \code{export_raw_matrix()}.
#' @param quant_format Character or NULL. Per-sample override for the input
#'   format (see \code{.load_counts()}); NULL defers to \code{cfg$input$format}.
#' @return Seurat object or NULL
#' @export
process_single_sample <- function(folder_id, protocol, file_prefix, qc_dir,
                                  data_path, gene_removal_pattern, mt_pattern,
                                  genes_to_remove, min_features, max_features,
                                  max_counts, max_mt_percent, min_cells, cfg,
                                  raw_matrix_dir = NULL, quant_format = NULL) {
  
  message("\n--- Processing Sample: ", file_prefix, " ---")
  make_dir(qc_dir)

  cnts <- safe_run(.load_counts(folder_id, data_path, format = quant_format, cfg = cfg),
                   label = paste0("load_counts: ", folder_id))
  
  if (is.null(cnts)) {
    message(" [!] Error: Could not load counts for ", folder_id)
    return(NULL)
  }

  # Duplicate feature names (the same gene symbol mapped from several Ensembl
  # IDs) are common in Cell Ranger feature tables and are hard-rejected by
  # Seurat::CreateSeuratObject() ("LogMap: Duplicate rownames not allowed").
  # Every downstream rownames-keyed operation also assumes uniqueness, so
  # disambiguate here -- before the raw export and object creation -- so both
  # artifacts end up consistent.
  if (anyDuplicated(rownames(cnts))) {
    n_dup <- sum(duplicated(rownames(cnts)))
    dup_examples <- utils::head(unique(rownames(cnts)[duplicated(rownames(cnts))]), 5L)
    message("   [INFO] ", n_dup, " duplicate feature name(s) ",
            "(e.g. ", paste(dup_examples, collapse = ", "), "); ",
            "making them unique with make.unique().")
    rownames(cnts) <- make.unique(rownames(cnts))
  }
  

  safe_run(.warn_if_noninteger_counts(cnts, folder_id), label = "integer-counts check")

  if (isTRUE(cfg$input$save_raw_matrix) && !is.null(raw_matrix_dir)) {
    export_raw_matrix(cnts, file.path(raw_matrix_dir, folder_id),
                       format = cfg$input$raw_matrix_format %||% "mtx")
  }

  message(" -> Creating Seurat object...")
  so <- Seurat::CreateSeuratObject(
    counts       = cnts,
    project      = file_prefix,
    min.cells    = min_cells,
    min.features = min_features
  )

  so$orig.ident      <- file_prefix
  so$condition       <- protocol
  so$quant_format    <- attr(cnts, "quant_format") %||% quant_format %||% "auto"
  
  so[["percent.mt"]] <- Seurat::PercentageFeatureSet(so, pattern = mt_pattern)

  message(" -> Generating pre-filtering QC plots...")
  generate_qc_plots(so, qc_dir, paste0("preFiltering_", file_prefix), cfg)

  save_cell_counts(so, paste0("before_filtering_", file_prefix), qc_dir)

  so <- subset(so,
    subset = nFeature_RNA > min_features &
             nFeature_RNA < max_features  &
             nCount_RNA   < max_counts   &
             percent.mt   < max_mt_percent)

  if (ncol(so) == 0L) {
    message("   [SKIP] No cells after QC filtering: ", file_prefix)
    return(NULL)
  }

  manual_list <- genes_to_remove %||% c()
  # An empty/NA pattern means "no pattern-based removal": grep("", x) matches
  # *every* gene and would wipe the whole matrix.
  pattern_hits <- if (length(gene_removal_pattern) == 1L &&
                      !is.na(gene_removal_pattern) && nzchar(gene_removal_pattern)) {
    rownames(so)[grep(gene_removal_pattern, rownames(so))]
  } else {
    character(0)
  }
  to_remove    <- unique(c(pattern_hits, manual_list))
  present_to_remove <- intersect(to_remove, rownames(so))
  
  if (length(present_to_remove) > 0) {
    genes_to_keep <- setdiff(rownames(so), present_to_remove)
    so <- subset(so, features = genes_to_keep)
    message(" -> Filtered ", length(present_to_remove), " genes (pattern + manual list) after QC.")
  }

  Seurat::DefaultAssay(so) <- "RNA"
  so <- SeuratObject::JoinLayers(so)

  n_before <- ncol(so)
  so <- safe_run({
    sce <- scDblFinder::scDblFinder(
      Seurat::as.SingleCellExperiment(so),  
      samples = "orig.ident"
    )
    so$scDblFinder.class <- sce$scDblFinder.class
    writeLines(
      utils::capture.output(print(table(so$scDblFinder.class))),
      file.path(qc_dir, paste0("DoubletStats_", file_prefix, ".txt"))
    )
    sub <- subset(so, subset = scDblFinder.class == "singlet")

    Seurat::DefaultAssay(sub) <- "RNA"
    sub <- SeuratObject::JoinLayers(sub)
    sub
  }, label = "scDblFinder", fallback = {
    so$scDblFinder.class <- "singlet"
    so
  })

  n_after <- ncol(so)
  writeLines(
    paste("Removed by scDblFinder:", n_before - n_after),
    file.path(qc_dir, paste0("Doublet_Removed_", file_prefix, ".txt"))
  )

  generate_qc_plots(so, qc_dir, paste0("postFiltering_", file_prefix), cfg)
  save_cell_counts(so,           paste0("after_filtering_", file_prefix), qc_dir)
  message("   Final cells count: ", ncol(so))
  so
}

#' SCTransform + PCA + Integration + UMAP + clustering (Seurat v5 Pro Version)
#' @param seurat_obj Seurat object
#' @param dims_pca Integer vector
#' @param resolution Numeric
#' @param npcs Integer
#' @param seed Non-negative integer. Seed used by stochastic Seurat steps.
#' @param vars_to_regress Character vector of metadata columns to regress
#' @param split_by Character. Metadata column to split layers for batch integration and Harmony grouping
#' @param prep_sct_findmarkers Logical. Run Seurat's \code{PrepSCTFindMarkers()}
#'   right after SCTransform so the SCT counts/data of all samples are on a common
#'   depth (needed for between-sample DE). It has to happen here: the Assay5
#'   conversion below discards the per-sample SCT models it needs. No-op with a
#'   single sample.
#' @param run_tsne Logical. Also calculate a seeded t-SNE embedding.
#' @param tsne_perplexity Positive numeric. Requested t-SNE perplexity; capped
#'   based on the number of cells.
#' @return Processed Seurat object
#' @export
run_seurat_processing <- function(seurat_obj, 
                                  dims_pca = 1:20,
                                  resolution = 0.5,
                                  npcs       = 50L,
                                  vars_to_regress = "percent.mt",
                                  split_by   = "orig.ident",
                                  prep_sct_findmarkers = TRUE,
                                  seed       = 2861L,
                                  run_tsne = FALSE,
                                  tsne_perplexity = 30) {
  
  if (ncol(seurat_obj) < 10L) stop("Too few cells: ", ncol(seurat_obj))
  restore_rng <- .set_seed_preserving_state(seed)
  on.exit(restore_rng(), add = TRUE)
  seed <- as.integer(seed)

  Seurat::DefaultAssay(seurat_obj) <- "RNA"

  message("   [Integration] Splitting RNA assay by: ", split_by)
  seurat_obj[["RNA"]] <- split(seurat_obj[["RNA"]], f = seurat_obj@meta.data[[split_by]])

  message("   [SCTransform] Regressing variables: ", paste(vars_to_regress, collapse = ", "))
  seurat_obj <- Seurat::SCTransform(
    seurat_obj,
    assay           = "RNA",
    new.assay.name  = "SCT",
    vars.to.regress = vars_to_regress,
    vst.flavor      = "v2",
    seed.use        = seed,
    verbose         = FALSE
  )

  # SCTransform() returns an SCTAssay holding one SCT model per layer (here: per
  # sample). Cross-sample DE / average expression needs the corrected counts and
  # data re-expressed at a common sequencing depth, which PrepSCTFindMarkers()
  # computes *from those models*. The Assay5 coercion below drops them (Assay5
  # has no SCTModel.list) and FindMarkers() does no depth check on an Assay5, so
  # Prep has to run here -- afterwards it can no longer run at all.
  # (run_analysis_unit() used to skip it as "not required" on every run.)
  # No-op for a single model; a failure is reported but not fatal.
  prep_status <- if (!isTRUE(prep_sct_findmarkers)) "disabled" else "not_applicable"
  if (isTRUE(prep_sct_findmarkers) && inherits(seurat_obj[["SCT"]], "SCTAssay")) {
    message("   [SCTransform] Running PrepSCTFindMarkers (", length(levels(seurat_obj[["SCT"]])),
            " SCT model(s))...")
    prep_result <- tryCatch(
      list(object = Seurat::PrepSCTFindMarkers(
        seurat_obj, assay = "SCT", verbose = FALSE
      ), status = "succeeded"),
      error = function(e) {
        message("   [WARNING] PrepSCTFindMarkers failed: ", conditionMessage(e))
        list(object = seurat_obj, status = "failed")
      }
    )
    seurat_obj <- prep_result$object
    prep_status <- prep_result$status
  } else if (isTRUE(prep_sct_findmarkers)) {
    prep_status <- "not_applicable_no_sct_models"
    message("   [INFO] PrepSCTFindMarkers not applicable: SCT assay has no SCT models.")
  }
  seurat_obj@misc$sparks_prep_sct_findmarkers <- prep_status

  if (!inherits(seurat_obj[["SCT"]], "Assay5")) {
    seurat_obj[["SCT"]] <- methods::as(seurat_obj[["SCT"]], "Assay5")
  }

  Seurat::DefaultAssay(seurat_obj) <- "SCT"
  actual_npcs <- min(npcs, ncol(seurat_obj) - 1L)
  seurat_obj  <- Seurat::RunPCA(seurat_obj, npcs = actual_npcs,
                               seed.use = seed, verbose = FALSE)

  actual_dims <- dims_pca[dims_pca <= actual_npcs]
  if (length(actual_dims) < 2L) {
    message("   [WARNING] dims_pca exceeds available PCs : using 1:", actual_npcs)
    actual_dims <- seq_len(actual_npcs)
  }

  message("   [Integration] Rejoining layers before integration...")
  seurat_obj[["RNA"]] <- SeuratObject::JoinLayers(seurat_obj[["RNA"]])
  seurat_obj[["SCT"]] <- SeuratObject::JoinLayers(seurat_obj[["SCT"]])

  n_batches <- length(unique(stats::na.omit(as.character(seurat_obj@meta.data[[split_by]]))))
  if (n_batches >= 2L) {
    message("   [Integration] Running direct Harmony integration (", n_batches, " batches)...")
    if (!requireNamespace("harmony", quietly = TRUE)) {
      stop("The 'harmony' package is missing. Please run: install.packages('harmony')")
    }

    seurat_obj <- harmony::RunHarmony(
      object         = seurat_obj,
      group.by.vars  = split_by,
      reduction.use  = "pca",
      reduction.save = "integrated.dr",
      verbose        = FALSE
    )
    cluster_red <- "integrated.dr"
  } else {
    message("   [Integration] Single '", split_by, "' value: skipping Harmony, using PCA.")
    cluster_red <- "pca"
  }

  message("   [Clustering] Running UMAP and FindNeighbors on ", cluster_red, "...")
  seurat_obj <- Seurat::RunUMAP(seurat_obj, reduction = cluster_red,
                               dims = actual_dims, seed.use = seed,
                               verbose = FALSE)
  if (isTRUE(run_tsne)) {
    if (!requireNamespace("Rtsne", quietly = TRUE)) {
      message("   [SKIP t-SNE] Package 'Rtsne' is not installed.")
    } else {
      perplexity <- .effective_tsne_perplexity(ncol(seurat_obj), tsne_perplexity)
      if (is.null(perplexity)) {
        message("   [SKIP t-SNE] Too few cells for a valid perplexity.")
      } else {
        message("   [t-SNE] Running on ", cluster_red,
                " with perplexity ", signif(perplexity, 4), ".")
        seurat_obj <- safe_run(
          Seurat::RunTSNE(
            seurat_obj, reduction = cluster_red, dims = actual_dims,
            seed.use = seed, reduction.name = "tsne", reduction.key = "tSNE_",
            perplexity = perplexity
          ),
          label = "Seurat::RunTSNE",
          fallback = seurat_obj
        )
      }
    }
  }
  # FindNeighbors() has no seed argument in Seurat. It can use RNG for ANN
  # indexing, so keep it inside the seeded scope established above.
  seurat_obj <- Seurat::FindNeighbors(seurat_obj, reduction = cluster_red, dims = actual_dims, verbose = FALSE)
  seurat_obj <- Seurat::FindClusters(seurat_obj, resolution = resolution,
                                    random.seed = seed, verbose = FALSE)
  
  return(seurat_obj)
}

.effective_tsne_perplexity <- function(n_cells, requested) {
  if (!is.numeric(n_cells) || length(n_cells) != 1L ||
      !is.finite(n_cells) || n_cells < 4L ||
      !is.numeric(requested) || length(requested) != 1L ||
      !is.finite(requested) || requested <= 0) {
    return(NULL)
  }
  min(requested, (n_cells - 1) / 3 - .Machine$double.eps^0.5)
}

#' Assign cell-type labels using positive/negative marker gene rules
#'
#' Rules are applied in order; later rules overwrite earlier ones on the same cells.
#'
#' @param seurat_obj Seurat object
#' @param new_col_name Character. Metadata column to create
#' @param rules List of lists, each with:
#'   \itemize{
#'     \item \code{label}    Character. Label to assign
#'     \item \code{positive} Character vector. Genes that must be expressed
#'     \item \code{negative} Character vector. Genes that must NOT be expressed
#'   }
#' @param unassigned_label Character
#' @param threshold Numeric between 0 and 1. Min fraction of positive genes expressed to qualify
#' @return Seurat object with new metadata column
#' @export
label_cells_by_markers <- function(seurat_obj, new_col_name, rules,
                                    unassigned_label = "Unassigned",
                                    threshold = 0.1) {

  Seurat::DefaultAssay(seurat_obj) <- "SCT"
  expr   <- SeuratObject::LayerData(seurat_obj, assay = "SCT", layer = "data")
  labels <- rep(unassigned_label, ncol(seurat_obj))

  for (rule in rules) {
    lbl      <- rule$label
    pos_req  <- as.character(rule$positive %||% character())
    neg_req  <- as.character(rule$negative %||% character())
    pos_genes <- intersect(pos_req, rownames(expr))
    neg_genes <- intersect(neg_req, rownames(expr))
    if (length(pos_req) > 0L && length(pos_genes) == 0L) next
    if (length(pos_genes) > 0L) {
      pos_score <- Matrix::colMeans(expr[pos_genes, , drop = FALSE] > 0)
    } else {
      pos_score <- rep(1, ncol(seurat_obj))   
    }

    if (length(neg_genes) > 0L) {
      neg_fail <- Matrix::colMeans(expr[neg_genes, , drop = FALSE] > 0) >= threshold
    } else {
      neg_fail <- rep(FALSE, ncol(seurat_obj))
    }

    labels[pos_score >= threshold & !neg_fail] <- lbl
  }

  seurat_obj[[new_col_name]] <- labels
  message("   [label_cells] '", new_col_name, "' distribution:")
  print(table(seurat_obj@meta.data[[new_col_name]]))
  seurat_obj
}

#' Annotate cells with SingleR (primary + secondary references)
#' @param seurat_obj Seurat object
#' @param species_target species for celldex db
#' @param ref_celldex1 celldex reference object 1
#' @param ref_celldex2 celldex reference object 2
#' @param singler_cfg Named list from config
#' @param reference_loader Function mapping a celldex function name to its
#'   reference object. Primarily useful for testing/custom reference providers.
#' @return Seurat object with annotation columns added
#' @export
.safe_load_celldex_reference <- function(ref_name, loader = function(name) {
  do.call(getExportedValue("celldex", name), args = list())
}, refresh_loader = function(name) {
  if (!identical(name, "MouseRNAseqData")) {
    stop("No forced-refresh method is defined for '", name, "'.")
  }
  celldex::fetchReference(
    "mouse_rnaseq", "2024-02-26", overwrite = TRUE, realize.assays = TRUE
  )
}, legacy_loader = function(name) {
  if (!identical(name, "MouseRNAseqData")) {
    stop("No legacy method is defined for '", name, "'.")
  }
  celldex::MouseRNAseqData(legacy = TRUE, cell.ont = "none")
}) {
  loaded <- tryCatch(loader(ref_name), error = identity)
  if (!inherits(loaded, "error")) return(loaded)

  message("   [WARN SingleR reference] '", ref_name,
          "' could not be loaded: ", conditionMessage(loaded))
  if (!identical(ref_name, "MouseRNAseqData")) {
    message("   [SKIP SingleR reference] No automatic recovery is available for '",
            ref_name, "'.")
    return(NULL)
  }

  message("   [INFO SingleR reference] Refreshing the cached MouseRNAseqData reference.")
  refreshed <- tryCatch(refresh_loader(ref_name), error = identity)
  if (!inherits(refreshed, "error")) {
    message("   [INFO SingleR reference] MouseRNAseqData loaded after cache refresh.")
    return(refreshed)
  }
  message("   [WARN SingleR reference] Cache refresh failed: ",
          conditionMessage(refreshed))

  message("   [INFO SingleR reference] Trying the legacy ExperimentHub reference.")
  legacy <- tryCatch(legacy_loader(ref_name), error = identity)
  if (!inherits(legacy, "error")) {
    message("   [INFO SingleR reference] Loaded MouseRNAseqData from the legacy source.")
    return(legacy)
  }
  message("   [SKIP SingleR reference] Legacy fallback failed: ",
          conditionMessage(legacy))
  NULL
}

.load_singler_references <- function(ref_primary_name, ref_secondary_name,
                                    loader = function(name) {
                                      do.call(getExportedValue("celldex", name),
                                              args = list())
                                    }) {
  list(
    primary = .safe_load_celldex_reference(ref_primary_name, loader),
    secondary = .safe_load_celldex_reference(ref_secondary_name, loader)
  )
}

#' Annotate cells with configured SingleR references
#'
#' @param seurat_obj A processed Seurat object.
#' @param species_target Species name.
#' @param ref_celldex1 Primary celldex reference name.
#' @param ref_celldex2 Secondary celldex reference name.
#' @param singler_cfg SingleR configuration list.
#' @param reference_loader Optional function to load references.
#' @return Seurat object with annotation metadata.
#' @export
run_singler_annotation <- function(seurat_obj, species_target, ref_celldex1, ref_celldex2,
                                    singler_cfg, BPPARAM = NULL,
                                    reference_loader = function(name) {
                                      do.call(getExportedValue("celldex", name),
                                              args = list())
                                    }) {
  message("--- Starting SingleR annotation ---")   
  Seurat::DefaultAssay(seurat_obj) <- "SCT"
  sr_data <- Seurat::GetAssayData(seurat_obj, assay = "SCT", layer = "data")
  
  # Load each reference independently: a broken HDF5 cache for one celldex
  # reference must not prevent annotation with the other reference.
  references <- .load_singler_references(
    ref_celldex1, ref_celldex2, loader = reference_loader
  )
  ref_primary <- references$primary
  ref_secondary <- references$secondary

  unassigned <- singler_cfg$unassigned_label
  min_cells  <- singler_cfg$min_cells_per_group
  # BiocParallel back-end for SingleR (NULL = SingleR's own serial default).
  sr_extra <- if (is.null(BPPARAM)) list() else list(BPPARAM = BPPARAM)

  for (lt in singler_cfg$labels) {
    message("   SingleR: ", lt$name)

    sr1 <- if (!is.null(ref_primary)) safe_run(
      do.call(SingleR::SingleR, c(list(test = sr_data, ref = ref_primary,
                                       labels = ref_primary[[lt$ref_field]]), sr_extra)),
      label = paste0("SingleR primary (", lt$name, ")")
    ) else NULL
    sr2 <- if (!is.null(ref_secondary)) safe_run(
      do.call(SingleR::SingleR, c(list(test = sr_data, ref = ref_secondary,
                                       labels = ref_secondary[[lt$ref_field]]), sr_extra)),
      label = paste0("SingleR secondary (", lt$name, ")")
    ) else NULL

    if (is.null(sr1) && is.null(sr2)) {
      message("   [SKIP] SingleR failed for: ", lt$name)
      seurat_obj[[lt$name]] <- unassigned
      next
    }

    labels <- if (!is.null(sr1)) sr1$labels
              else                rep(NA_character_, ncol(seurat_obj))
    if (!is.null(sr2)) {
      na_idx         <- is.na(labels)
      labels[na_idx] <- sr2$labels[na_idx]
    }
    labels[is.na(labels)] <- unassigned
    seurat_obj[[lt$name]] <- labels

    counts  <- table(seurat_obj@meta.data[[lt$name]])
    valid   <- names(counts)[counts >= min_cells]
    low_idx <- !seurat_obj@meta.data[[lt$name]] %in% valid
    seurat_obj@meta.data[[lt$name]][low_idx] <- unassigned
    message("   [", lt$name, "] ", sum(low_idx), " cells reassigned to '",
            unassigned, "' (< ", min_cells, ")")
  }
  seurat_obj
}
