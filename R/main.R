#' Run the complete scRNA-seq pipeline
#' @param base_config_path Path to the template YAML
#' @param override_config_path Path to your custom override YAML
#' @param sample_metadata Data frame
#' @param processed_samples Optional list of cached sample objects or RDS paths,
#'   ordered to match sample_metadata. Used by the targets workflow.
#' @param render_reports Logical. Write the unified HTML report
#'   (\code{SPARKS_all_results.html}) at the end of the run.
#' @export
sparks <- function(base_config_path, override_config_path = NULL, sample_metadata = NULL,
                   processed_samples = NULL, render_reports = TRUE) {
  cfg <- load_pipeline_config(base_config_path, override_config_path)
  restore_rng <- .set_seed_preserving_state(cfg$processing$seed)
  on.exit(restore_rng(), add = TRUE)

  make_dir(cfg$pipeline$results_dir)
  layout <- .results_layout(cfg$pipeline$results_dir)
  # Record the exact configuration so the HTML report / explorer can show what produced the results.
  tryCatch(yaml::write_yaml(cfg, layout$config_used),
           error = function(e) message("   [INFO] Could not write config_used.yaml: ", conditionMessage(e)))
  run_log <- file(layout$pipeline_log, open = "wt")
  run_warnings <- character(0)
  sample_load_failures <- 0L
  log_condition <- function(type, condition) {
    writeLines(
      paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " [", type, "] ",
             conditionMessage(condition)),
      run_log
    )
    flush(run_log)
  }
  # Clean both the new and the legacy (root) warning file so nothing stale
  # from an earlier run is served alongside this one.
  unlink(c(layout$warnings, file.path(cfg$pipeline$results_dir, "warnings.txt")))
  on.exit({
    if (length(run_warnings) > 0L) {
      writeLines(unique(run_warnings), layout$warnings)
    }
    close(run_log)
  }, add = TRUE)

  withCallingHandlers({

  if (!requireNamespace("presto", quietly = TRUE)) {
    message("   [INFO] Optional package 'presto' not installed: Seurat's FindMarkers() / ",
            "FindAllMarkers() fall back to a much slower Wilcoxon test.",
            "\n          Install it with: devtools::install_github('immunogenomics/presto')")
  }

  if (isTRUE(cfg$parallel$enable)) {
    if (!requireNamespace("future", quietly = TRUE)) {
      stop("The 'future' package is required for parallelization. Please run: install.packages('future')")
    }

    par_set <- .parallel_settings(cfg$parallel)
    message("   [Parallelization] Setting up ", par_set$workers,
            " workers using strategy: ", par_set$strategy)

    previous_plan <- future::plan()
    previous_max_size <- getOption("future.globals.maxSize")
    on.exit({
      options(future.globals.maxSize = previous_max_size)
      future::plan(previous_plan)
    }, add = TRUE)

    on.exit({
      message("   [Parallelization] Restored previous future plan and global-size option.")
    }, add = TRUE)
    future::plan(strategy = par_set$strategy, workers = par_set$workers)
    options(future.globals.maxSize = cfg$parallel$max_size_gb * 1024^3)
  }

  if (is.null(sample_metadata)) {
    message("   [INFO] No sample_metadata argument provided. Loading from YAML config...")
    sample_metadata <- load_sample_table(cfg)
  } else {
    sample_metadata <- .validate_sample_table(sample_metadata)
  }

  if (!is.null(processed_samples) &&
      (!is.list(processed_samples) ||
       length(processed_samples) != nrow(sample_metadata))) {
    stop("processed_samples must have one item per sample_metadata row.",
         call. = FALSE)
  }
  if (is.null(processed_samples)) {
    sample_metadata <- .targets_sample_table(cfg, sample_metadata)
  }
  if (isTRUE(cfg$pipeline$independent_samples)) {
    message("   [INFO] pipeline$independent_samples = TRUE: every sample is analysed ",
            "on its own (no merging, no between-sample comparison).")
  }

  cfg$sample_metadata <- sample_metadata
  gsea_pathway_cache <- new.env(parent = emptyenv())
  escape_gene_set_cache <- new.env(parent = emptyenv())

  for (comp_group in unique(sample_metadata$comparison_group)) {
    message("\n##################################")
    message("  Comparison Group: ", comp_group)
    message("##################################\n")

    group_meta <- sample_metadata[sample_metadata$comparison_group == comp_group, ]
    dirs       <- .setup_group_dirs(cfg$pipeline$results_dir, comp_group)

    protocol_objects <- if (!is.null(processed_samples)) {
      .load_cached_samples(
        processed_samples,
        which(sample_metadata$comparison_group == comp_group)
      )
    } else lapply(seq_len(nrow(group_meta)), function(i) {
      # BUG FIX: an entirely blank quant_format column is read as logical NA,
      # and nzchar(NA_character_) is TRUE -- so NA used to be passed on as the
      # format and every sample failed with "Unknown quant_format 'NA'". A blank
      # (or NA) cell must mean "use input$format".
      qf_cell <- if ("quant_format" %in% colnames(group_meta)) {
        trimws(as.character(group_meta$quant_format[i]))
      } else {
        NA_character_
      }
      qf <- if (!is.na(qf_cell) && nzchar(qf_cell)) qf_cell else NULL
      safe_run(
        process_single_sample(
          folder_id            = group_meta$folder_id[i],
          protocol             = group_meta$protocol[i],
          file_prefix          = paste0(group_meta$protocol[i], "_",
                                        group_meta$folder_id[i]),
          qc_dir               = dirs$qc,
          data_path            = cfg$pipeline$data_dir,
          gene_removal_pattern = cfg$species$gene_removal_pattern,
          mt_pattern           = cfg$species$mt_pattern,
          genes_to_remove      = cfg$species$genes_to_remove,
          min_features         = cfg$qc$min_features,
          max_features         = cfg$qc$max_features,
          max_counts           = cfg$qc$max_counts,
          max_mt_percent       = cfg$qc$max_mt_percent,
          min_cells            = cfg$qc$min_cells,
          cfg                  = cfg,
          raw_matrix_dir       = dirs$raw_matrix,
          quant_format         = qf
        ),
        label = paste0("process_single_sample: ", group_meta$folder_id[i])
      )
    })

    valid_objects <- Filter(Negate(is.null), protocol_objects)
    sample_load_failures <- sample_load_failures +
      sum(vapply(protocol_objects, is.null, logical(1)))
    if (length(valid_objects) == 0L) {
      message("[SKIP] No valid samples for group: ", comp_group)
      next
    }

    valid_idx <- !vapply(protocol_objects, is.null, logical(1))
    merged_obj <- .merge_samples(
      valid_objects,
      folder_ids = group_meta$folder_id[valid_idx],
      add_cell_ids = is.null(processed_samples)
    )
    cond_col    <- cfg$processing$condition_col
    cond_vec    <- as.character(merged_obj@meta.data[[cond_col]])
    cond_levels <- unique(as.character(group_meta$protocol))
    merged_obj[[cond_col]] <- factor(cond_vec, levels = cond_levels)

    # BUG FIX: this used to alias `sample` to the condition/protocol vector
    # (factor(cond_vec, ...)), i.e. only as many distinct values as there are
    # conditions (typically 2, e.g. WT/KO). save_pseudobulk_counts() counts
    # unique `sample` values against `min_replicates` (default 3) to decide
    # whether to pseudobulk -- with `sample` == condition that count was
    # always the number of *conditions*, never the number of biological
    # replicates, so pseudobulk export was silently skipped on effectively
    # every realistic dataset. `orig.ident` (set in process_single_sample()
    # to protocol_folderid, unique per replicate) is what this should hold.
    merged_obj$sample <- factor(as.character(merged_obj$orig.ident))
    save_cell_counts(merged_obj, paste0("before_SCT_", comp_group), dirs$qc)


    message("   [INFO] Running NormalizeData on RNA assay...")
    merged_obj <- Seurat::NormalizeData(merged_obj, assay = "RNA", verbose = FALSE)

    regress_vars <- cfg$processing$vars_to_regress

    if (cfg$sex_scoring$run || cfg$cell_cycle$run) {

      if (cfg$sex_scoring$run) {
        merged_obj <- run_sex_scoring(
          seurat_obj   = merged_obj,
          config_block = cfg$sex_scoring,
          assay        = "RNA",
          seed         = cfg$processing$seed
        )
        if (cfg$sex_scoring$regress && "Sex.Difference" %in% colnames(merged_obj[[]])) {
          message("   [INFO] Adding Sex.Difference to SCTransform regression.")
          regress_vars <- unique(c(regress_vars, "Sex.Difference"))
        }
      }

      if (cfg$cell_cycle$run) {
        message("   [INFO] Running Cell Cycle Scoring...")

        s.genes   <- Seurat::cc.genes.updated.2019$s.genes
        g2m.genes <- Seurat::cc.genes.updated.2019$g2m.genes

        if (tolower(cfg$pipeline$species_target) == "mouse") {
          s.genes   <- stringr::str_to_title(tolower(s.genes))
          g2m.genes <- stringr::str_to_title(tolower(g2m.genes))
        }

        available_genes <- rownames(merged_obj[["RNA"]])
        s.genes <- intersect(s.genes, available_genes)
        g2m.genes <- intersect(g2m.genes, available_genes)
        if (length(s.genes) > 0L && length(g2m.genes) > 0L) {
          merged_obj <- Seurat::CellCycleScoring(
            object       = merged_obj,
            s.features   = s.genes,
            g2m.features = g2m.genes,
            assay        = "RNA"
          )

          if (cfg$cell_cycle$regress) {
            message("   [INFO] Adding S.Score, G2M.Score to SCTransform regression.")
            regress_vars <- unique(c(regress_vars, "S.Score", "G2M.Score"))
          }
        } else {
          message("   [SKIP Cell Cycle] S or G2M marker genes are absent from the RNA assay.")
        }
      }
    }

    merged_obj <- run_seurat_processing(
      seurat_obj      = merged_obj,
      dims_pca        = cfg$processing$pca_dims,
      resolution      = cfg$processing$cluster_resolution,
      npcs            = cfg$processing$npcs,
      seed            = cfg$processing$seed,
      vars_to_regress = regress_vars,
      split_by        = "orig.ident",
      prep_sct_findmarkers = isTRUE(cfg$processing$prep_sct_findmarkers),
      run_tsne = isTRUE(cfg$processing$run_tsne),
      tsne_perplexity = cfg$processing$tsne_perplexity
    )

    save_png(
      Seurat::ElbowPlot(merged_obj,
        ndims = min(cfg$processing$n_elbow_dims, ncol(merged_obj) - 1L)),
      file.path(dirs$qc, paste0("ElbowPlot_", comp_group, ".png")),
      width  = cfg$plot$elbow_width,
      height = cfg$plot$elbow_height
    )
    save_cell_counts(merged_obj, paste0("after_clustering_", comp_group), dirs$qc)

    merged_obj <- run_singler_annotation(
      seurat_obj     = merged_obj,
      species_target = cfg$pipeline$species_target,
      ref_celldex1   = cfg$species$ref_primary,
      ref_celldex2   = cfg$species$ref_secondary,
      singler_cfg    = cfg$singler,
      BPPARAM        = .bp_param(cfg$parallel)
    )

    # Subsets are cut from the unfiltered object, so an "exclude immune cells"
    # filter for the main analysis does not empty an Immune_cells subset.
    # Kept on disk, not in RAM, until the subsets are run.
    subset_source <- NULL
    if (isTRUE(cfg$filter_cells$run)) {
      if (length(cfg$subsets)) {
        subset_source <- tempfile("sparks_unfiltered_", fileext = ".rds")
        saveRDS(merged_obj, subset_source, compress = FALSE)
      }
      merged_obj <- .apply_cell_filter(merged_obj, cfg, regress_vars = regress_vars)
      save_cell_counts(merged_obj, paste0("after_cell_filter_", comp_group), dirs$qc)
    }

    escape_gene_sets <- NULL
    if (isTRUE(cfg$escape$run)) {
      if (!is.null(escape_gene_set_cache)) {
        escape_gene_sets <- .get_escape_gene_sets(
          cfg$pipeline$species_target, cfg$escape$library,
          gene_set_cache = escape_gene_set_cache
        )
      }
      for (escape_method in cfg$escape$methods) {
        merged_obj <- run_escape_enrichment(
          seurat_obj = merged_obj,
          species    = cfg$pipeline$species_target,
          library    = cfg$escape$library,
          method     = escape_method,
          min_size   = cfg$escape$min_size,
          gene_sets  = escape_gene_sets,
          gene_set_cache = escape_gene_set_cache
        )
      }
    }


    groupings_main <- cfg$groupings_main
    if (is.null(groupings_main)) {
      groupings_main <- unique(c(cfg$processing$cluster_col,
                                 cfg$singler$label_names))
    }

    run_analysis_unit(
      seurat_obj   = merged_obj,
      display_name = "Main",
      groupings    = groupings_main,
      genes_list   = cfg$genes$genes_to_plot,
      base_dir     = cfg$pipeline$results_dir,
      suffix       = comp_group,
      deg_color    = cfg$plot$deg_color_main,
      cfg          = cfg,
      gsea_pathway_cache = gsea_pathway_cache
    )

    # Swap the filtered object for the unfiltered one: only one is held at a time.
    if (!is.null(subset_source)) {
      rm(merged_obj); gc()
      merged_obj <- readRDS(subset_source)
      unlink(subset_source)
    }

    for (s in cfg$subsets) {
      safe_run(
        .run_subset(main_obj = merged_obj, subset_cfg = s,
                    base_dir = cfg$pipeline$results_dir,
                    suffix   = comp_group, cfg = cfg,
                    gsea_pathway_cache = gsea_pathway_cache),
        label = paste0("subset: ", s$display_name)
      )
    }

    .save_rdata(merged_obj, dirs$rdata, paste0("Merged_", comp_group))
    rm(merged_obj); gc()
  }

  writeLines(utils::capture.output(utils::sessionInfo()), layout$session_info)

  if (sample_load_failures > 0L) {
    message("Pipeline finished with ", sample_load_failures,
            " sample-loading failure(s). See pipeline.log.")
  } else if (length(run_warnings) > 0L) {
    message("Pipeline finished with warnings. See warnings.txt")
  } else {
    unlink(layout$warnings)
    message("Pipeline finished successfully.")
  }
  },
  message = function(m) log_condition("MESSAGE", m),
  warning = function(w) {
    run_warnings <<- c(run_warnings, conditionMessage(w))
    log_condition("WARNING", w)
  },
  error = function(e) log_condition("ERROR", e)
  )

  if (isTRUE(render_reports)) {
    if (length(run_warnings)) {
      writeLines(unique(run_warnings), layout$warnings)
    }
    if (all(vapply(c("htmltools", "base64enc"), requireNamespace,
                    quietly = TRUE, FUN.VALUE = logical(1)))) {
      # Interactive report when plotly + jsonlite are also installed, static
      # consolidated page otherwise (see .write_unified_report()).
      safe_run(generate_all_results_report(cfg$pipeline$results_dir),
               label = "Unified HTML report")
    } else {
      message("   [SKIP unified report] Packages 'htmltools' and 'base64enc' are required.")
    }
  }
}

#' Run all analyses for a Seurat object (main or subset)
#' @param seurat_obj Seurat object
#' @param display_name Character
#' @param groupings Character vector. Metadata columns to loop over
#' @param genes_list Character vector
#' @param base_dir Character
#' @param suffix Character
#' @param deg_color Character
#' @param cfg Named list
#' @return NULL
#' @export
run_analysis_unit <- function(seurat_obj, display_name, groupings, genes_list,
                               base_dir, suffix, deg_color, cfg,
                               gsea_pathway_cache = NULL) {
  message("\n=== Analysis Unit: ", display_name, " ===")
  if (!is.environment(gsea_pathway_cache)) {
    gsea_pathway_cache <- new.env(parent = emptyenv())
  }

  valid_groupings <- groupings[groupings %in% colnames(seurat_obj@meta.data)]
  skipped         <- setdiff(groupings, valid_groupings)
  if (length(skipped) > 0L)
    message("   [SKIP] columns not found: ", paste(skipped, collapse = ", "))

  sct_available <- "SCT" %in% names(seurat_obj@assays)
  if (!sct_available) {
    message("   [SKIP DEG] SCT assay is not available; descriptive processing continues.")
  } else {
    Seurat::DefaultAssay(seurat_obj) <- "SCT"
  }

  gsea_pathways <- NULL

  # Older or externally generated objects may still retain an SCTAssay.
  prep_status <- seurat_obj@misc$sparks_prep_sct_findmarkers %||% "unknown"
  if (isTRUE(cfg$processing$prep_sct_findmarkers) &&
      sct_available &&
      identical(prep_status, "unknown") &&
      inherits(seurat_obj[["SCT"]], "SCTAssay")) {
    prep_result <- tryCatch(
      list(object = Seurat::PrepSCTFindMarkers(seurat_obj, verbose = FALSE),
           status = "succeeded_on_analysis_object"),
      error = function(e) {
        message("   [WARNING] PrepSCTFindMarkers failed: ", conditionMessage(e))
        list(object = seurat_obj, status = "failed")
      }
    )
    seurat_obj <- prep_result$object
    prep_status <- prep_result$status
  }
  if (inherits(seurat_obj[["SCT"]], "Assay5")) {
    message("   [INFO] SCT Assay5 cannot retain SCT models; PrepSCTFindMarkers status: ",
            prep_status, ".")
  } else if (!isTRUE(cfg$processing$prep_sct_findmarkers)) {
    message("   [INFO] PrepSCTFindMarkers disabled by configuration.")
  }
  skip_cell_deg <- !sct_available || prep_status %in% c("failed", "disabled") ||
    (isTRUE(cfg$processing$prep_sct_findmarkers) &&
       identical(prep_status, "not_applicable_no_sct_models"))
  if (skip_cell_deg) {
    message("   [SKIP DEG] SCT preparation failed or was disabled; ",
            "cell-level SCT differential expression is unavailable.")
  }

  for (grp in valid_groupings) {
    run_grouping_analysis(
      seurat_obj   = seurat_obj,
      group_col    = grp,
      file_prefix  = display_name,
      genes_list   = genes_list,
      base_dir     = base_dir,
      suffix       = suffix,
      deg_color    = deg_color,
      cfg          = cfg,
      gsea_pathways = gsea_pathways,
      gsea_plot_projection = isTRUE(cfg$gsea$run) &&
        isTRUE(cfg$gsea$plot_projection),
      gsea_projection_top_n = cfg$gsea$projection_top_n %||% 10L,
      skip_cell_deg = skip_cell_deg,
      gsea_pathway_cache = gsea_pathway_cache
    )
  }

  fp_dir <- file.path(base_dir, suffix, display_name, "FeaturePlot")
  make_dir(fp_dir)
  generate_feature_plots(seurat_obj, genes_list, fp_dir, display_name,
                         reduction = cfg$processing$reduction,
                         assay = "RNA",
                         split_by = cfg$processing$condition_col,
                         keep_scale = cfg$plot$feature_keep_scale)
}

#' Run all analyses for one grouping column
#' @param seurat_obj Seurat object. Must already have PrepSCTFindMarkers applied.
#' @param group_col Character
#' @param file_prefix Character
#' @param genes_list Character vector
#' @param base_dir Character
#' @param suffix Character
#' @param deg_color Character
#' @param cfg Named list
#' @return NULL
#' @export
run_grouping_analysis <- function(seurat_obj, group_col, file_prefix,
                                   genes_list, base_dir, suffix,
                                   deg_color, cfg, gsea_pathways = NULL,
                                   gsea_plot_projection = TRUE,
                                   gsea_projection_top_n = 10L,
                                   skip_cell_deg = FALSE,
                                   gsea_pathway_cache = NULL) {
  message("   -> Grouping: ", group_col)

  group_dir <- file.path(base_dir, suffix, file_prefix, group_col)
  dirs      <- .make_analysis_dirs(group_dir)

  singler_entry <- Filter(function(l) l$name == group_col, cfg$singler$labels)
  is_fine       <- length(singler_entry) > 0L && isTRUE(singler_entry[[1L]]$is_fine)
  umap_w        <- if (is_fine) cfg$plot$umap_width_fine  else cfg$plot$umap_width_standard
  umap_h        <- if (is_fine) cfg$plot$umap_height_fine else cfg$plot$umap_height_standard
  umap_levels   <- if (is_fine) {
    levels(droplevels(factor(seurat_obj@meta.data[[group_col]])))
  } else NULL
  umap_colors   <- if (is_fine) scales::hue_pal()(length(umap_levels)) else NULL

  do_deg <- isTRUE(cfg$deg$run %||% TRUE)
  do_cell_deg <- do_deg && !isTRUE(skip_cell_deg)
  if (!do_deg) {
    message("   [INFO] deg$run = FALSE: skipping between-condition DEG and statistics.")
  } else if (!do_cell_deg) {
    message("   [SKIP DEG] SCT preparation/assay unavailable; cell-level DEG skipped.")
  }

  cond_vals <- unique(seurat_obj@meta.data[[cfg$processing$condition_col]])
  p_umap <- Seurat::DimPlot(seurat_obj,
    reduction = cfg$processing$reduction,
    group.by  = group_col,
    label     = TRUE, repel = TRUE,
    split.by  = cfg$processing$condition_col,
    cols      = umap_colors) +
    ggplot2::ggtitle(paste0(file_prefix, " | ", group_col, " | ",
                             paste(cond_vals, collapse = if (do_cell_deg) " vs " else " / "),
                             " | ", suffix))

  if (is_fine)
    p_umap <- p_umap +
      ggplot2::theme(legend.position = "bottom") +
      ggplot2::guides(color = ggplot2::guide_legend(
        nrow         = cfg$plot$legend_nrow_fine,
        override.aes = list(size = 3)
      ))

  if (is_fine) {
    p_umap_without_labels <- Seurat::DimPlot(seurat_obj,
      reduction = cfg$processing$reduction,
      group.by  = group_col,
      label     = FALSE,
      split.by  = cfg$processing$condition_col,
      cols      = umap_colors) +
      ggplot2::ggtitle(paste0(file_prefix, " | ", group_col, " | ",
                               paste(cond_vals, collapse = if (do_cell_deg) " vs " else " / "),
                               " | ", suffix))
    label_key <- data.frame(
      label = umap_levels,
      column = rep(seq_len(2L), length.out = length(umap_levels)),
      row = rev(seq_len(length(umap_levels)))
    )
    label_key$row <- ave(label_key$row, label_key$column, FUN = seq_along)
    key_plot <- ggplot2::ggplot(label_key, ggplot2::aes(
      x = column, y = row, color = label
    )) +
      ggplot2::geom_point(size = 2.5) +
      ggplot2::geom_text(ggplot2::aes(label = label), hjust = -0.2,
                         size = 3, show.legend = FALSE) +
      ggplot2::scale_color_manual(values = stats::setNames(umap_colors, umap_levels)) +
      ggplot2::scale_x_continuous(limits = c(0.8, 2.8), breaks = NULL) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.05))) +
      ggplot2::labs(title = paste(group_col, "label key")) +
      ggplot2::theme_void() +
      ggplot2::theme(legend.position = "none", plot.title = ggplot2::element_text(hjust = 0.5))

    save_png(p_umap,
      file.path(dirs$UMAP, paste0("UMAP_", file_prefix, "_", group_col, ".png")),
      width = umap_w, height = umap_h)

    grDevices::pdf(file.path(dirs$UMAP,
      paste0("UMAP_", file_prefix, "_", group_col, ".pdf")),
      width = umap_w, height = umap_h, onefile = TRUE)
    device_id <- grDevices::dev.cur()
    on.exit({
      if (device_id %in% grDevices::dev.list()) grDevices::dev.off(device_id)
    }, add = TRUE)
    print(p_umap_without_labels)
    print(key_plot)
    grDevices::dev.off(device_id)
  } else {
    save_png(p_umap,
      file.path(dirs$UMAP, paste0("UMAP_", file_prefix, "_", group_col, ".png")),
      width = umap_w, height = umap_h)
  }

  generate_violin_plots(seurat_obj, genes_list, dirs$VlnPlot, file_prefix,
                         group_by_col = group_col,
                         split_by = cfg$processing$condition_col,
                         assay = "RNA")

  if (isTRUE(cfg$proportions$run)) {
    run_proportion_analysis(seurat_obj, group_col, dirs$Proportions, file_prefix,
                            run_test = do_cell_deg)
    if (do_cell_deg) {
      run_scproportion_test(seurat_obj, group_col, dirs$Proportions, file_prefix)
    }
  }

  if (do_cell_deg) {
    all_markers <- run_deg_analysis(seurat_obj,
      logfc_threshold     = cfg$deg$logfc_threshold,
      min_pct             = cfg$deg$min_pct,
      group_by_col        = group_col,
      min_cells_per_group = cfg$deg$min_cells_per_group)

    valid_groups <- get_valid_groups(seurat_obj@meta.data, group_col,
                                     min_cells = cfg$deg$min_cells_per_group)
    deg_counts   <- process_and_save_deg(all_markers, valid_groups,
      dirs$DEG, file_prefix,
      group_by_col    = group_col,
      padj_threshold  = cfg$deg$min_p_val_adj,
      table_sep       = cfg$deg$table_sep,
      table_quote     = cfg$deg$table_quote,
      table_row_names = cfg$deg$table_row_names)

    generate_deg_umap(seurat_obj, deg_counts, dirs$UMAP, file_prefix,
      group_by_col    = group_col,
      reduction       = cfg$processing$reduction,
      color_high      = deg_color,
      color_low       = cfg$plot$deg_umap_color_low,
      min_deg_display = cfg$deg$min_deg_display,
      point_size      = cfg$plot$deg_umap_point_size,
      alpha           = cfg$plot$deg_umap_alpha,
      label_size      = cfg$plot$deg_umap_label_size,
      width           = cfg$plot$deg_umap_width,
      height          = cfg$plot$deg_umap_height)
  }

  if (isTRUE(cfg$pseudobulk$run) || isTRUE(cfg$gsea$run)) {
    gsea_files <- .run_sample_level_analysis(
      seurat_obj = seurat_obj,
      group_col = group_col,
      pseudobulk_dir = file.path(dirs$Pseudobulk, "DEG"),
      gsea_dir = dirs$GSEA,
      file_prefix = file_prefix,
      species = cfg$pipeline$species_target,
      condition_col = cfg$processing$condition_col,
      sample_col = "sample",
      min_replicates = cfg$pseudobulk$min_replicates,
      run_pseudobulk_deg = isTRUE(cfg$pseudobulk$run),
      run_gsea = isTRUE(cfg$gsea$run),
      pathways = gsea_pathways,
      pathway_cache = gsea_pathway_cache,
      collection = cfg$gsea$collection,
      gsea_min_size = cfg$gsea$min_size,
      gsea_max_size = cfg$gsea$max_size
    )
    if (isTRUE(cfg$gsea$run) && isTRUE(gsea_plot_projection) &&
        length(gsea_files)) {
      .generate_gsea_projection(
        seurat_obj = seurat_obj,
        gsea_dir = dirs$GSEA,
        group_by_col = group_col,
        reduction = "umap",
        collection = cfg$gsea$collection,
        file_prefix = file_prefix,
        top_n = gsea_projection_top_n,
        gsea_files = gsea_files,
        width = cfg$plot$umap_width_standard,
        height = cfg$plot$umap_height_standard
      )
      if (isTRUE(cfg$processing$run_tsne) &&
          "tsne" %in% SeuratObject::Reductions(seurat_obj)) {
        .generate_gsea_projection(
          seurat_obj = seurat_obj,
          gsea_dir = dirs$GSEA,
          group_by_col = group_col,
          reduction = "tsne",
          collection = cfg$gsea$collection,
          file_prefix = file_prefix,
          top_n = gsea_projection_top_n,
          gsea_files = gsea_files,
          width = cfg$plot$umap_width_standard,
          height = cfg$plot$umap_height_standard
        )
      }
    }
  }

  for (layer in cfg$expression$layers) {
    save_average_expression(seurat_obj, dirs$Expression, file_prefix,
      group_by_col    = group_col,
      layer           = layer,
      table_sep       = cfg$deg$table_sep,
      table_quote     = cfg$deg$table_quote,
      table_row_names = cfg$deg$table_row_names)
  }

  if (isTRUE(cfg$pseudobulk$save_counts)) {
    save_pseudobulk_counts(seurat_obj, dirs$Pseudobulk, file_prefix,
                           group_by_col  = group_col,
                           table_sep     = cfg$deg$table_sep,
                           condition_col = cfg$processing$condition_col,
                           min_replicates = cfg$pseudobulk$min_replicates)
  }

  generate_cluster_markers_and_heatmap(seurat_obj, group_col, dirs$Heatmap, file_prefix)

  generate_cluster_zscore_heatmap(seurat_obj, group_col, dirs$Heatmap, file_prefix,
                                  species_target = cfg$pipeline$species_target,
                                  top_n          = cfg$plot$top_genes_heatmap_n)

  generate_cluster_zscore_heatmap_split_condition(
    seurat_obj,
    group_by_col    = group_col,
    condition_col   = cfg$processing$condition_col,
    out_dir         = dirs$Heatmap,
    prefix          = file_prefix,
    species_target  = cfg$pipeline$species_target,
    top_n           = cfg$plot$top_genes_heatmap_n
  )

  generate_expression_heatmap(seurat_obj, group_col, dirs$Heatmap, file_prefix,
                               species_target = cfg$pipeline$species_target)
  generate_top_expressed_genes(seurat_obj, group_col, dirs$Heatmap, file_prefix)

  for (sig in cfg$gene_signatures) {
    scale_dot <- sig$dot_scale %||% FALSE
    safe_run(
      generate_gene_signature_plots(
        seurat_obj     = seurat_obj,
        genes          = sig$genes,
        out_dir        = dirs$Heatmap,
        prefix         = file_prefix,
        group_by_col   = group_col,
        signature_name = sig$name,
        condition_col  = cfg$processing$condition_col,
        scale_dotplot  = scale_dot          
      ),
      label = paste0("Gene Signature '", sig$name, "': ", file_prefix, " | ", group_col)
    )
  }

  for (sig in cfg$gene_signatures) {
    scale_dot <- sig$dot_scale %||% FALSE  
    safe_run(
      generate_gene_signature_per_group_dotplots(
        seurat_obj          = seurat_obj,
        genes               = sig$genes,
        out_dir             = dirs$Heatmap,
        prefix              = file_prefix,
        group_by_col        = group_col,
        signature_name      = sig$name,
        condition_col       = cfg$processing$condition_col,
        min_cells_per_group = cfg$labeling$min_subset_cells %||% 10L,
        scale_dotplot       = scale_dot         
      ),
      label = paste0("Per-group DotPlot '", sig$name, "': ", file_prefix, " | ", group_col)
    )

      safe_run(
          generate_gene_signature_boxplots(
            seurat_obj          = seurat_obj,
            genes               = sig$genes,
            out_dir             = dirs$Heatmap,
            prefix              = file_prefix,
            group_by_col        = group_col,
            signature_name      = sig$name,
            condition_col       = cfg$processing$condition_col,
            min_cells_per_group = cfg$labeling$min_subset_cells %||% 10L,
            add_jitter          = TRUE   # set to FALSE if you want only boxes
          ),
          label = paste0("Boxplot '", sig$name, "': ", file_prefix, " | ", group_col)
        )
      }

  if (isTRUE(cfg$escape$run)) {
    for (escape_method in cfg$escape$methods) {
      generate_escape_plots(seurat_obj, method = escape_method,
                            group_col = group_col, out_dir = group_dir,
                            prefix = file_prefix)
    }
  } else {
    message("   [INFO] Per-cell escape scoring disabled by configuration.")
  }

  cx <- cfg$genes$corr_genes_x
  cy <- cfg$genes$corr_genes_y
  if (!is.null(cx) && !is.null(cy) && length(cx) > 0L && length(cy) > 0L) {
    run_gene_correlations(
      seurat_obj,
      grouping_col = group_col,
      genes_x      = cx,
      genes_y      = cy,
      out_dir      = dirs$Correlation,
      prefix       = paste0(file_prefix, "_", group_col),
      cond_col     = "condition",
      method       = "pearson",
      assay        = "RNA"
    )
  } else {
    message("[SKIP Correlation] Genes to correlate not set")
  }
}

# Annotation labels counted as immune by the "@immune" pattern token: the main
# labels of ImmGenData / MouseRNAseqData / HumanPrimaryCellAtlasData / Blueprint /
# Monaco references. Matched exactly, ignoring case; labels that are not in the
# data are simply never hit.
.IMMUNE_LABELS <- c(
  "T cells", "T_cells", "CD4+ T cells", "CD8+ T cells", "Tregs", "Tgd", "NKT",
  "B cells", "B_cell", "B cells, pro", "Plasma cells", "Plasma_cell",
  "NK cells", "NK_cell", "ILC", "DC", "pDCs", "Dendritic cells",
  "Macrophages", "Macrophage", "Monocytes", "Monocyte", "Myeloid cells",
  "Neutrophils", "Neutrophil", "Granulocytes", "Eosinophils", "Basophils",
  "Mast cells", "Microglia", "Lymphocytes")

# Which metadata values does `pattern` select? "@immune" expands to .IMMUNE_LABELS
# (exact, case-insensitive); other entries follow `exact` (exact names, else
# case-insensitive regular expressions) -- the rule .run_subset() always used.
.match_labels <- function(values, pattern, exact = FALSE) {
  values  <- as.character(values)
  pattern <- as.character(unlist(pattern))
  hit <- rep(FALSE, length(values))
  if ("@immune" %in% pattern) {
    hit <- tolower(values) %in% tolower(.IMMUNE_LABELS)
    pattern <- setdiff(pattern, "@immune")
    if (!length(pattern)) return(hit)
  }
  hit | if (isTRUE(exact)) {
    values %in% pattern
  } else {
    grepl(paste(pattern, collapse = "|"), values, ignore.case = TRUE)
  }
}

# Keep `idx` cells of `obj` and re-run the normalisation / clustering on them.
.subset_and_recluster <- function(obj, idx, dims, cfg, vars_to_regress = NULL) {
  sub_obj <- subset(obj, cells = colnames(obj)[idx])
  Seurat::DefaultAssay(sub_obj) <- "RNA"
  sub_obj <- SeuratObject::JoinLayers(sub_obj)
  layers <- tryCatch(SeuratObject::Layers(sub_obj[["RNA"]]), error = function(e) character(0))
  if (!"data" %in% layers && "counts" %in% layers) {
    message("   [INFO] RNA 'data' layer absent in subset; running NormalizeData.")
    sub_obj <- Seurat::NormalizeData(sub_obj, assay = "RNA", verbose = FALSE)
  }
  args <- list(sub_obj,
    dims_pca = dims, resolution = cfg$processing$cluster_resolution,
    npcs = cfg$processing$npcs, seed = cfg$processing$seed, split_by = "orig.ident",
    prep_sct_findmarkers = isTRUE(cfg$processing$prep_sct_findmarkers),
    run_tsne = isTRUE(cfg$processing$run_tsne), tsne_perplexity = cfg$processing$tsne_perplexity)
  if (!is.null(vars_to_regress)) args$vars_to_regress <- vars_to_regress
  do.call(run_seurat_processing, args)
}

# filter_cells: drop (mode "exclude") or keep (mode "keep") the cells whose
# annotation label matches the pattern -- e.g. exclude the immune cells from the
# whole analysis. Runs after SingleR (labels are per cell, so they stay valid) and
# before escape / DEG / plots; optionally re-clusters what is left.
.apply_cell_filter <- function(obj, cfg, regress_vars = NULL) {
  f <- cfg$filter_cells
  col <- f$match_col
  if (!col %in% colnames(obj@meta.data)) {
    message("   [SKIP filter_cells] metadata column '", col, "' not found (available: ",
            paste(utils::head(colnames(obj@meta.data), 30L), collapse = ", "), ").")
    return(obj)
  }
  hit  <- .match_labels(obj@meta.data[[col]], f$pattern, f$exact_match)
  hit[is.na(hit)] <- FALSE
  keep <- if (identical(f$mode, "keep")) hit else !hit
  removed <- table(as.character(obj@meta.data[[col]])[!keep], useNA = "ifany")
  message("   [filter_cells] mode = ", f$mode, ", ", col, " ~ ",
          paste(as.character(unlist(f$pattern)), collapse = ", "), ": keeping ",
          sum(keep), " of ", length(keep), " cells.")
  if (length(removed)) {
    message("   [filter_cells] removed: ", paste(names(removed), as.integer(removed), sep = " = ", collapse = "; "))
  }
  if (all(keep)) return(obj)
  if (sum(keep) < max(10L, cfg$filter_cells$min_cells)) {
    message("   [SKIP filter_cells] only ", sum(keep), " cells would remain (min: ",
            max(10L, cfg$filter_cells$min_cells), "); the full object is kept.")
    return(obj)
  }
  if (isTRUE(f$recluster)) {
    message("   [filter_cells] re-clustering the remaining cells.")
    .subset_and_recluster(obj, keep, cfg$processing$pca_dims, cfg, vars_to_regress = regress_vars)
  } else {
    subset(obj, cells = colnames(obj)[keep])
  }
}

.run_subset <- function(main_obj, subset_cfg, base_dir, suffix, cfg,
                        gsea_pathway_cache = NULL) {
  message("\n=== Subset: ", subset_cfg$display_name, " ===")

  match_data <- as.character(main_obj@meta.data[[subset_cfg$match_col]])
  idx <- .match_labels(match_data, subset_cfg$pattern, subset_cfg$exact_match)
  # exclude: true takes every cell EXCEPT the matched ones (e.g. all minus immune).
  if (isTRUE(subset_cfg$exclude)) idx <- !idx

  if (sum(idx) < cfg$labeling$min_subset_cells) {
    message("   [SKIP] Only ", sum(idx), " cells (min: ",
            cfg$labeling$min_subset_cells, ").")
    return(invisible(NULL))
  }
  message("   Cells selected: ", sum(idx))

  pca_dims_sub <- if (!is.null(subset_cfg$pca_dims_from) &&
                       !is.null(subset_cfg$pca_dims_to)) {
    seq.int(subset_cfg$pca_dims_from, subset_cfg$pca_dims_to)
  } else {
    subset_cfg$pca_dims %||% cfg$processing$pca_dims
  }
  sub_obj <- .subset_and_recluster(main_obj, idx, pca_dims_sub, cfg)

  singler_names <- cfg$singler$label_names[
    cfg$singler$label_names %in% colnames(sub_obj@meta.data)]

  if (length(subset_cfg$label_rules) > 0L) {
    sub_obj <- label_cells_by_markers(sub_obj,
      new_col_name     = subset_cfg$type_col,
      rules            = subset_cfg$label_rules,
      unassigned_label = paste0(subset_cfg$display_name,
                                cfg$labeling$unassigned_suffix),
      threshold        = cfg$labeling$marker_positive_threshold)
    groupings <- unique(c(cfg$processing$cluster_col, singler_names,
                          subset_cfg$type_col))
  } else {
    sub_obj[[subset_cfg$type_col]] <- sub_obj[[cfg$processing$cluster_col]]
    groupings <- unique(c(cfg$processing$cluster_col, singler_names))
  }

  # `genes: ~` (or no `genes` key) falls back to genes$genes_to_plot, as the
  # config templates document -- the code used to pass NULL through instead.
  sub_genes <- subset_cfg$genes %||% cfg$genes$genes_to_plot

  run_analysis_unit(seurat_obj = sub_obj, display_name = subset_cfg$display_name,
                    groupings  = groupings, genes_list = sub_genes,
                    base_dir   = base_dir, suffix = suffix,
                    deg_color  = subset_cfg$deg_color %||% subset_cfg$color, cfg = cfg,
                    gsea_pathway_cache = gsea_pathway_cache)

  if (length(sub_genes) > 0) {
    message("   --> Generating Subcluster Heatmaps for: ", subset_cfg$display_name)
    hm_dir <- file.path(base_dir, suffix, subset_cfg$display_name, "Heatmap")
    generate_subcluster_heatmaps(
      seurat_obj = sub_obj,
      genes      = sub_genes,
      out_dir    = hm_dir,
      prefix     = subset_cfg$display_name
    )
  }

  rdata_dir <- file.path(base_dir, suffix, "RData")
  .save_rdata(sub_obj, rdata_dir,
    paste0("Subset_",
           gsub("[^A-Za-z0-9]", "_", paste(subset_cfg$pattern, collapse = "_")),
           "_", suffix))
  message("=== Done: ", subset_cfg$display_name, " ===")
}