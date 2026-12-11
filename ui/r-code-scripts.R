r_code_literal <- function(name, value) {
    paste0(name, " <- ", paste(utils::capture.output(dput(value)), collapse = "\n"))
}

r_code_quote <- function(x) {
    if (is.null(x)) return("NULL")
    paste(utils::capture.output(dput(x)), collapse = "")
}

r_code_theme_call <- function(theme_name) {
    switch(as.character(theme_name %||% "minimal"),
        classic = "theme_classic()",
        bw = "theme_bw()",
        linedraw = "theme_linedraw()",
        "theme_minimal()"
    )
}

bubble_ggplot_lines <- function(fig) {
    fig <- fig %||% list()
    sizing <- fig$sizing %||% "Continuous"
    bins_str <- fig$bins %||% "25, 50, 75, 100"
    color_min <- fig$color_min %||% NA_real_
    color_max <- fig$color_max %||% NA_real_
    flip <- isTRUE(fig$flip)
    cluster_order <- isTRUE(fig$cluster_order)
    cluster_genes <- isTRUE(fig$cluster_genes)
    palette <- as.character(fig$palette %||% "D")
    scale_mode <- as.character(fig$scale_mode %||% "raw")
    use_zscore <- identical(scale_mode, "zscore")
    dot_size <- fig$dot_size %||% 8
    axis_size <- fig$axis_size %||% 10
    use_stroke <- isTRUE(fig$dot_stroke)
    theme_name <- fig$theme_name %||% "minimal"
    ang <- suppressWarnings(as.numeric(fig$x_angle %||% 45))
    if (!is.finite(ang)) ang <- 45
    if (flip && identical(ang, 45)) ang <- 0
    x_hjust <- if (ang == 0) 0.5 else 1
    x_vjust <- if (ang == 90) 0.5 else 1
    leg_pos <- as.character(fig$legend_position %||% "right")
    if (!leg_pos %in% c("right", "bottom", "top", "left", "none")) leg_pos <- "right"
    color_low <- if (nzchar(trimws(fig$color_low %||% ""))) trimws(fig$color_low) else "#e5e7eb"
    color_mid <- trimws(fig$color_mid %||% "")
    color_high <- if (nzchar(trimws(fig$color_high %||% ""))) trimws(fig$color_high) else "#5946ce"
    color_midpoint <- fig$color_midpoint %||% NA_real_
    color_title <- if (nzchar(trimws(fig$color_lab %||% ""))) fig$color_lab else if (use_zscore) "Scaled expression (Z)" else "Mean expression"
    size_title <- if (nzchar(trimws(fig$size_lab %||% ""))) fig$size_lab else "Positive cells (%)"
    x_title <- if (nzchar(trimws(fig$x_lab %||% ""))) fig$x_lab else NULL
    y_title <- if (nzchar(trimws(fig$y_lab %||% ""))) fig$y_lab else NULL
    title_txt <- trimws(fig$title %||% "")
    subtitle_txt <- trimws(fig$subtitle %||% "")

    lim_expr <- sprintf("c(%s, %s)", r_code_quote(color_min), r_code_quote(color_max))
    aes_kind <- if (use_stroke) "fill" else "color"
    viridis_opts <- c("A", "B", "C", "D", "E", "F", "G", "H")
    mid_expr <- if (is.finite(color_midpoint)) {
        r_code_quote(color_midpoint)
    } else if (use_zscore) {
        "0"
    } else {
        "median(plotted$color_value, na.rm = TRUE)"
    }
    color_scale_line <- if (palette %in% viridis_opts) {
        sprintf("    scale_%s_viridis_c(option = %s, limits = %s, oob = scales::squish) +",
                aes_kind, r_code_quote(palette), lim_expr)
    } else if (palette %in% c("grey_blue", "grey_red", "white_purple")) {
        cols <- switch(palette,
            grey_blue = c("#e5e7eb", "#1d4ed8"),
            grey_red = c("#e5e7eb", "#b91c1c"),
            white_purple = c("#f3f4f6", "#5946ce")
        )
        sprintf("    scale_%s_gradient(low = %s, high = %s, limits = %s, oob = scales::squish) +",
                aes_kind, r_code_quote(cols[[1L]]), r_code_quote(cols[[2L]]), lim_expr)
    } else if (palette %in% c("blue_white_red", "purple_white_teal")) {
        cols <- switch(palette,
            blue_white_red = c("#2563eb", "#f8fafc", "#dc2626"),
            purple_white_teal = c("#6d28d9", "#f8fafc", "#0d9488")
        )
        sprintf("    scale_%s_gradient2(low = %s, mid = %s, high = %s, midpoint = %s, limits = %s, oob = scales::squish) +",
                aes_kind, r_code_quote(cols[[1L]]), r_code_quote(cols[[2L]]), r_code_quote(cols[[3L]]), mid_expr, lim_expr)
    } else if (nzchar(color_mid)) {
        sprintf("    scale_%s_gradient2(low = %s, mid = %s, high = %s, midpoint = %s, limits = %s, oob = scales::squish) +",
                aes_kind, r_code_quote(color_low), r_code_quote(color_mid), r_code_quote(color_high), mid_expr, lim_expr)
    } else {
        sprintf("    scale_%s_gradient(low = %s, high = %s, limits = %s, oob = scales::squish) +",
                aes_kind, r_code_quote(color_low), r_code_quote(color_high), lim_expr)
    }

    labs_parts <- c(
        if (nzchar(title_txt)) paste0("title = ", r_code_quote(title_txt)),
        if (nzchar(subtitle_txt)) paste0("subtitle = ", r_code_quote(subtitle_txt)),
        paste0("x = ", r_code_quote(x_title)),
        paste0("y = ", r_code_quote(y_title)),
        paste0(aes_kind, " = ", r_code_quote(color_title)),
        paste0("size = ", r_code_quote(size_title))
    )

    prep <- c(
        "plot_df <- result$table",
        "genes <- unique(plot_df$gene)",
        "groups <- unique(plot_df$population)",
        if (use_zscore) c(
            "# Per-gene Z-score scaling across groups",
            "plot_df$color_value <- ave(plot_df$mean_expression, plot_df$gene, FUN = function(v) {",
            "    fin <- is.finite(v)",
            "    if (sum(fin) < 2L) return(ifelse(fin, 0, NA_real_))",
            "    s <- sd(v[fin])",
            "    if (!is.finite(s) || s == 0) ifelse(fin, 0, NA_real_) else (v - mean(v[fin])) / s",
            "})"
        ) else "plot_df$color_value <- plot_df$mean_expression",
        if (cluster_order || cluster_genes) c(
            "# Reorder axes by hierarchical clustering of expression profiles",
            "expr_mat <- matrix(NA_real_, nrow = length(groups), ncol = length(genes), dimnames = list(groups, genes))",
            "expr_mat[cbind(match(plot_df$population, groups), match(plot_df$gene, genes))] <- plot_df$color_value",
            if (cluster_order) c(
                "if (length(groups) > 1L && any(colSums(is.finite(expr_mat)) == nrow(expr_mat))) {",
                "    cols_ok <- colSums(is.finite(expr_mat)) == nrow(expr_mat)",
                "    groups <- groups[hclust(dist(expr_mat[, cols_ok, drop = FALSE]))$order]",
                "}"
            ),
            if (cluster_genes) c(
                "if (length(genes) > 1L && any(rowSums(is.finite(expr_mat)) == ncol(expr_mat))) {",
                "    rows_ok <- rowSums(is.finite(expr_mat)) == ncol(expr_mat)",
                "    genes <- genes[hclust(dist(t(expr_mat[rows_ok, , drop = FALSE])))$order]",
                "}"
            )
        ),
        "plot_df$gene <- factor(plot_df$gene, levels = genes)",
        "plot_df$population <- factor(plot_df$population, levels = rev(groups))",
        "plotted <- plot_df[is.finite(plot_df$percent) & plot_df$percent > 0, , drop = FALSE]"
    )

    if (identical(sizing, "Percentage bins")) {
        limits <- as.numeric(unlist(strsplit(trimws(bins_str), "[,;[:space:]]+"), use.names = FALSE))
        prep <- c(prep,
            sprintf("bin_limits <- %s", r_code_quote(limits)),
            'plotted$bin <- cut(plotted$percent, c(0, bin_limits), labels = paste0("Up to ", bin_limits, "%"))'
        )
        pt_line <- if (use_stroke) {
            '    geom_point(aes(size = bin), shape = 21, color = "#1f2937", stroke = 0.45) +'
        } else {
            "    geom_point(aes(size = bin)) +"
        }
        size_line <- sprintf("    scale_size_manual(values = seq(%s / 4, %s, length.out = length(bin_limits))) +",
                             r_code_quote(dot_size), r_code_quote(dot_size))
    } else {
        pt_line <- if (use_stroke) {
            '    geom_point(aes(size = percent), shape = 21, color = "#1f2937", stroke = 0.45) +'
        } else {
            "    geom_point(aes(size = percent)) +"
        }
        size_line <- sprintf("    scale_size_area(max_size = %s, limits = c(0, 100)) +", r_code_quote(dot_size))
    }

    c(
        prep,
        "",
        "# Pure ggplot2 dot plot — freely edit colors, themes, labels, facets, or geoms below",
        sprintf("p <- ggplot(plotted, aes(x = gene, y = population, %s = color_value)) +", aes_kind),
        pt_line,
        "    scale_x_discrete(limits = genes) +",
        "    scale_y_discrete(limits = rev(groups)) +",
        color_scale_line,
        size_line,
        sprintf("    %s +", r_code_theme_call(theme_name)),
        "    theme(",
        sprintf("        axis.text = element_text(size = %s),", r_code_quote(axis_size)),
        sprintf("        axis.text.x = element_text(angle = %s, hjust = %s, vjust = %s),",
                r_code_quote(ang), r_code_quote(x_hjust), r_code_quote(x_vjust)),
        sprintf("        legend.position = %s", r_code_quote(leg_pos)),
        if (flip) "    ) +" else "    ) +",
        sprintf("    labs(%s)%s", paste(labs_parts, collapse = ", "), if (flip) " +" else ""),
        if (flip) "    coord_flip()",
        "p",
        '# Optional high-res export: ggsave("dot-plot.pdf", p, width = 9, height = 5)'
    )
}

cell_plot_ggplot_lines <- function(settings) {
    type <- settings$type %||% "histogram"
    source <- settings$source %||% "qc"
    group <- settings$group %||% ""
    theme_name <- settings$theme_name %||% "minimal"
    axis_size <- settings$axis_size %||% 10
    default_ang <- if (type %in% c("violin", "box")) 35 else 0
    ang <- suppressWarnings(as.numeric(settings$x_angle %||% default_ang))
    if (!is.finite(ang)) ang <- default_ang
    leg_pos <- as.character(settings$legend_position %||% "right")
    fill_color <- trimws(as.character(settings$fill_color %||% "#5946ce"))
    if (!nzchar(fill_color)) fill_color <- "#5946ce"
    palette <- as.character(settings$palette %||% "viridis_d")
    hist_bins <- as.integer(settings$hist_bins %||% 30L)
    pt_size <- as.numeric(settings$point_size %||% 0.9)
    pt_alpha <- as.numeric(settings$point_alpha %||% 0.65)
    show_points <- isTRUE(settings$show_points)
    show_box <- if (is.null(settings$show_box)) TRUE else isTRUE(settings$show_box)
    bar_percent <- isTRUE(settings$bar_percent)
    title_txt <- trimws(as.character(settings$title %||% ""))
    subtitle_txt <- trimws(as.character(settings$subtitle %||% ""))
    x_lab_custom <- trimws(as.character(settings$x_lab %||% ""))
    y_lab_custom <- trimws(as.character(settings$y_lab %||% ""))
    leg_lab_custom <- trimws(as.character(settings$legend_lab %||% ""))

    discrete_scale <- function(aes_kind) {
        if (palette == "okabe_ito") {
            sprintf('    scale_%s_manual(values = if (length(unique(plot_df$group)) <= 8L) unname(palette.colors(length(unique(plot_df$group)), "Okabe-Ito")) else hcl.colors(length(unique(plot_df$group)), "Dark 3")) +', aes_kind)
        } else if (palette == "dark2") {
            sprintf('    scale_%s_manual(values = hcl.colors(max(1L, length(unique(plot_df$group))), "Dark 2")) +', aes_kind)
        } else {
            opt <- switch(palette, cividis_d = "E", magma_d = "A", plasma_d = "C", "D")
            sprintf("    scale_%s_viridis_d(option = %s, end = 0.88) +", aes_kind, r_code_quote(opt))
        }
    }

    default_label <- function(field) {
        if (source == "qc") {
            switch(field, detected_genes = "Detected genes", total_counts = "Raw counts", percent_mito = "Mitochondrial (%)", field)
        } else if (source == "expression") {
            paste0(field, if (identical(settings$layer, "counts")) " (raw counts)" else " (log-normalized)")
        } else field
    }

    geom_lines <- switch(type,
        bar = {
            y_col <- if (bar_percent) "pct" else "cells"
            x_t <- if (nzchar(x_lab_custom)) x_lab_custom else if (nzchar(group)) group else NULL
            y_t <- if (nzchar(y_lab_custom)) y_lab_custom else if (bar_percent) "Cells (%)" else "Cells"
            c(
                sprintf("p <- ggplot(plot_df, aes(x = reorder(group, %s), y = %s)) +", y_col, y_col),
                sprintf("    geom_col(fill = %s) +", r_code_quote(fill_color)),
                "    coord_flip() +",
                sprintf("    labs(x = %s, y = %s) +", r_code_quote(x_t), r_code_quote(y_t))
            )
        },
        histogram = {
            x_t <- if (nzchar(x_lab_custom)) x_lab_custom else default_label(settings$x)
            y_t <- if (nzchar(y_lab_custom)) y_lab_custom else "Cells"
            c(
                "p <- ggplot(plot_df, aes(x = x_value)) +",
                sprintf('    geom_histogram(bins = %dL, fill = %s, color = "white", linewidth = 0.2) +', hist_bins, r_code_quote(fill_color)),
                if (nzchar(group)) "    facet_wrap(~group) +",
                if (isTRUE(settings$log_x)) '    scale_x_continuous(trans = "log1p") +',
                sprintf("    labs(x = %s, y = %s) +", r_code_quote(x_t), r_code_quote(y_t))
            )
        },
        violin = {
            x_t <- if (nzchar(x_lab_custom)) x_lab_custom else if (nzchar(group)) group else NULL
            y_t <- if (nzchar(y_lab_custom)) y_lab_custom else default_label(settings$x)
            c(
                if (nzchar(group) && palette != "single") c(
                    "p <- ggplot(plot_df, aes(x = group, y = x_value, fill = group)) +",
                    '    geom_violin(color = "#1f2937", linewidth = 0.35, alpha = 0.85, show.legend = FALSE) +',
                    discrete_scale("fill")
                ) else c(
                    "p <- ggplot(plot_df, aes(x = group, y = x_value)) +",
                    sprintf('    geom_violin(fill = %s, color = "#1f2937", linewidth = 0.35, alpha = 0.55) +', r_code_quote(fill_color))
                ),
                if (show_points) sprintf('    geom_jitter(width = 0.15, size = %s, alpha = %s, color = "#1f2937") +',
                                         r_code_quote(pt_size), r_code_quote(min(0.5, pt_alpha))),
                if (show_box) '    geom_boxplot(width = 0.14, outlier.shape = NA, fill = "white", color = "#1f2937") +',
                if (isTRUE(settings$log_y)) '    scale_y_continuous(trans = "log1p") +',
                sprintf("    labs(x = %s, y = %s) +", r_code_quote(x_t), r_code_quote(y_t))
            )
        },
        box = {
            x_t <- if (nzchar(x_lab_custom)) x_lab_custom else if (nzchar(group)) group else NULL
            y_t <- if (nzchar(y_lab_custom)) y_lab_custom else default_label(settings$x)
            out_sh <- if (show_points) "NA" else "19"
            c(
                if (nzchar(group) && palette != "single") c(
                    "p <- ggplot(plot_df, aes(x = group, y = x_value, fill = group)) +",
                    sprintf('    geom_boxplot(color = "#1f2937", alpha = 0.8, outlier.shape = %s, show.legend = FALSE) +', out_sh),
                    discrete_scale("fill")
                ) else c(
                    "p <- ggplot(plot_df, aes(x = group, y = x_value)) +",
                    sprintf('    geom_boxplot(fill = %s, color = "#1f2937", alpha = 0.65, outlier.shape = %s) +',
                            r_code_quote(fill_color), out_sh)
                ),
                if (show_points) sprintf('    geom_jitter(width = 0.15, size = %s, alpha = %s, color = "#1f2937") +',
                                         r_code_quote(pt_size), r_code_quote(min(0.5, pt_alpha))),
                if (isTRUE(settings$log_y)) '    scale_y_continuous(trans = "log1p") +',
                sprintf("    labs(x = %s, y = %s) +", r_code_quote(x_t), r_code_quote(y_t))
            )
        },
        scatter = {
            x_t <- if (nzchar(x_lab_custom)) x_lab_custom else default_label(settings$x)
            y_t <- if (nzchar(y_lab_custom)) y_lab_custom else default_label(settings$y)
            leg_t <- if (nzchar(leg_lab_custom)) leg_lab_custom else group
            c(
                if (nzchar(group)) c(
                    "p <- ggplot(plot_df, aes(x = x_value, y = y_value, color = group)) +",
                    sprintf("    geom_point(size = %s, alpha = %s) +", r_code_quote(pt_size), r_code_quote(pt_alpha)),
                    discrete_scale("color"),
                    sprintf("    labs(x = %s, y = %s, color = %s) +", r_code_quote(x_t), r_code_quote(y_t), r_code_quote(leg_t))
                ) else c(
                    "p <- ggplot(plot_df, aes(x = x_value, y = y_value)) +",
                    sprintf("    geom_point(size = %s, alpha = %s, color = %s) +",
                            r_code_quote(pt_size), r_code_quote(pt_alpha), r_code_quote(fill_color)),
                    sprintf("    labs(x = %s, y = %s) +", r_code_quote(x_t), r_code_quote(y_t))
                ),
                if (isTRUE(settings$log_x)) '    scale_x_continuous(trans = "log1p") +',
                if (isTRUE(settings$log_y)) '    scale_y_continuous(trans = "log1p") +'
            )
        }
    )

    extra_labs <- c(
        if (nzchar(title_txt)) paste0("title = ", r_code_quote(title_txt)),
        if (nzchar(subtitle_txt)) paste0("subtitle = ", r_code_quote(subtitle_txt))
    )
    theme_lines <- c(
        sprintf("    %s +", r_code_theme_call(theme_name)),
        "    theme(",
        sprintf("        axis.text = element_text(size = %s),", r_code_quote(axis_size)),
        if (ang != 0) sprintf("        axis.text.x = element_text(angle = %s, hjust = 1, vjust = %s),",
                              r_code_quote(ang), r_code_quote(if (ang == 90) 0.5 else 1)),
        sprintf("        legend.position = %s", r_code_quote(leg_pos)),
        if (length(extra_labs)) "    ) +" else "    )",
        if (length(extra_labs)) sprintf("    labs(%s)", paste(extra_labs, collapse = ", "))
    )

    c(
        "# Pure ggplot2 figure — freely customize colors, geoms, facets, labels, and themes",
        geom_lines,
        theme_lines,
        "p",
        '# Optional high-res export: ggsave("scrna-studio-plot.pdf", p, width = 8, height = 5)'
    )
}

r_code_script <- function(workflow, settings, standalone = FALSE) {
    intro <- if (standalone) c(
        "# Run this script with Rscript SCRIPT.R PROJECT.rds.",
        "project <- scRNAStudio::open_count_project(commandArgs(trailingOnly = TRUE)[1L])",
        "studio_sample <- project$sample",
        if (workflow %in% c("integration", "label_transfer")) "reference_sample <- project$integration$reference",
        ""
    ) else c("# scRNA Studio provides obj, counts, metadata, and the original studio_sample.", "")
    script <- switch(workflow,
        qc = c(
            r_code_literal("qc", settings),
            "# Compute per-cell detected genes, counts, and mitochondrial fraction, then apply the draft cutoffs.",
            paste0("# ", seurat_tutorials[["qc"]]),
            "metrics <- scRNAStudio::evaluate_qc(studio_sample, qc)",
            "retained <- metrics$well[metrics$retained]",
            "# Build obj from the retained raw RNA counts and annotations.",
            "# https://satijalab.github.io/seurat-object/reference/CreateSeuratObject.html",
            "if (length(retained)) {",
            "    annotations <- studio_sample$wells",
            "    rownames(annotations) <- annotations$well",
            "    obj <- Seurat::CreateSeuratObject(studio_sample$counts[, retained, drop = FALSE],",
            "        project = studio_sample$name, meta.data = annotations[retained, , drop = FALSE])",
            "} else {",
            '    message("No cells pass these QC filters.")',
            "}",
            "head(metrics)"
        ),
        cell_filter = c(
            r_code_literal("qc", settings$qc),
            r_code_literal("cell_filter", settings$cell_filter),
            "# Evaluate post-QC well, metadata, and gene-expression filtering criteria.",
            "filter_result <- scRNAStudio::evaluate_cell_filter(studio_sample, qc, cell_filter)",
            "retained <- filter_result$wells$well[filter_result$wells$retained]",
            "if (length(retained)) {",
            "    annotations <- studio_sample$wells",
            "    rownames(annotations) <- annotations$well",
            "    obj <- Seurat::CreateSeuratObject(studio_sample$counts[, retained, drop = FALSE],",
            "        project = studio_sample$name, meta.data = annotations[retained, , drop = FALSE])",
            "} else {",
            '    message("No cells pass these post-QC filters.")',
            "}",
            "filter_result$counts"
        ),
        counts = c(
            r_code_literal("settings", settings),
            "# Read the selected RNA expression layer, then summarize expression and detection by group.",
            "# https://satijalab.github.io/seurat-object/reference/Layers.html",
            paste0("# ", seurat_tutorials[["commands"]]),
            "result <- do.call(scRNAStudio::query_gene_counts, c(list(sample = studio_sample), settings))",
            "result$summary"
        ),
        population = c(
            r_code_literal("settings", settings),
            "# Evaluate the AND, OR, and NOT clauses and summarize the target panel in matched cells.",
            paste0("# ", seurat_tutorials[["commands"]]),
            "result <- do.call(scRNAStudio::query_population, c(list(sample = studio_sample), settings))",
            "result$summary"
        ),
        bubble = c(
            "library(ggplot2)",
            r_code_literal("settings", settings$query),
            "# Calculate percent detected and mean expression using the selected group or gate.",
            paste0("# ", seurat_tutorials[["visualization"]]),
            "result <- do.call(scRNAStudio::bubble_plot_data, c(list(sample = studio_sample), settings))",
            "result$table",
            "",
            bubble_ggplot_lines(settings$figure)
        ),
        cell_plot = c(
            "library(ggplot2)",
            r_code_literal("settings", settings),
            "# Extract the plotted cell table using the active source, QC, and population rules.",
            paste0("# ", seurat_tutorials[["visualization"]]),
            'plot_object <- if (settings$source %in% c("clustering", "integration")) obj else NULL',
            "plot_result <- scRNAStudio::build_cell_plot(studio_sample, settings, plot_object)",
            "plot_df <- plot_result$table",
            "head(plot_df)",
            "",
            cell_plot_ggplot_lines(settings)
        ),
        clustering = c(
            r_code_literal("qc", settings$qc),
            r_code_literal("settings", settings$clustering),
            "# cluster_sample runs LogNormalize or SCTransform, optional multi-batch IntegrateLayers() (CCA/RPCA),",
            "# PCA, neighborhood graph, clustering, and UMAP using the supplied settings.",
            "# NormalizeData / SCTransform: https://satijalab.org/seurat/reference/sctransform",
            "# IntegrateLayers: https://satijalab.org/seurat/reference/integratelayers",
            "# FindVariableFeatures selects PCA inputs. https://satijalab.org/seurat/reference/findvariablefeatures",
            "# ScaleData centers and scales features. https://satijalab.org/seurat/reference/scaledata",
            "# RunPCA summarizes expression variation. https://satijalab.org/seurat/reference/runpca",
            "# FindNeighbors builds a graph. https://satijalab.org/seurat/reference/findneighbors",
            "# FindClusters detects communities. https://satijalab.org/seurat/reference/findclusters",
            "# RunUMAP embeds the selected PCs. https://satijalab.org/seurat/reference/runumap",
            paste0("# ", seurat_tutorials[["pca"]]),
            "obj <- do.call(scRNAStudio::cluster_sample, c(list(sample = studio_sample, qc = qc), settings))",
            if (standalone) 'saveRDS(obj, "seurat-object.rds")' else "obj"
        ),
        pseudobulk = c(
            "library(ggplot2)",
            r_code_literal("pb", settings),
            "# Aggregate raw RNA counts per biological replicate with Seurat::AggregateExpression(),",
            "# then compare conditions across replicate log2-CPM profiles.",
            paste0("# ", seurat_tutorials[["markers"]]),
            "res <- scRNAStudio::pseudobulk_de(",
            "    object = obj,",
            "    condition_col = pb$condition_col,",
            "    group_a = pb$group_a,",
            "    group_b = pb$group_b,",
            "    replicate_col = pb$replicate_col,",
            '    cluster_col = if (nzchar(pb$cluster_col)) pb$cluster_col else NULL,',
            '    cluster_value = if (nzchar(pb$cluster_value)) pb$cluster_value else NULL,',
            "    min_cells_per_rep = pb$min_cells_per_rep,",
            "    test = pb$test",
            ")",
            "head(res$table, 20)",
            "p <- scRNAStudio::plot_pseudobulk_volcano(res, fdr_cutoff = pb$fdr_cutoff, lfc_cutoff = pb$lfc_cutoff)",
            "p"
        ),
        integration = c(
            r_code_literal("settings", settings),
            'if (is.null(reference_sample)) stop("Open a reference dataset in Integration first.")',
            "# integrate_reference applies separate QC and aligns project + reference using CCA or RPCA anchors.",
            "# SelectIntegrationFeatures chooses shared features. https://satijalab.org/seurat/reference/selectintegrationfeatures",
            "# FindIntegrationAnchors matches cells between datasets. https://satijalab.org/seurat/reference/findintegrationanchors",
            "# IntegrateData uses those anchors to align datasets. https://satijalab.org/seurat/reference/integratedata",
            paste0("# ", seurat_tutorials[["integration"]]),
            "obj <- do.call(scRNAStudio::integrate_reference,",
            "               c(list(sample = studio_sample, reference = reference_sample), settings))",
            if (standalone) 'saveRDS(obj, "reference-integration.rds")' else "obj"
        ),
        label_transfer = c(
            r_code_literal("settings", settings),
            'if (is.null(reference_sample)) stop("Open a reference dataset in Integration first.")',
            "# transfer_reference_labels runs FindTransferAnchors() and MapQuery() / TransferData()",
            "# to project project cells onto the reference UMAP and predict cell-type labels.",
            paste0("# ", seurat_tutorials[["integration"]]),
            "transfer <- do.call(scRNAStudio::transfer_reference_labels,",
            "                    c(list(sample = studio_sample, reference = reference_sample), settings))",
            "transfer$summary",
            "obj <- transfer$query",
            'if ("ref.umap" %in% SeuratObject::Reductions(obj)) {',
            '    Seurat::DimPlot(obj, reduction = "ref.umap", group.by = "predicted.celltype", label = TRUE, repel = TRUE)',
            "}"
        ),
        stop("Unknown R Code workflow.", call. = FALSE)
    )
    paste(c(intro, script, ""), collapse = "\n")
}
