utils::globalVariables(c("gene", "log2FC", "neg_log10_fdr", "status"))

#' Pseudobulk differential expression across biological replicates
#'
#' Aggregates raw RNA counts per biological replicate (and optionally within a
#' specific cluster or cell type) using \code{Seurat::AggregateExpression()},
#' transforms replicate libraries to log2-CPM, and compares two conditions
#' across replicate profiles to avoid single-cell pseudoreplication.
#'
#' @param object A clustered or annotated Seurat object with an RNA counts layer.
#' @param condition_col Metadata column containing the experimental condition.
#' @param group_a Name of the target / numerator condition in \code{condition_col}.
#' @param group_b Name of the reference / baseline condition in \code{condition_col}.
#' @param replicate_col Metadata column identifying biological replicates (e.g., \code{subject_id} or \code{sample}).
#' @param cluster_col Optional metadata column for subsetting to one cell type or cluster.
#' @param cluster_value Optional value in \code{cluster_col} to restrict the comparison to.
#' @param min_cells_per_rep Minimum cells required for a replicate to be included.
#' @param test Statistical test across replicate log2-CPM profiles: \code{"t"} (Welch t-test) or \code{"wilcox"}.
#' @param min_replicates Minimum qualifying replicates required in each condition (default \code{2L}).
#' @param min_total_counts Minimum summed raw counts across included replicates for a gene to be tested.
#' @return A list with \code{table} (ranked DE results), \code{replicates} (per-replicate cell and UMI summary),
#'   and \code{settings}.
#' @export
pseudobulk_de <- function(object, condition_col, group_a, group_b, replicate_col,
                          cluster_col = NULL, cluster_value = NULL,
                          min_cells_per_rep = 3L, test = c("t", "wilcox"),
                          min_replicates = 2L, min_total_counts = 10L) {
    if (!inherits(object, "Seurat")) {
        stop("Pseudobulk DE requires a Seurat object.", call. = FALSE)
    }
    test <- match.arg(test)
    meta <- object[[]]
    for (col in c(condition_col, replicate_col)) {
        if (!is.character(col) || length(col) != 1L || !nzchar(col) || !col %in% colnames(meta)) {
            stop(sprintf("Metadata column '%s' is not available in the clustered object.", col %||% ""), call. = FALSE)
        }
    }
    if (!is.character(group_a) || length(group_a) != 1L || !nzchar(group_a) ||
        !is.character(group_b) || length(group_b) != 1L || !nzchar(group_b) ||
        identical(group_a, group_b)) {
        stop("Choose two distinct condition groups to compare.", call. = FALSE)
    }

    keep <- rep(TRUE, nrow(meta))
    if (!is.null(cluster_col) && nzchar(cluster_col) && !is.null(cluster_value) && nzchar(cluster_value)) {
        if (!cluster_col %in% colnames(meta)) {
            stop(sprintf("Subset column '%s' is not available in the clustered object.", cluster_col), call. = FALSE)
        }
        keep <- keep & (as.character(meta[[cluster_col]]) %in% as.character(cluster_value))
    }
    cond_vals <- as.character(meta[[condition_col]])
    rep_vals <- as.character(meta[[replicate_col]])
    keep <- keep & (cond_vals %in% c(group_a, group_b)) & !is.na(rep_vals) & nzchar(trimws(rep_vals))
    if (!any(keep)) {
        stop("No cells match the selected condition, replicate, and subset filters.", call. = FALSE)
    }

    sub_cells <- rownames(meta)[keep]
    sub_obj <- object[, sub_cells]
    if (inherits(sub_obj[["RNA"]], "Assay5")) {
        sub_obj <- SeuratObject::JoinLayers(sub_obj, assay = "RNA")
    }
    sub_meta <- sub_obj[[]]
    # Prefix with "pb_" so Seurat::AggregateExpression() never prepends "g" to numeric condition names
    pb_key <- paste0("pb_", as.character(sub_meta[[condition_col]]), "___", as.character(sub_meta[[replicate_col]]))
    sub_obj$studio_pb_key <- pb_key
    cell_counts <- table(pb_key)
    valid_keys <- names(cell_counts)[as.integer(cell_counts) >= as.integer(min_cells_per_rep)]
    if (!length(valid_keys)) {
        stop(sprintf("No replicates have at least %d cells in this subset.", as.integer(min_cells_per_rep)),
             call. = FALSE)
    }
    sub_obj <- sub_obj[, sub_obj$studio_pb_key %in% valid_keys]
    key_meta <- unique(data.frame(
        pb_key = sub_obj$studio_pb_key,
        condition = as.character(sub_obj[[]][[condition_col]]),
        replicate = as.character(sub_obj[[]][[replicate_col]]),
        stringsAsFactors = FALSE
    ))
    key_meta$cells <- as.integer(table(sub_obj$studio_pb_key)[key_meta$pb_key])
    n_a <- sum(key_meta$condition == group_a)
    n_b <- sum(key_meta$condition == group_b)
    if (n_a < min_replicates || n_b < min_replicates) {
        stop(sprintf(
            "Pseudobulk DE requires at least %d replicates per condition with >= %d cells (%s has %d, %s has %d).",
            as.integer(min_replicates), as.integer(min_cells_per_rep), group_a, n_a, group_b, n_b
        ), call. = FALSE)
    }

    agg <- suppressMessages(Seurat::AggregateExpression(
        sub_obj, assays = "RNA", group.by = "studio_pb_key", return.seurat = FALSE
    ))
    pb_mat <- as.matrix(agg[["RNA"]])
    # AggregateExpression replaces underscores with dashes in group names; match cleanly
    norm_key <- function(x) gsub("_", "-", x, fixed = TRUE)
    col_match <- match(norm_key(key_meta$pb_key), norm_key(colnames(pb_mat)))
    if (anyNA(col_match)) {
        # Direct exact match fallback
        col_match <- match(key_meta$pb_key, colnames(pb_mat))
    }
    if (anyNA(col_match)) {
        stop("Could not align aggregated pseudobulk columns to replicate metadata.", call. = FALSE)
    }
    pb_mat <- pb_mat[, col_match, drop = FALSE]
    colnames(pb_mat) <- key_meta$pb_key
    key_meta$total_counts <- as.numeric(colSums(pb_mat))

    # Filter low-count genes and compute log2-CPM
    keep_genes <- rowSums(pb_mat) >= as.numeric(min_total_counts)
    pb_mat <- pb_mat[keep_genes, , drop = FALSE]
    if (!nrow(pb_mat)) {
        stop("No genes passed the minimum summed count filter across replicates.", call. = FALSE)
    }
    lib_sizes <- pmax(1, colSums(pb_mat))
    log_cpm <- log2(sweep(pb_mat, 2L, lib_sizes, "/") * 1e6 + 1)

    idx_a <- which(key_meta$condition == group_a)
    idx_b <- which(key_meta$condition == group_b)
    genes <- rownames(log_cpm)
    mean_a <- rowMeans(log_cpm[, idx_a, drop = FALSE])
    mean_b <- rowMeans(log_cpm[, idx_b, drop = FALSE])
    lfc <- mean_a - mean_b

    pvals <- vapply(seq_len(nrow(log_cpm)), function(i) {
        va <- as.numeric(log_cpm[i, idx_a])
        vb <- as.numeric(log_cpm[i, idx_b])
        if (stats::sd(c(va, vb)) == 0) return(1)
        if (test == "t") {
            if (stats::sd(va) == 0 && stats::sd(vb) == 0) return(1)
            tryCatch(stats::t.test(va, vb, var.equal = FALSE)$p.value, error = function(e) 1)
        } else {
            tryCatch(suppressWarnings(stats::wilcox.test(va, vb, exact = FALSE)$p.value), error = function(e) 1)
        }
    }, numeric(1L))
    pvals[!is.finite(pvals)] <- 1
    fdr <- stats::p.adjust(pvals, method = "BH")

    tbl <- data.frame(
        gene = genes,
        log2FC = round(lfc, 4L),
        mean_log2CPM_A = round(mean_a, 4L),
        mean_log2CPM_B = round(mean_b, 4L),
        total_counts = as.numeric(rowSums(pb_mat)),
        p_val = pvals,
        p_val_adj = fdr,
        stringsAsFactors = FALSE
    )
    tbl <- tbl[order(tbl$p_val_adj, tbl$p_val, -abs(tbl$log2FC)), , drop = FALSE]
    rownames(tbl) <- NULL

    rep_summary <- key_meta[, c("replicate", "condition", "cells", "total_counts"), drop = FALSE]
    rep_summary <- rep_summary[order(rep_summary$condition, rep_summary$replicate), , drop = FALSE]
    rownames(rep_summary) <- NULL

    list(
        table = tbl,
        replicates = rep_summary,
        settings = list(
            condition_col = condition_col,
            group_a = group_a,
            group_b = group_b,
            replicate_col = replicate_col,
            cluster_col = cluster_col %||% "",
            cluster_value = cluster_value %||% "",
            min_cells_per_rep = as.integer(min_cells_per_rep),
            test = test
        )
    )
}

#' Plot a volcano plot for pseudobulk differential expression results
#'
#' @param result Output list returned by \code{pseudobulk_de()}.
#' @param fdr_cutoff Adjusted p-value threshold for highlighting significant genes.
#' @param lfc_cutoff Absolute log2 fold-change threshold for highlighting genes.
#' @param top_n Number of top significant genes to label on the plot.
#' @param title Optional custom plot title.
#' @return A ggplot object.
#' @export
plot_pseudobulk_volcano <- function(result, fdr_cutoff = 0.05, lfc_cutoff = 0.5,
                                    top_n = 12L, title = "") {
    df <- result$table
    if (!is.data.frame(df) || !nrow(df)) {
        stop("No pseudobulk results to plot.", call. = FALSE)
    }
    df$neg_log10_fdr <- -log10(pmax(df$p_val_adj, 1e-300))
    df$status <- ifelse(
        df$p_val_adj <= fdr_cutoff & df$log2FC >= lfc_cutoff, "Up in A",
        ifelse(df$p_val_adj <= fdr_cutoff & df$log2FC <= -lfc_cutoff, "Up in B", "Not significant")
    )
    lbl_a <- result$settings$group_a %||% "Group A"
    lbl_b <- result$settings$group_b %||% "Group B"
    df$status <- factor(
        ifelse(df$status == "Up in A", paste("Up in", lbl_a),
               ifelse(df$status == "Up in B", paste("Up in", lbl_b), "Not significant")),
        levels = c(paste("Up in", lbl_a), paste("Up in", lbl_b), "Not significant")
    )
    cols <- stats::setNames(
        c("#dc2626", "#2563eb", "#94a3b8"),
        c(paste("Up in", lbl_a), paste("Up in", lbl_b), "Not significant")
    )
    top_df <- utils::head(df[df$status != "Not significant", , drop = FALSE], as.integer(top_n))
    plot_title <- if (nzchar(trimws(title %||% ""))) title else {
        sprintf("Pseudobulk DE: %s vs %s", lbl_a, lbl_b)
    }
    p <- ggplot2::ggplot(df, ggplot2::aes(x = log2FC, y = neg_log10_fdr, color = status)) +
        ggplot2::geom_point(size = 1.6, alpha = 0.75) +
        ggplot2::geom_vline(xintercept = c(-lfc_cutoff, lfc_cutoff), linetype = "dashed", color = "#64748b", linewidth = 0.4) +
        ggplot2::geom_hline(yintercept = -log10(fdr_cutoff), linetype = "dashed", color = "#64748b", linewidth = 0.4) +
        ggplot2::scale_color_manual(values = cols) +
        ggplot2::theme_minimal() +
        ggplot2::labs(
            title = plot_title,
            x = sprintf("log2 fold-change (%s / %s)", lbl_a, lbl_b),
            y = "-log10(adjusted p-value)",
            color = NULL
        )
    if (nrow(top_df)) {
        p <- p + ggrepel::geom_text_repel(
            data = top_df, ggplot2::aes(label = gene),
            size = 3.2, max.overlaps = 20L, show.legend = FALSE
        )
    }
    p
}
