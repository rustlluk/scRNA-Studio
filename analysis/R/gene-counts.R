clean_genes <- function(genes) {
    genes <- trimws(as.character(genes))
    unique(genes[!is.na(genes) & nzchar(genes)])
}

check_detection_threshold <- function(threshold) {
    if (length(threshold) != 1L || !is.numeric(threshold) || !is.finite(threshold) || threshold < 0) {
        stop("Enter a nonnegative expression threshold.", call. = FALSE)
    }
}

expression_matrix <- function(sample, wells, genes, layer) {
    layer <- match.arg(layer, c("counts", "data"))
    counts <- sample$counts[intersect(genes, rownames(sample$counts)), wells, drop = FALSE]
    if (layer == "counts" || !nrow(counts) || !ncol(counts)) return(counts)
    totals <- Matrix::colSums(sample$counts[, wells, drop = FALSE])
    normalized <- counts %*% Matrix::Diagonal(x = 10000 / pmax(1, totals))
    dimnames(normalized) <- dimnames(counts)
    log1p(normalized)
}

population_scope <- function(sample, stage = "All", organ = "All", qc = NULL, filters = list(), exclude = list()) {
    wells <- select_count_wells(sample$wells, stage, organ, filters, exclude)
    if (!is.null(qc)) {
        filtered <- evaluate_qc(sample, qc)
        wells <- wells[wells$well %in% filtered$well[filtered$retained], , drop = FALSE]
    }
    wells
}

#' Summarize gene detection across selected cells
#'
#' @param sample Imported count sample.
#' @param genes Gene names.
#' @param threshold Expression must exceed this nonnegative value.
#' @param stage,organ Optional filters for metadata in older checkpoints.
#' @param group_by Metadata column name, or an empty string for pooled counts.
#' @param filters Named list of allowed metadata values.
#' @param exclude Named list of excluded metadata values (including `well` for specific cells/wells).
#' @param layer Counts or log-normalized data.
#' @param qc Optional QC settings to apply before counting.
#' @return Summary and per-cell expression tables.
#' @export
query_gene_counts <- function(sample, genes, threshold = 0, stage = "All", organ = "All",
                              group_by = "", filters = list(), layer = "counts", qc = NULL,
                              exclude = list()) {
    genes <- clean_genes(genes)
    if (!length(genes)) stop("Enter at least one gene.", call. = FALSE)
    check_detection_threshold(threshold)
    wells <- population_scope(sample, stage, organ, qc, filters, exclude)
    groups <- count_groups(wells, group_by)
    if (!length(groups)) groups <- list(Selected = integer())
    matrix <- expression_matrix(sample, wells$well, genes, layer)

    summaries <- details <- list()
    for (gene in genes) {
        present <- gene %in% rownames(matrix)
        for (group in names(groups)) {
            rows <- groups[[group]]
            selected <- wells[rows, , drop = FALSE]
            n <- nrow(selected)
            counts <- if (present) as.numeric(matrix[gene, rows, drop = FALSE]) else rep(NA_real_, n)
            positive <- counts > threshold
            settings <- data.frame(gene = gene, group = group, threshold = threshold, stage = stage,
                                   organ_filter = organ, group_by = group_by, layer = layer,
                                   metadata_filters = settings_text(c(filters, if (length(exclude)) list(exclude = exclude))),
                                   applied_qc = settings_text(qc))
            summaries[[length(summaries) + 1L]] <- cbind(settings, data.frame(
                status = if (present) "Measured" else "Missing gene", wells_tested = n,
                total_count = if (present) sum(counts) else NA_real_,
                positive_wells = if (present) sum(positive) else NA_integer_,
                positive_percent = if (present && n > 0) 100 * sum(positive) / n else NA_real_,
                positive_count = if (present) sum(counts[positive]) else NA_real_
            ))
            details[[length(details) + 1L]] <- cbind(settings[rep(1L, n), , drop = FALSE],
                table_metadata(selected, c(names(settings), "count", "positive")),
                data.frame(count = counts, positive = positive))
        }
    }
    list(summary = do.call(rbind, summaries), wells = do.call(rbind, details))
}
