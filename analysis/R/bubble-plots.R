#' Summarize gene detection and mean expression for a dot plot
#'
#' @param sample Imported count sample.
#' @param genes Features to plot.
#' @param group_by Metadata column name, or an empty string for pooled cells.
#' @param gates Named list of populations, each containing one or more boolean gate components.
#' @param filters Named list of allowed metadata values.
#' @param qc Optional applied QC settings.
#' @param layer Counts or log-normalized data.
#' @param threshold Expression must exceed this nonnegative value.
#' @param overlap Count cells once per population or once per matching component.
#' @param missing How to handle unavailable genes in gate rules.
#' @param population Optional completed Population Gating settings used to restrict the plotted cells.
#' @param exclude Named list of excluded metadata values (including `well` for specific cells/wells).
#' @return Plot values, including denominators and missing genes.
#' @export
bubble_plot_data <- function(sample, genes, group_by = "", gates = NULL, filters = list(), qc = NULL,
                             layer = "data", threshold = 0, overlap = "Unique cells",
                             missing = "Unresolved", population = NULL, exclude = list()) {
    genes <- clean_genes(genes)
    if (!length(genes)) stop("Enter at least one plot gene.", call. = FALSE)
    check_detection_threshold(threshold)
    overlap <- match.arg(overlap, c("Unique cells", "Per component"))
    missing <- match.arg(missing, c("Unresolved", "Ignore missing rule genes"))
    wells <- population_scope(sample, qc = qc, filters = filters, exclude = exclude)
    selected <- plot_population_cells(sample, wells$well, population)
    wells <- wells[wells$well %in% selected, , drop = FALSE]
    gate_genes <- clean_genes(unlist(gates, use.names = FALSE))
    matrix <- expression_matrix(sample, wells$well, c(genes, gate_genes), layer)
    measured <- rownames(matrix)
    absent <- setdiff(c(genes, gate_genes), measured)

    groups <- if (is.null(gates)) {
        lapply(count_groups(wells, group_by), function(rows) list(rows = rows, unresolved = 0L))
    } else {
        check_labels(names(gates), "population")
        if (!length(gates) || is.null(names(gates)) || any(lengths(gates) == 0L)) {
            stop("Add at least one named population with a gate.", call. = FALSE)
        }
        lapply(gates, function(components) {
            matches <- lapply(components, function(gate) {
                population_matches(matrix, wells$well, measured, clean_genes(gate$required),
                                   clean_genes(gate$any_of), clean_genes(gate$forbidden), threshold, missing)
            })
            if (overlap == "Unique cells") matches <- list(Reduce('|', matches))
            list(rows = unlist(lapply(matches, which), use.names = FALSE),
                 unresolved = sum(vapply(matches, function(x) sum(is.na(x)), integer(1L))))
        })
    }
    if (!length(groups)) stop("No groups match the selected metadata filters.", call. = FALSE)
    table <- do.call(rbind, lapply(seq_along(groups), function(i) {
        group <- groups[[i]]
        denominator <- length(group$rows)
        do.call(rbind, lapply(genes, function(gene) {
            present <- gene %in% measured
            values <- if (present) as.numeric(matrix[gene, group$rows, drop = FALSE]) else numeric()
            positive <- if (present) sum(values > threshold) else NA_integer_
            known <- present && denominator > 0L && group$unresolved == 0L
            data.frame(population = names(groups)[i], gene = gene, measured = present,
                       numerator = positive, denominator = denominator, unresolved = group$unresolved,
                       percent = if (known) 100 * positive / denominator else NA_real_,
                       mean_expression = if (known) mean(values) else NA_real_,
                       layer = layer, threshold = threshold, group_by = group_by, overlap = overlap,
                       metadata_filters = settings_text(c(filters, if (length(exclude)) list(exclude = exclude))),
                       applied_qc = settings_text(qc))
        }))
    }))
    list(table = table, missing_genes = unique(absent))
}
