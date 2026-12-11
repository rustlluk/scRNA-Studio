#' Marker templates for common immune lineages
#'
#' @param species Human or Mouse gene-symbol casing.
#' @return Named list of editable boolean gates.
#' @export
population_presets <- function(species = "Human") {
    species <- match.arg(species, c("Human", "Mouse"))
    markers <- list("T cells" = c("CD3D", "CD3E"), "B cells" = c("CD19", "MS4A1"),
                    "Monocytes" = c("LST1", "LYZ"), "Cycling cells" = c("MKI67", "TOP2A"))
    if (species == "Mouse") {
        markers <- lapply(markers, function(genes) paste0(substr(genes, 1, 1), tolower(substring(genes, 2))))
    }
    lapply(markers, function(genes) list(required = character(), any_of = genes, forbidden = character()))
}

population_matches <- function(counts, well_ids, features, required, any_of, forbidden, threshold, missing) {
    clause <- function(genes, require_all = FALSE) {
        if (!length(genes)) return(rep(require_all, length(well_ids)))
        measured <- intersect(genes, features)
        positive <- if (length(measured)) {
            unname(Matrix::colSums(counts[measured, well_ids, drop = FALSE] > threshold))
        } else {
            integer(length(well_ids))
        }
        passes <- if (require_all) positive == length(measured) else positive > 0
        if (length(measured) < length(genes)) {
            if (missing == "Unresolved") {
                passes[passes == require_all] <- NA
            } else if (require_all && !length(measured)) {
                passes[] <- FALSE
            }
        }
        passes
    }
    clause(required, require_all = TRUE) & (!length(any_of) | clause(any_of)) & !clause(forbidden)
}

#' Evaluate a boolean gene gate and summarize targets
#'
#' @param sample Imported count sample.
#' @param required,any_of,forbidden Genes for AND, OR, and NOT clauses.
#' @param threshold Expression must exceed this nonnegative value.
#' @param stage,organ Optional filters for metadata in older checkpoints.
#' @param expression_gene Optional gene to report with each cell.
#' @param receptors Optional target panel to quantify within the gate.
#' @param qc Optional applied QC settings.
#' @param missing How to handle unavailable genes in the rules.
#' @param label Population name.
#' @param group_by Metadata column name, or an empty string for pooled counts.
#' @param filters Named list of allowed metadata values.
#' @param layer Counts or log-normalized data.
#' @param exclude Named list of excluded metadata values (including `well` for specific cells/wells).
#' @return Summary and per-cell results with missing genes and group row indices.
#' @export
query_population <- function(sample, required = character(), any_of = character(),
                             forbidden = character(), threshold = 0, stage = "All", organ = "All",
                             expression_gene = "", receptors = character(), qc = NULL,
                             missing = "Unresolved", label = "Population",
                             group_by = "", filters = list(), layer = "counts", exclude = list()) {
    required <- clean_genes(required)
    any_of <- clean_genes(any_of)
    forbidden <- clean_genes(forbidden)
    receptors <- clean_genes(receptors)
    expression_gene <- clean_genes(expression_gene)
    rules <- unique(c(required, any_of, forbidden))
    if (!length(c(rules, expression_gene, receptors))) {
        stop("Enter a gene rule, expression gene or receptor.", call. = FALSE)
    }
    if (length(expression_gene) > 1L) stop("Enter at most one expression gene.", call. = FALSE)
    check_detection_threshold(threshold)
    if (!is.character(label) || length(label) != 1L || is.na(label) || !nzchar(trimws(label))) {
        stop("Enter a population name.", call. = FALSE)
    }
    missing <- match.arg(missing, c("Unresolved", "Ignore missing rule genes"))
    wells <- population_scope(sample, stage, organ, qc, filters, exclude)
    genes <- unique(c(rules, expression_gene, receptors))
    matrix <- expression_matrix(sample, wells$well, genes, layer)
    features <- rownames(matrix)
    absent <- setdiff(genes, features)
    matched <- population_matches(matrix, wells$well, features, required, any_of, forbidden,
                                  threshold, missing)

    values <- function(gene) {
        if (!length(gene) || !gene %in% features) return(rep(NA_real_, nrow(wells)))
        as.numeric(matrix[gene, wells$well, drop = FALSE])
    }
    expression <- values(expression_gene)
    receptor_values <- stats::setNames(lapply(receptors, values), receptors)
    settings <- data.frame(population = trimws(label), required = paste(required, collapse = ", "),
                           any_of = paste(any_of, collapse = ", "), forbidden = paste(forbidden, collapse = ", "),
                           assay = "RNA", layer = layer, threshold = threshold, stage_filter = stage,
                           organ_filter = organ, missing_policy = missing, missing_genes = paste(absent, collapse = ", "),
                           expression_gene = paste(expression_gene, collapse = ""),
                           receptors = paste(receptors, collapse = ", "),
                           group_by = group_by,
                           metadata_filters = settings_text(c(filters, if (length(exclude)) list(exclude = exclude))),
                           applied_qc = settings_text(qc))

    groups <- list(Pooled = seq_len(nrow(wells)))
    if (nzchar(group_by)) groups <- c(groups, count_groups(wells, group_by))
    names(groups) <- make.unique(names(groups))
    summaries <- lapply(names(groups), function(group) {
        rows <- groups[[group]]
        base <- matched[rows]
        receptor_rows <- lapply(receptors, function(gene) {
            counts <- receptor_values[[gene]][rows]
            detected <- counts > threshold
            positives <- sum(base & detected, na.rm = TRUE)
            unresolved <- sum(is.na(base)) + sum(base %in% TRUE & is.na(detected))
            denominator <- sum(base, na.rm = TRUE)
            data.frame(measure = gene, denominator_type = "Population matches", denominator = denominator,
                       matched = positives, unresolved = unresolved,
                       percent = if (denominator && !unresolved) 100 * positives / denominator else NA_real_,
                       mean_positive_count = if (positives) mean(counts[which(base & detected)]) else NA_real_)
        })
        detected <- expression[rows] > threshold
        positive_values <- expression[rows][which(base & detected)]
        denominator <- length(rows)
        matches <- sum(base, na.rm = TRUE)
        unresolved <- sum(is.na(base))
        summary <- do.call(rbind, c(list(data.frame(
            measure = "Population", denominator_type = "Selected cells", denominator = denominator,
            matched = matches, unresolved = unresolved,
            percent = if (denominator && !unresolved) 100 * matches / denominator else NA_real_,
            mean_positive_count = if (length(positive_values)) mean(positive_values) else NA_real_
        )), receptor_rows))
        cbind(group = group, summary, settings[rep(1L, nrow(summary)), , drop = FALSE])
    })
    details <- cbind(table_metadata(wells, c(names(settings), "matched", "expression_count",
                                              paste0("count:", receptors))), matched = matched, expression_count = expression,
                     settings[rep(1L, nrow(wells)), , drop = FALSE])
    for (gene in receptors) details[[paste0("count:", gene)]] <- receptor_values[[gene]]
    list(summary = do.call(rbind, summaries), wells = details, missing_genes = absent, group_rows = groups)
}
