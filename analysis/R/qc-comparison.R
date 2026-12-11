#' Compare cell retention under two QC configurations
#'
#' @param sample Imported count sample.
#' @param filter_a,filter_b QC settings as accepted by evaluate_qc().
#' @param group_by Optional metadata column for retention summaries.
#' @param genes Optional genes for detection summaries among retained cells.
#' @param gate Optional list of required, any_of, and forbidden genes.
#' @return Group retention, per-cell transitions, and optional detection results.
#' @export
compare_qc <- function(sample, filter_a, filter_b, group_by = "", genes = character(), gate = NULL) {
    a <- evaluate_qc(sample, filter_a)
    b <- evaluate_qc(sample, filter_b)
    cells <- table_metadata(sample$wells, c("retained_a", "retained_b", "transition"))
    cells$retained_a <- cells$well %in% a$well[a$retained]
    cells$retained_b <- cells$well %in% b$well[b$retained]
    states <- c("Neither", "A only", "B only", "Both")
    cells$transition <- states[1L + cells$retained_a + 2L * cells$retained_b]
    groups <- list(Overall = seq_len(nrow(cells)))
    if (nzchar(group_by)) groups <- c(groups, count_groups(sample$wells, group_by))
    names(groups) <- make.unique(names(groups))
    summary <- do.call(rbind, lapply(seq_along(groups), function(i) {
        rows <- groups[[i]]
        status <- cells$transition[rows]
        data.frame(group = names(groups)[i], total = length(rows), retained_a = sum(cells$retained_a[rows]),
                   retained_b = sum(cells$retained_b[rows]), both = sum(status == "Both"),
                   a_only = sum(status == "A only"), b_only = sum(status == "B only"),
                   neither = sum(status == "Neither"))
    }))

    detection <- function(settings, profile) {
        genes <- clean_genes(genes)
        if (!length(genes) && is.null(gate)) return(NULL)
        rows <- if (length(genes)) {
            summary <- query_gene_counts(sample, genes, group_by = group_by, qc = settings)$summary
            data.frame(profile = profile, group = summary$group, measure = "Gene detected", target = summary$gene,
                       tested = summary$wells_tested, positive = summary$positive_wells,
                       unresolved = ifelse(summary$status == "Missing gene", summary$wells_tested, 0L),
                       percent = summary$positive_percent)
        }
        if (!is.null(gate)) {
            summary <- query_population(sample, required = gate$required, any_of = gate$any_of,
                                        forbidden = gate$forbidden, group_by = group_by, qc = settings)$summary
            rows <- rbind(rows, data.frame(profile = profile, group = summary$group, measure = "Population matched",
                                           target = "Custom gate", tested = summary$denominator,
                                           positive = summary$matched, unresolved = summary$unresolved,
                                           percent = summary$percent))
        }
        rows
    }
    list(retention = summary, cells = cells, detection = rbind(detection(filter_a, "A"), detection(filter_b, "B")))
}
