qc_counts <- function(sample, wells) sample$counts[, wells, drop = FALSE]

non_sample_well_flag <- function(wells) {
    flagged <- rep(FALSE, nrow(wells))
    if ("well_type" %in% names(wells)) {
        wt <- tolower(trimws(as.character(wells$well_type)))
        flagged <- flagged | (!is.na(wt) & wt %in% c(
            "empty", "blank", "negative control", "positive control", "control", "excluded", "exclude"
        ))
    }
    if ("qc_exclude" %in% names(wells)) {
        qe <- tolower(trimws(as.character(wells$qc_exclude)))
        flagged <- flagged | (!is.na(qe) & qe %in% c("true", "t", "yes", "y", "1", "exclude", "excluded"))
    }
    flagged
}

evaluate_gene_rule_set <- function(sample, well_ids, genes, layer = "counts", threshold = 0, mode = "any") {
    genes <- clean_genes(genes)
    mode <- match.arg(mode, c("any", "all"))
    check_detection_threshold(threshold)
    if (!length(well_ids)) return(logical(0L))
    if (!length(genes)) return(rep(FALSE, length(well_ids)))
    measured <- intersect(genes, rownames(sample$counts))
    if (mode == "all" && length(measured) < length(genes)) {
        return(rep(FALSE, length(well_ids)))
    }
    if (!length(measured)) return(rep(FALSE, length(well_ids)))
    mat <- expression_matrix(sample, well_ids, measured, layer)
    hits <- unname(Matrix::colSums(mat > threshold))
    if (mode == "all") hits == length(measured) else hits > 0L
}

#' Calculate cell quality-control metrics
#'
#' @param sample Imported count sample.
#' @param stage,organ Optional filters for metadata in older checkpoints.
#' @param excluded_genes Genes whose detection flags a cell for exclusion.
#' @param filters Named list of allowed metadata values.
#' @param exclude_non_sample Flag cells marked Empty, Blank, Control, or qc_exclude for exclusion.
#' @param exclude Named list of excluded metadata values (including `well` for specific cells/wells).
#' @param gene_filter Optional post-QC gene expression filter settings (`exclude_genes`, `require_genes`, layers, thresholds, modes).
#' @return A data frame of selected cells and their detected genes, raw counts, and mitochondrial percentage.
#' @export
qc_metrics <- function(sample, stage = "All", organ = "All", excluded_genes = character(), filters = list(),
                       exclude_non_sample = FALSE, exclude = list(), gene_filter = NULL) {
    wells <- sample$wells
    wells <- select_count_wells(wells, stage, organ, filters, exclude)
    counts <- qc_counts(sample, wells$well)

    total <- Matrix::colSums(counts)
    mitochondrial <- grepl("^mt-", rownames(counts), ignore.case = TRUE)
    percent_mito <- rep(NA_real_, ncol(counts))
    if (any(mitochondrial)) {
        nonzero <- total > 0
        percent_mito[nonzero] <- 100 *
            Matrix::colSums(counts[mitochondrial, nonzero, drop = FALSE]) / total[nonzero]
    }
    result <- data.frame(wells, detected_genes = unname(Matrix::colSums(counts > 0)),
                         total_counts = unname(total), percent_mito = percent_mito)
    if (length(excluded_genes)) {
        genes <- intersect(excluded_genes, rownames(counts))
        result$marker_excluded <- unname(Matrix::colSums(counts[genes, , drop = FALSE] > 0)) > 0
    }
    if (isTRUE(exclude_non_sample)) {
        result$non_sample_excluded <- non_sample_well_flag(wells)
    }
    if (is.list(gene_filter)) {
        ex_genes <- clean_genes(gene_filter$exclude_genes)
        if (length(ex_genes)) {
            result$gene_filter_excluded <- evaluate_gene_rule_set(
                sample, wells$well, ex_genes,
                layer = if (is.null(gene_filter$exclude_layer)) "counts" else gene_filter$exclude_layer,
                threshold = if (is.null(gene_filter$exclude_threshold)) 0 else gene_filter$exclude_threshold,
                mode = if (is.null(gene_filter$exclude_mode)) "any" else gene_filter$exclude_mode
            )
        }
        req_genes <- clean_genes(gene_filter$require_genes)
        if (length(req_genes)) {
            matched_req <- evaluate_gene_rule_set(
                sample, wells$well, req_genes,
                layer = if (is.null(gene_filter$require_layer)) "counts" else gene_filter$require_layer,
                threshold = if (is.null(gene_filter$require_threshold)) 0 else gene_filter$require_threshold,
                mode = if (is.null(gene_filter$require_mode)) "all" else gene_filter$require_mode
            )
            result$gene_filter_missing_required <- !matched_req
        }
    }
    result
}

#' Flag cells that pass QC thresholds
#'
#' @param metrics A cell metrics data frame from qc_metrics().
#' @param min_features,max_features Minimum and maximum genes detected per cell.
#' @param min_counts,max_counts Minimum and maximum total raw counts per cell.
#' @param max_mito Maximum mitochondrial percentage. A value of 100 disables this filter unless mito_strict is enabled.
#' @param mito_strict Use an exclusive mitochondrial upper bound.
#' @return The metrics with a logical retained column.
#' @export
filter_qc <- function(metrics, min_features = 1, max_features = Inf,
                      min_counts = 1, max_counts = Inf, max_mito = 100, mito_strict = FALSE) {
    valid_range <- function(minimum, maximum) {
        is.numeric(minimum) && length(minimum) == 1L && is.finite(minimum) &&
            minimum >= 0 && is.numeric(maximum) && length(maximum) == 1L &&
            !is.na(maximum) && maximum >= minimum
    }
    if (!valid_range(min_features, max_features) || !valid_range(min_counts, max_counts)) {
        stop("Enter nonnegative count limits with each maximum at least its minimum.", call. = FALSE)
    }
    if (!is.numeric(max_mito) || length(max_mito) != 1L ||
        !is.finite(max_mito) || max_mito < 0 || max_mito > 100) {
        stop("Enter a mitochondrial percentage between 0 and 100.", call. = FALSE)
    }
    use_mito <- max_mito < 100 || isTRUE(mito_strict)
    if (use_mito && !any(is.finite(metrics$percent_mito))) {
        stop("Mitochondrial percentages are unavailable for this selection.", call. = FALSE)
    }

    mito_pass <- if (!use_mito) TRUE else if (isTRUE(mito_strict)) {
        !is.na(metrics$percent_mito) & metrics$percent_mito < max_mito
    } else {
        !is.na(metrics$percent_mito) & metrics$percent_mito <= max_mito
    }
    metrics$retained <- with(metrics,
        detected_genes >= min_features & detected_genes <= max_features &
        total_counts >= min_counts & total_counts <= max_counts &
        mito_pass
    )
    if (!is.null(metrics$marker_excluded)) metrics$retained <- metrics$retained & !metrics$marker_excluded
    if (!is.null(metrics$non_sample_excluded)) metrics$retained <- metrics$retained & !metrics$non_sample_excluded
    if (!is.null(metrics$gene_filter_excluded)) metrics$retained <- metrics$retained & !metrics$gene_filter_excluded
    if (!is.null(metrics$gene_filter_missing_required)) {
        metrics$retained <- metrics$retained & !metrics$gene_filter_missing_required
    }
    metrics
}

#' Evaluate a saved QC configuration
#'
#' @param sample Imported count sample.
#' @param settings QC arguments including thresholds, metadata filters, exclusion genes, and optional skipping of unavailable mitochondrial metrics.
#' @return Cell metrics and retention flags, with a mito_filter_skipped attribute when applicable.
#' @export
evaluate_qc <- function(sample, settings) {
    metrics <- qc_metrics(sample, stage = if (is.null(settings$stage)) "All" else settings$stage,
                          organ = if (is.null(settings$organ)) "All" else settings$organ,
                          excluded_genes = settings$excluded_genes, filters = settings$filters,
                          exclude_non_sample = isTRUE(settings$exclude_non_sample),
                          exclude = if (is.null(settings$exclude)) list() else settings$exclude,
                          gene_filter = settings$gene_filter)
    skip_mito <- isTRUE(settings$skip_missing_mito) &&
        (settings$max_mito < 100 || isTRUE(settings$mito_strict)) &&
        !any(is.finite(metrics$percent_mito))
    filtered <- filter_qc(metrics, settings$min_features, settings$max_features,
                          settings$min_counts, settings$max_counts,
                          if (skip_mito) 100 else settings$max_mito,
                          !skip_mito && isTRUE(settings$mito_strict))
    if (skip_mito) attr(filtered, "mito_filter_skipped") <- TRUE
    filtered
}

#' Combine Step 2 QC settings with Step 3 post-QC cell/well filtering settings
#'
#' @param qc Optional applied QC settings from Quality Control.
#' @param cell_filter Optional post-QC well/metadata/gene filter settings.
#' @return Combined QC/filter settings list suitable for downstream functions, or `NULL`.
#' @export
combine_qc_filter <- function(qc = NULL, cell_filter = NULL) {
    if (is.null(cell_filter)) return(qc)
    use_qc <- if (is.null(cell_filter$use_qc)) TRUE else isTRUE(cell_filter$use_qc)
    base <- if (use_qc && !is.null(qc)) qc else {
        list(stage = "All", organ = "All", filters = list(),
             min_features = 0, max_features = Inf,
             min_counts = 0, max_counts = Inf, max_mito = 100)
    }
    filters <- if (is.list(base$filters)) base$filters else list()
    if (is.list(cell_filter$filters) && length(cell_filter$filters)) {
        for (col in names(cell_filter$filters)) {
            vals <- as.character(cell_filter$filters[[col]])
            filters[[col]] <- if (col %in% names(filters)) intersect(as.character(filters[[col]]), vals) else vals
        }
    }
    base$filters <- filters
    merged_ex <- merge_exclusions(if (is.list(base$exclude)) base$exclude else list(),
                                  if (is.list(cell_filter$exclude)) cell_filter$exclude else list())
    if (length(merged_ex)) base$exclude <- merged_ex else base$exclude <- NULL
    gf <- cell_filter$gene_filter
    if (is.list(gf) && (length(clean_genes(gf$exclude_genes)) || length(clean_genes(gf$require_genes)))) {
        base$gene_filter <- gf
    } else {
        base$gene_filter <- NULL
    }
    base
}

#' Evaluate post-QC well and cell filter criteria with per-step reasons
#'
#' @param sample Imported count sample.
#' @param qc Optional applied QC settings.
#' @param cell_filter Optional post-QC well/metadata/gene filter settings.
#' @return A list with per-cell retention flags, reason breakdowns, and counts.
#' @export
evaluate_cell_filter <- function(sample, qc = NULL, cell_filter = NULL) {
    wells <- sample$wells
    n <- nrow(wells)
    use_qc <- if (is.null(cell_filter$use_qc)) TRUE else isTRUE(cell_filter$use_qc)
    all_metrics <- qc_metrics(sample)
    qc_keep <- rep(TRUE, n)
    if (use_qc && !is.null(qc)) {
        qc_eval <- evaluate_qc(sample, qc)
        qc_keep <- wells$well %in% qc_eval$well[qc_eval$retained]
    }
    cf_filters <- if (is.list(cell_filter$filters)) cell_filter$filters else list()
    cf_exclude <- if (is.list(cell_filter$exclude)) cell_filter$exclude else list()
    keep_meta <- if (length(cf_filters)) {
        wells$well %in% select_count_wells(wells, filters = cf_filters)$well
    } else rep(TRUE, n)
    pass_exclude <- if (length(cf_exclude)) {
        wells$well %in% select_count_wells(wells, exclude = cf_exclude)$well
    } else rep(TRUE, n)

    gf <- if (is.list(cell_filter$gene_filter)) cell_filter$gene_filter else list()
    ex_genes <- clean_genes(gf$exclude_genes)
    req_genes <- clean_genes(gf$require_genes)
    excluded_by_gene <- if (length(ex_genes)) {
        evaluate_gene_rule_set(
            sample, wells$well, ex_genes,
            layer = if (is.null(gf$exclude_layer)) "counts" else gf$exclude_layer,
            threshold = if (is.null(gf$exclude_threshold)) 0 else gf$exclude_threshold,
            mode = if (is.null(gf$exclude_mode)) "any" else gf$exclude_mode
        )
    } else rep(FALSE, n)
    failed_require_gene <- if (length(req_genes)) {
        !evaluate_gene_rule_set(
            sample, wells$well, req_genes,
            layer = if (is.null(gf$require_layer)) "counts" else gf$require_layer,
            threshold = if (is.null(gf$require_threshold)) 0 else gf$require_threshold,
            mode = if (is.null(gf$require_mode)) "all" else gf$require_mode
        )
    } else rep(FALSE, n)

    step3_keep <- keep_meta & pass_exclude & !excluded_by_gene & !failed_require_gene
    retained <- qc_keep & step3_keep

    out <- all_metrics
    out$passed_qc <- qc_keep
    out$failed_metadata_keep <- !keep_meta
    out$excluded_metadata_or_well <- !pass_exclude
    out$excluded_by_gene <- excluded_by_gene
    out$failed_gene_require <- failed_require_gene
    out$removed_by_filter <- qc_keep & !step3_keep
    out$retained <- retained

    list(
        wells = out,
        counts = list(
            total = n,
            starting = sum(qc_keep),
            removed_total = sum(qc_keep & !step3_keep),
            removed_metadata_or_well = sum(qc_keep & (!pass_exclude | !keep_meta)),
            removed_gene_exclude = sum(qc_keep & excluded_by_gene),
            removed_gene_require = sum(qc_keep & failed_require_gene),
            retained = sum(retained)
        )
    )
}

#' Gene presets for post-QC well and cell filtering
#'
#' @param species Human or Mouse gene-symbol casing.
#' @param features Optional character vector of feature names from a count matrix to match against.
#' @return A named list of filtering preset definitions (`label`, `description`, `genes`, `canonical_genes`, `mode`, `layer`, `threshold`).
#' @export
cell_filter_presets <- function(species = "Human", features = NULL) {
    species <- match.arg(species, c("Human", "Mouse"))
    defs <- if (species == "Human") {
        list(
            y_rna = list(
                label = "Y RNAs (RNY1, RNY3, RNY4, RNY5\u2026)",
                description = "Small non-coding Ro60-associated Y RNAs and Y RNA pseudogenes (often ambient or contaminant transcripts).",
                genes = c("RNY1", "RNY3", "RNY4", "RNY5"),
                pattern = "^RNY[0-9]+(P[0-9]+)?$",
                mode = "any", layer = "counts", threshold = 0
            ),
            y_chromosome = list(
                label = "Y-chromosome (male) genes",
                description = "Y-linked transcripts for separating or discarding male cells in pooled or sex-mismatched samples.",
                genes = c("RPS4Y1", "DDX3Y", "KDM5D", "UTY", "USP9Y", "EIF1AY", "ZFY", "NLGN4Y", "TXLNGY", "TMSB4Y", "SRY"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            x_inactivation = list(
                label = "X-inactivation (XIST / TSIX)",
                description = "Female-enriched X-inactivation transcripts (useful with Discard or Keep-only).",
                genes = c("XIST", "TSIX"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            hemoglobin = list(
                label = "Hemoglobin / Red blood cells",
                description = "Erythroid hemoglobin transcripts for removing RBC contamination or ambient blood RNA.",
                genes = c("HBA1", "HBA2", "HBB", "HBD", "HBE1", "HBG1", "HBG2", "HBM", "HBQ1", "HBZ"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            mitochondrial = list(
                label = "Mitochondrial genes (MT-)",
                description = "Mitochondrially encoded transcripts for targeted gene-level filtering.",
                genes = c("MT-ND1", "MT-ND2", "MT-CO1", "MT-CO2", "MT-ATP8", "MT-ATP6", "MT-CO3", "MT-ND3", "MT-ND4L", "MT-ND4", "MT-ND5", "MT-ND6", "MT-CYB"),
                pattern = "^MT-",
                mode = "any", layer = "counts", threshold = 0
            ),
            ribosomal = list(
                label = "Ribosomal proteins (RPL / RPS)",
                description = "Cytosolic ribosomal protein transcripts (excludes kinases such as RPS6KA*).",
                genes = c("RPLP0", "RPLP1", "RPLP2", "RPL10", "RPL13", "RPL13A", "RPS3", "RPS6", "RPS18", "RPS27A"),
                pattern = "^(RP[SL][0-9]+([AB]|L[0-9]*)?|RPLP[0-9]+|RPSA)$",
                mode = "any", layer = "counts", threshold = 0
            ),
            stress = list(
                label = "Dissociation / Stress response",
                description = "Immediate-early and heat-shock transcripts induced during tissue dissociation.",
                genes = c("FOS", "FOSB", "JUN", "JUNB", "JUND", "EGR1", "ATF3", "IER2", "HSPA1A", "HSPA1B", "HSP90AA1", "DNAJB1"),
                pattern = NULL,
                mode = "any", layer = "data", threshold = 1
            ),
            proliferation = list(
                label = "Proliferation / Cell cycle",
                description = "Canonical S/G2M proliferation markers (e.g. MKI67, TOP2A, PCNA).",
                genes = c("MKI67", "TOP2A", "PCNA", "CDK1", "UBE2C", "BIRC5", "CCNB1", "CCNB2"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            nuclear_ambient = list(
                label = "Nuclear / Ambient lncRNA (MALAT1, NEAT1)",
                description = "Abundant nuclear lncRNAs commonly checked as ambient RNA or nuclear-fraction markers.",
                genes = c("MALAT1", "NEAT1"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            )
        )
    } else {
        list(
            y_rna = list(
                label = "Y RNAs (Rny1, Rny3\u2026)",
                description = "Small non-coding Ro60-associated Y RNAs and pseudogenes (often ambient or contaminant transcripts).",
                genes = c("Rny1", "Rny3"),
                pattern = "^Rny[0-9]+(-ps[0-9]+|p[0-9]+)?$",
                mode = "any", layer = "counts", threshold = 0
            ),
            y_chromosome = list(
                label = "Y-chromosome (male) genes",
                description = "Y-linked transcripts for separating or discarding male cells in pooled or sex-mismatched samples.",
                genes = c("Ddx3y", "Kdm5d", "Uty", "Eif2s3y", "Usp9y", "Zfy1", "Zfy2", "Sry"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            x_inactivation = list(
                label = "X-inactivation (Xist / Tsix)",
                description = "Female-enriched X-inactivation transcripts (useful with Discard or Keep-only).",
                genes = c("Xist", "Tsix"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            hemoglobin = list(
                label = "Hemoglobin / Red blood cells",
                description = "Erythroid hemoglobin transcripts for removing RBC contamination or ambient blood RNA.",
                genes = c("Hba-a1", "Hba-a2", "Hbb-bs", "Hbb-bt", "Hbb-bh1", "Hbb-bh2", "Hbb-y", "Hba-x", "Hbq1a", "Hbq1b"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            mitochondrial = list(
                label = "Mitochondrial genes (mt-)",
                description = "Mitochondrially encoded transcripts for targeted gene-level filtering.",
                genes = c("mt-Nd1", "mt-Nd2", "mt-Co1", "mt-Co2", "mt-Atp8", "mt-Atp6", "mt-Co3", "mt-Nd3", "mt-Nd4l", "mt-Nd4", "mt-Nd5", "mt-Nd6", "mt-Cytb"),
                pattern = "^mt-",
                mode = "any", layer = "counts", threshold = 0
            ),
            ribosomal = list(
                label = "Ribosomal proteins (Rpl / Rps)",
                description = "Cytosolic ribosomal protein transcripts (excludes kinases such as Rps6ka*).",
                genes = c("Rplp0", "Rplp1", "Rplp2", "Rpl10", "Rpl13", "Rpl13a", "Rps3", "Rps6", "Rps18", "Rps27a"),
                pattern = "^(Rp[sl][0-9]+([ab]|l[0-9]*)?|Rplp[0-9]+|Rpsa)$",
                mode = "any", layer = "counts", threshold = 0
            ),
            stress = list(
                label = "Dissociation / Stress response",
                description = "Immediate-early and heat-shock transcripts induced during tissue dissociation.",
                genes = c("Fos", "Fosb", "Jun", "Junb", "Jund", "Egr1", "Atf3", "Ier2", "Hspa1a", "Hspa1b", "Hsp90aa1", "Dnajb1"),
                pattern = NULL,
                mode = "any", layer = "data", threshold = 1
            ),
            proliferation = list(
                label = "Proliferation / Cell cycle",
                description = "Canonical S/G2M proliferation markers (e.g. Mki67, Top2a, Pcna).",
                genes = c("Mki67", "Top2a", "Pcna", "Cdk1", "Ube2c", "Birc5", "Ccnb1", "Ccnb2"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            ),
            nuclear_ambient = list(
                label = "Nuclear / Ambient lncRNA (Malat1, Neat1)",
                description = "Abundant nuclear lncRNAs commonly checked as ambient RNA or nuclear-fraction markers.",
                genes = c("Malat1", "Neat1"),
                pattern = NULL,
                mode = "any", layer = "counts", threshold = 0
            )
        )
    }
    feat <- if (is.null(features)) NULL else as.character(features)
    lapply(defs, function(item) {
        genes <- item$genes
        if (!is.null(feat)) {
            exact <- intersect(genes, feat)
            pat <- if (!is.null(item$pattern)) grep(item$pattern, feat, value = TRUE) else character()
            genes <- unique(c(exact, pat))
        }
        list(
            label = item$label,
            description = item$description,
            genes = genes,
            canonical_genes = item$genes,
            mode = item$mode,
            layer = item$layer,
            threshold = item$threshold
        )
    })
}
