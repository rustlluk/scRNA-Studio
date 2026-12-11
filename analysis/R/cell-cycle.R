#' Get standard S and G2M gene lists
#'
#' @param species Human or Mouse gene-symbol casing.
#' @return Named S and G2M gene vectors from Seurat's 2019 updated list.
#' @export
cell_cycle_gene_sets <- function(species = "Human") {
    species <- match.arg(species, c("Human", "Mouse"))
    genes <- Seurat::cc.genes.updated.2019
    if (species == "Mouse") {
        genes <- lapply(genes, function(symbols) {
            paste0(toupper(substring(symbols, 1L, 1L)), tolower(substring(symbols, 2L)))
        })
    }
    list(s_genes = genes$s.genes, g2m_genes = genes$g2m.genes)
}

score_cell_cycle <- function(object, settings, seed) {
    s_genes <- unique(settings$s_genes)
    g2m_genes <- unique(settings$g2m_genes)
    s <- intersect(s_genes, rownames(object))
    g2m <- intersect(g2m_genes, rownames(object))
    if (!length(s) || !length(g2m) || length(union(s, g2m)) < 3L) {
        stop("Cell-cycle scoring needs genes from both lists and at least three distinct genes in the assay.",
             call. = FALSE)
    }
    percentile <- settings$g0_percentile
    if (!is.null(percentile) && (!is.numeric(percentile) || length(percentile) != 1L ||
                                !is.finite(percentile) || percentile < 0 || percentile > 1)) {
        stop("Enter a G0 percentile between 0 and 100.", call. = FALSE)
    }
    controls <- min(length(s), length(g2m))
    seed <- if (is.null(settings$score_seed)) seed else settings$score_seed
    if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
        seed < 0 || seed > .Machine$integer.max || seed != trunc(seed)) {
        stop("Enter a nonnegative integer for the cell-cycle scoring seed.", call. = FALSE)
    }
    bins <- min(24L, max(1L, floor(nrow(object) / controls)))
    object <- Seurat::CellCycleScoring(object, s.features = s, g2m.features = g2m, ctrl = controls,
                                       nbin = bins, seed = seed)
    phase <- as.character(object$Phase)
    cutoffs <- if (is.null(percentile)) {
        c(S = NA_real_, G2M = NA_real_)
    } else {
        c(S = stats::quantile(object$S.Score, percentile, names = FALSE),
          G2M = stats::quantile(object$G2M.Score, percentile, names = FALSE))
    }
    if (!is.null(percentile)) {
        phase[object$S.Score < cutoffs[["S"]] & object$G2M.Score < cutoffs[["G2M"]]] <- "G0"
    }
    object$CellCyclePhase <- factor(phase, levels = unique(c("G0", "G1", "S", "G2M", phase)))
    SeuratObject::Misc(object, slot = "studio_cell_cycle") <- list(
        s_genes = s, g2m_genes = g2m, missing = setdiff(union(s_genes, g2m_genes), union(s, g2m)),
        cutoffs = cutoffs, g0_percentile = percentile
    )
    object
}
