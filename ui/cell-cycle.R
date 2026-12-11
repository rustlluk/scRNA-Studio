cell_cycle_controls <- function(ns, settings, species = "Human") {
    genes <- scRNAStudio::cell_cycle_gene_sets(species)
    tags$details(open = if (!is.null(settings)) "open" else NULL,
        tags$summary("Cell-cycle scoring"),
        guided_checkbox(ns("cycle_enabled"), "Score S and G2M expression", value = !is.null(settings)),
        conditionalPanel("input.cycle_enabled", ns = ns,
            tags$div(class = "actions query-controls",
                guided_select(ns("cycle_species"), "Default gene lists", c("Human", "Mouse"), selected = species),
                actionButton(ns("cycle_genes"), "Load gene lists"),
                guided_numeric(ns("score_seed"), "Scoring seed", settings$score_seed %||% 1,
                             min = 0, step = 1)
            ),
            guided_textarea(ns("s_genes"), "S genes", paste(settings$s_genes %||% genes$s_genes, collapse = ", "),
                          width = "100%", rows = 2),
            guided_textarea(ns("g2m_genes"), "G2M genes",
                          paste(settings$g2m_genes %||% genes$g2m_genes, collapse = ", "),
                          width = "100%", rows = 2),
            tags$div(class = "actions query-controls",
                guided_select(ns("cycle_basis"), "PCA used for clustering and UMAP",
                            c("Variable genes", "Cell-cycle genes"),
                            selected = settings$basis %||% "Variable genes"),
                guided_select(ns("regress_cycle"), "Cell-cycle regression",
                              c("None", "Both scores" = "full", "S minus G2M" = "difference"),
                              selected = settings$regression %||% if (isTRUE(settings$regress)) "full" else "None"),
                guided_checkbox(ns("use_g0"), "Assign G0 with the percentile heuristic",
                              value = !is.null(settings$g0_percentile)),
                guided_numeric(ns("g0_percentile"), "G0 percentile",
                             if (is.null(settings$g0_percentile)) 20 else 100 * settings$g0_percentile,
                             min = 0, max = 100, step = 1)
            )
        )
    )
}

cell_cycle_table <- function(object) {
    counts <- table(object$CellCyclePhase)
    data.frame(Phase = factor(names(counts), levels = names(counts)), Cells = as.integer(counts))
}

cell_cycle_heatmap <- function(object) {
    cycle <- SeuratObject::Misc(object, slot = "studio_cell_cycle")
    genes <- union(cycle$s_genes, cycle$g2m_genes)
    ids <- colnames(object)
    if (length(ids) > 350L) {
        ordered <- ids[order(object$CellCyclePhase)]
        ids <- ordered[round(seq(1, length(ordered), length.out = 350L))]
    }
    counts <- as.matrix(SeuratObject::LayerData(object, assay = "RNA", layer = "counts")[genes, ids, drop = FALSE])
    heatmap_order <- function(values) {
        tree <- stats::as.dendrogram(stats::hclust(stats::dist(values)))
        stats::order.dendrogram(stats::reorder(tree, rowMeans(values)))
    }
    gene_order <- genes[heatmap_order(counts)]
    well_order <- ids[heatmap_order(t(counts))]
    scaled <- scale(counts)
    scaled[!is.finite(scaled)] <- 0
    table <- data.frame(
        gene = factor(rep(genes, times = length(ids)), levels = rev(gene_order)),
        well = factor(rep(ids, each = length(genes)), levels = well_order),
        expression = as.vector(scaled)
    )
    ggplot2::ggplot(table, ggplot2::aes(well, gene, fill = expression)) +
        ggplot2::geom_raster() +
        ggplot2::scale_fill_gradient2(low = "#3568a2", mid = "#fafafa", high = "#a93d55") +
        ggplot2::labs(x = sprintf("Cells shown (%s of %s)", length(ids), ncol(object)), y = NULL,
                      fill = "Column-scaled raw count") +
        ggplot2::theme_minimal() +
        ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                       axis.text.y = ggplot2::element_text(size = 5))
}

cell_cycle_plot <- function(object, view, colors = NULL, point_size = NULL, labels = FALSE) {
    colours <- colors %||% c(G0 = "#a7adb3", G1 = "#3463a5", S = "#32785a", G2M = "#a83f58", Undecided = "#a36a32")
    if (view == "Phase counts") {
        return(ggplot2::ggplot(cell_cycle_table(object), ggplot2::aes(Phase, Cells, fill = Phase)) +
            ggplot2::geom_col(show.legend = FALSE) + ggplot2::scale_fill_manual(values = colours) +
            ggplot2::theme_minimal())
    }
    if (view == "Cell-cycle heatmap") return(cell_cycle_heatmap(object))
    reduction <- if (view == "Cell-cycle PCA") "cyclepca" else "umap"
    Seurat::DimPlot(object, reduction = reduction, group.by = "CellCyclePhase", cols = colours,
                    pt.size = point_size, label = labels, repel = TRUE)
}
