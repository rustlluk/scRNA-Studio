analysis_chooser_ui <- function(id) {
    ns <- NS(id)
    tags$section(class = "screen-only",
        tags$h2("Choose an analysis"),
        guided_text(ns("search"), "Search workflows", width = "100%",
                  placeholder = "Search by question, workflow, or Seurat method (e.g., SCTransform, pseudobulk, RPCA)"),
        uiOutput(ns("workflows"))
    )
}

analysis_chooser_server <- function(id, project, qc = reactiveVal(), clustering = reactiveVal()) {
    moduleServer(id, function(input, output, session) {
        workflows <- list(
            list(title = "Data & metadata",
                 icon = "folder-open", method = "read_count_sample · attach_count_metadata", tutorial = "commands",
                 requires = "none",
                 description = "Import 10x droplet folders, H5, CSV/TSV, or Seurat RDS files, and annotate samples, batches, or plate layouts.",
                 terms = "import load data metadata csv sample batch plate droplet 10x h5 rds barcodes wells",
                 links = c("1. Data & Metadata" = "#data-panel")),
            list(title = "Quality control & cell filtering",
                 icon = "sliders", method = "evaluate_qc · evaluate_cell_filter", tutorial = "qc",
                 requires = "data",
                 description = "Inspect gene/UMI/mitochondrial distributions with data-driven cutoffs, then exclude unwanted cells or contaminant markers.",
                 terms = "quality control qc mitochondrial genes counts filter cells wells doublets hemoglobin presets",
                 links = c("2. Quality Control" = "#qc-panel", "3. Cell Filtering" = "#cell_filter-panel")),
            list(title = "Clustering, SCTransform & markers",
                 icon = "diagram-project", method = "LogNormalize / SCTransform · IntegrateLayers · RunUMAP · FindMarkers", tutorial = "clustering",
                 requires = "data",
                 description = "Run LogNormalize or SCTransform, optionally align multi-batch layers (CCA/RPCA), explore PCA/UMAP, find markers, and label clusters.",
                 terms = paste("How do I find clusters and markers quality control filter wells cells cell types",
                               "normalization sctransform integratelayers batch pca umap differential expression single cell RNA-seq 10x"),
                 links = c("4. Clustering & Markers" = "#cluster-panel")),
            list(title = "Pseudobulk differential expression",
                 icon = "chart-line", method = "AggregateExpression · pseudobulk_de", tutorial = "markers",
                 requires = "clustering",
                 description = "Aggregate raw counts per biological replicate and test conditions across replicate log2-CPM profiles with volcano plots.",
                 terms = "pseudobulk differential expression replicates donor condition volcano plot AggregateExpression deseq t-test wilcoxon",
                 links = c("Pseudobulk DE (Step 4)" = "#cluster-panel")),
            list(title = "Reference integration & label transfer",
                 icon = "layer-group", method = "CCA / RPCA · FindTransferAnchors · MapQuery", tutorial = "integration",
                 requires = "data",
                 description = "Align a project and reference with CCA or faster RPCA anchors, or project query cells and transfer reference cell-type labels.",
                 terms = "integrate integration reference datasets batch correction anchors cca rpca rds shared genes label transfer mapquery transferdata",
                 links = c("Reference Integration" = "#integration-panel")),
            list(title = "Plots & editable dot plots",
                 icon = "chart-column", method = "build_cell_plot · bubble_plot_data · ggplot2", tutorial = "visualization",
                 requires = "data",
                 description = "Create customizable histograms, violins, boxplots, scatter/UMAP plots, bar charts, and Z-scored dot plots with pure ggplot2 R export.",
                 terms = "bubble plots dot plot violin scatter histogram bar detection population receptor panel expression frequency UMAP PCA metadata ggplot2",
                 links = c("Plots & Dot Plots" = "#plots-panel")),
            list(title = "Gene counts",
                 icon = "chart-simple", method = "query_gene_counts", tutorial = "commands",
                 requires = "data",
                 description = "See which cells express your genes and export detection rates and counts by metadata group.",
                 terms = "Which cells express my genes raw counts metadata sample condition single cell RNA-seq 10x",
                 links = c("Gene counts" = "#counts-panel")),
            list(title = "Population gating",
                 icon = "filter", method = "query_population", tutorial = "commands",
                 requires = "data",
                 description = "Combine AND/OR/NOT gene rules to gate matching cells and measure target panels within each population.",
                 terms = "Combine gene gates populations target gene panel CD4 raw counts mouse phenotype boolean",
                 links = c("Population gating" = "#population-panel")),
            list(title = "Cell-cycle scoring",
                 icon = "rotate", method = "CellCycleScoring", tutorial = "cycle",
                 requires = "data",
                 description = "Score S, G2M, and optional G0 phases, inspect phase UMAPs, and optionally regress scores during clustering.",
                 terms = "cell cycle cell-cycle g0 s g2m phase regression cell proliferation",
                 links = c("Cell-cycle scoring" = "#cluster-panel")),
            list(title = "Custom R Code & checkpoints",
                 icon = "terminal", method = "Seurat · ggplot2 · saved checkpoints", tutorial = "commands",
                 requires = "data",
                 description = "Run custom R scripts in an isolated local session on raw, clustered, or integrated Seurat objects and save checkpoints back to the GUI.",
                 terms = "r code script console checkpoint custom seurat ggplot2 export",
                 links = c("R Code" = "#code-panel")),
            list(title = "Spatial analysis",
                 icon = "location-dot", method = "SpatialFeaturePlot",
                 requires = "planned",
                 tutorial_url = "https://satijalab.org/seurat/articles/spatial_vignette",
                 description = "Planned future workflow: requires spatial expression data (Visium/Slide-seq) and tissue spot coordinates. Custom spatial R scripts can be run in R Code today.",
                 terms = "spatial transcriptomics tissue image coordinates Visium Slide-seq Xenium",
                 links = character())
        )
        matches <- reactive({
            query <- tolower(input$search %||% "")
            words <- strsplit(query, "[^[:alnum:]-]+")[[1L]]
            words <- setdiff(words, c("", "a", "an", "and", "can", "do", "how", "i", "in",
                                      "is", "my", "of", "the", "to", "which", "with"))
            Filter(function(workflow) {
                text <- tolower(paste(workflow$title, workflow$description, workflow$terms, workflow$method))
                all(vapply(words, grepl, logical(1), x = text, fixed = TRUE))
            }, workflows)
        })
        output$workflows <- renderUI({
            loaded <- !is.null(project())
            has_qc <- is.function(qc) && !is.null(qc())
            has_clust <- is.function(clustering) && !is.null(clustering())
            found <- matches()
            if (!length(found)) return(tags$p("No workflows match that search."))

            badge_for <- function(req_kind, has_links) {
                if (!has_links || identical(req_kind, "planned")) return("Planned")
                if (identical(req_kind, "none")) return(if (loaded) "Loaded" else "Ready")
                if (!loaded) return("Needs data")
                if (identical(req_kind, "clustering") && !has_clust) return("Needs clustering")
                if (identical(req_kind, "qc") && !has_qc) return("Needs QC")
                "Ready"
            }

            tags$div(class = "workflow-grid",
                lapply(found, function(workflow) {
                    links <- workflow$links
                    actions <- if (length(links)) {
                        tags$div(class = "actions",
                            Map(function(label, target) {
                                view <- sub("-panel$", "", substring(target, 2L))
                                studio_link(label, view, target)
                            },
                                names(links), unname(links)))
                    }
                    tags$article(class = "workflow",
                        tags$div(class = "workflow-top", tags$span(class = "studio-feature-icon", studio_icon(workflow$icon)),
                                 tags$span(class = "workflow-status", badge_for(workflow$requires, length(links) > 0L))),
                        tags$h3(workflow$title),
                        tags$p(workflow$description),
                        tags$small(class = "workflow-method", workflow$method),
                        tags$a(class = "workflow-tutorial", href = workflow$tutorial_url %||% seurat_tutorials[[workflow$tutorial]],
                               target = "_blank", rel = "noopener noreferrer", "Seurat tutorial"),
                        actions
                    )
                })
            )
        })
    })
}
