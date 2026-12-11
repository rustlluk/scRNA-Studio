apply_cluster_labels <- function(object, labels) {
    clusters <- as.character(SeuratObject::Idents(object))
    descriptions <- unname(labels[clusters])
    object$cluster_label <- ifelse(is.na(descriptions), clusters, paste0(clusters, " · ", descriptions))
    object
}

clustering_server <- function(id, project, qc, analysis_busy = reactiveVal(), edit_code = NULL,
                              population = reactiveVal(), ask_ai = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        checkpoint <- reactiveVal()
        running <- reactiveVal()
        message <- reactiveVal("")
        markers <- reactiveVal()
        labels <- reactiveVal(character())
        pseudobulk <- reactiveVal()
        pb_status <- reactiveVal("")
        exclusions <- metadata_exclusion_server(input, output, session, project,
                                                get_settings = function(loaded) loaded$clustering$settings)

        initialize_gene_selector(project, input, session, "gene", NULL)
        gene_selector_feedback(project, input, output, session, "gene", "gene_feedback", "fix_gene_case")

        cancel_run <- function() {
            job <- isolate(running())
            if (is.null(job)) return(invisible())
            future::cancel(job$task)
            unlink(job$log)
            running(NULL)
            analysis_busy(NULL)
        }
        observeEvent(project(), {
            cancel_run()
            checkpoint(project()$clustering)
            markers(project()$clustering$markers)
            labels(project()$clustering$labels %||% character())
            pseudobulk(project()$clustering$pseudobulk)
            pb_status("")
            message("")
        }, priority = 90)
        session$onSessionEnded(cancel_run)

        output$panel <- renderUI({
            loaded <- req(project())
            settings <- loaded$clustering$settings
            detected <- detect_gene_species(rownames(loaded$sample$counts))
            cycle_species <- if (detected %in% c("Human", "Mouse")) detected else parameter_default("cycle_species")
            meta_cols <- setdiff(names(loaded$sample$wells), c("well", "barcode", "plate_row", "plate_column"))
            batch_choices <- c("None (single sample)" = "", stats::setNames(meta_cols, meta_cols))

            studio_split(
                tagList(
                    tags$div(class = "actions query-controls",
                        guided_select(ns("normalization"), "Normalization",
                                      c("LogNormalize (standard)" = "LogNormalize", "SCTransform" = "SCTransform"),
                                      selected = settings$normalization %||% "LogNormalize"),
                        guided_numeric(ns("dimensions"), "Principal components", settings$dimensions %||% 10,
                                     min = 1, step = 1),
                        guided_numeric(ns("variable_features"), "Variable genes", settings$variable_features %||% 2000,
                                     min = 2, step = 1),
                        guided_numeric(ns("resolution"), "Resolution", settings$resolution %||% 0.5,
                                     min = 0.01, step = 0.1),
                        guided_numeric(ns("seed"), "Random seed", settings$seed %||% 42, min = 1, step = 1)
                    ),
                    tags$details(
                        tags$summary("Multi-sample batch integration (IntegrateLayers)"),
                        tags$p(class = "studio-muted small",
                            "Select a batch/sample column and an anchor method (CCA or RPCA) to align multiple batches with Seurat v5 IntegrateLayers() before clustering."),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("batch_column"), "Batch / sample column", batch_choices,
                                          selected = settings$batch_column %||% ""),
                            guided_select(ns("batch_integration_method"), "Integration method",
                                          c("None" = "None", "CCA (IntegrateLayers)" = "CCA",
                                            "RPCA (faster IntegrateLayers)" = "RPCA"),
                                          selected = settings$integration_method %||% "None")
                        )
                    ),
                    tags$details(
                        tags$summary("Advanced clustering settings"),
                        tags$div(class = "actions query-controls",
                            guided_numeric(ns("pca_components"), "PCs to compute", settings$pca_components %||% 30,
                                         min = 1, step = 1),
                            guided_numeric(ns("min_cells"), "Minimum cells per gene", settings$min_cells %||% 1,
                                         min = 0, step = 1),
                            guided_numeric(ns("neighbors"), "UMAP neighbors", settings$neighbors %||% 30,
                                         min = 2, step = 1),
                            guided_numeric(ns("min_dist"), "UMAP minimum distance", settings$min_dist %||% 0.3,
                                         min = 0, max = 1, step = 0.05)
                        )
                    ),
                    cell_cycle_controls(ns, settings$cell_cycle, species = cycle_species),
                    uiOutput(ns("population_subset_ui")),
                    metadata_exclusion_ui(ns, loaded$sample, settings),
                    tags$p(class = "studio-muted small mt-2", textOutput(ns("dataset_limits"), inline = TRUE)),
                    tags$div(class = "actions",
                        actionButton(ns("reset_clustering"), "Reset to defaults"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("controls")),
                    uiOutput(ns("status_banner")),
                    tags$span(class = "visually-hidden", textOutput(ns("status")))
                ),
                uiOutput(ns("results"))
            )
        })

        load_genes <- function(genes) {
            updateTextAreaInput(session, "s_genes", value = paste(genes$s_genes, collapse = ", "))
            updateTextAreaInput(session, "g2m_genes", value = paste(genes$g2m_genes, collapse = ", "))
        }
        observeEvent(input$reset_clustering, {
            fields <- c("dimensions", "variable_features", "resolution", "seed", "pca_components",
                        "min_cells", "neighbors", "min_dist", "g0_percentile", "score_seed")
            reset_parameter_defaults(session, numeric = stats::setNames(fields, fields),
                checkboxes = c(cycle_enabled = "cycle_enabled", use_g0 = "use_g0", use_pop_exclude = "use_pop_exclude"),
                select = c(normalization = "normalization", batch_column = "batch_column",
                           batch_integration_method = "batch_integration_method",
                           cycle_species = "cycle_species", cycle_basis = "cycle_basis", regress_cycle = "regress_cycle"))
            exclusions$reset()
            load_genes(scRNAStudio::cell_cycle_gene_sets(parameter_default("cycle_species")))
        })
        output$population_subset_ui <- renderUI({
            pop <- population()
            saved_pop <- isolate(project())$clustering$settings$population
            if (is.null(pop) && is.null(saved_pop)) return(NULL)
            tagList(
                plot_population_input(ns, list(population = saved_pop),
                                      isolate(input$plot_population), pop),
                inherited_population_exclude_ui(ns, pop, selected = isolate(input$use_pop_exclude))
            )
        })
        effective_exclude <- reactive({
            merge_exclude_lists(exclusions$values(), inherited_population_exclude(input, population))
        })
        selected_population <- reactive({
            if (identical(input$plot_population %||% "", "gate")) {
                population() %||% project()$clustering$settings$population
            }
        })
        output$dataset_limits <- renderText({
            sample <- req(project())$sample
            active_qc <- qc()
            ex <- effective_exclude()
            pop_gate <- selected_population()
            if (is.null(active_qc)) return(sprintf("%s cells and %s genes before QC.", ncol(sample$counts), nrow(sample$counts)))
            eff_qc <- active_qc
            merged_ex <- merge_exclude_lists(active_qc$exclude %||% list(), ex)
            if (length(merged_ex)) eff_qc$exclude <- merged_ex
            metrics <- scRNAStudio::evaluate_qc(sample, eff_qc)
            kept <- metrics$well[metrics$retained]
            if (!is.null(pop_gate)) {
                gate_res <- tryCatch(do.call(scRNAStudio::query_population,
                    c(list(sample = sample), utils::modifyList(pop_gate, list(qc = NULL, group_by = "")))), error = function(e) NULL)
                if (!is.null(gate_res)) kept <- intersect(kept, gate_res$wells$well[gate_res$wells$matched %in% TRUE])
            }
            retained <- length(kept)
            note <- c(if (!is.null(pop_gate)) paste("gate:", pop_gate$label),
                      if (length(merged_ex)) paste("discarded:", format_exclude_summary(merged_ex)))
            sprintf("%s cells retained%s. At most %s PCs and %s UMAP neighbors can use this selection.",
                    retained, if (length(note)) paste0(" (", paste(note, collapse = " · "), ")") else "",
                    max(0, min(retained, nrow(sample$counts)) - 1L), max(0, retained - 1L))
        })
        observeEvent(input$cycle_genes, {
            load_genes(scRNAStudio::cell_cycle_gene_sets(req(input$cycle_species)))
        }, ignoreInit = TRUE)

        output$controls <- renderUI({
            if (!is.null(running())) {
                return(actionButton(ns("cancel"), "Cancel analysis", class = "btn-outline-danger"))
            }
            if (is.null(qc())) {
                return(studio_alert("warning", "Quality Control or filtering required",
                    tags$p("Apply QC filters in Step 2 (or Well & Cell Filtering in Step 3) before running clustering."),
                    actions = studio_link("Go to 2. Quality Control →", "qc", class = "btn btn-sm btn-primary")))
            }
            actionButton(ns("run"), "Run clustering", class = "btn-primary")
        })

        can_start <- function() {
            if (!is.null(analysis_busy())) {
                message("Finish or cancel the running analysis before starting another.")
                return(FALSE)
            }
            TRUE
        }
        draft <- reactive({
            ex <- effective_exclude()
            pop_gate <- selected_population()
            settings <- list(normalization = input$normalization %||% "LogNormalize",
                             batch_column = input$batch_column %||% "",
                             integration_method = input$batch_integration_method %||% "None",
                             dimensions = input$dimensions, variable_features = input$variable_features,
                             resolution = input$resolution, seed = input$seed,
                             neighbors = input$neighbors %||% 30L, min_dist = input$min_dist %||% 0.3,
                             pca_components = input$pca_components %||% 30L, min_cells = input$min_cells %||% 1L)
            if (isTRUE(input$cycle_enabled)) {
                settings$cell_cycle <- list(s_genes = parse_gene_list(input$s_genes),
                    g2m_genes = parse_gene_list(input$g2m_genes), basis = input$cycle_basis,
                    regression = input$regress_cycle %||% parameter_default("regress_cycle"), score_seed = input$score_seed %||% 1L,
                    g0_percentile = if (isTRUE(input$use_g0)) (input$g0_percentile %||% NA_real_) / 100)
            }
            if (!is.null(pop_gate)) settings$population <- pop_gate
            if (length(ex)) settings$exclude <- ex
            settings
        })
        observeEvent(input$edit_r, {
            if (is.null(edit_code)) return()
            if (is.null(qc())) {
                message("Apply QC filters before opening the clustering script.")
                return()
            }
            edit_code("clustering", list(qc = qc(), clustering = draft()))
        })

        start_clustering_job <- function() {
            req(is.null(running()), can_start())
            applied <- req(qc())
            sample <- req(project())$sample
            settings <- draft()
            log <- tempfile("scrna-progress-")
            task <- tryCatch(future::future({
                report <- function(step) cat(step, "\n", file = log, append = TRUE)
                do.call(scRNAStudio::cluster_sample,
                        c(list(sample = sample, qc = applied, progress = report), settings))
            }, globals = list(sample = sample, applied = applied, settings = settings, log = log),
               seed = TRUE), error = identity)
            if (inherits(task, "error")) {
                unlink(log)
                message(conditionMessage(task))
                return()
            }
            analysis_busy("Clustering")
            running(list(task = task, log = log, kind = "Clustering", qc = applied, settings = settings,
                         started_at = Sys.time()))
        }
        observeEvent(input$run, start_clustering_job(), ignoreInit = TRUE)
        observeEvent(input$rerun_qc, start_clustering_job(), ignoreInit = TRUE)

        observeEvent(input$cancel, {
            cancel_run()
            message("Analysis cancelled.")
        }, ignoreInit = TRUE)

        observeEvent(qc(), {
            job <- running()
            if (!is.null(job) && !identical(job$qc, qc())) {
                cancel_run()
                message("Analysis cancelled because the applied QC filters changed.")
            }
        }, ignoreNULL = FALSE)

        observe({
            job <- req(running())
            if (!future::resolved(job$task)) {
                invalidateLater(300)
                return()
            }
            result <- tryCatch(future::value(job$task), error = identity)
            unlink(job$log)
            running(NULL)
            analysis_busy(NULL)
            if (inherits(result, "error")) {
                message(conditionMessage(result))
            } else if (job$kind == "Clustering") {
                checkpoint(list(object = result, qc = job$qc, settings = job$settings))
                markers(NULL)
                labels(character())
                pseudobulk(NULL)
                pb_status("")
                message("Clustering complete.")
            } else {
                markers(result)
                skipped <- attr(result, "skipped_clusters")
                message(paste0(sprintf("Marker comparison complete. %s marker rows passed the selected thresholds.",
                                       nrow(result)), if (length(skipped)) {
                    paste0(" Skipped clusters with fewer than three cells on either side: ",
                           paste(skipped, collapse = ", "), ".")
                }))
            }
        })

        progress_info <- reactive({
            job <- running()
            if (is.null(job)) return(list(active = FALSE, text = message(), step = 0L, total = 0L, elapsed = 0L))
            invalidateLater(300)
            lines <- if (file.exists(job$log)) readLines(job$log, warn = FALSE) else character()
            lines <- lines[nzchar(lines)]
            elapsed <- max(0L, as.integer(round(difftime(Sys.time(), job$started_at, units = "secs"))))
            total <- if (identical(job$kind, "Clustering")) {
                base_steps <- if (!is.null(job$settings$cell_cycle)) 7L else 6L
                if (nzchar(job$settings$batch_column %||% "") &&
                    !identical(job$settings$integration_method %||% "None", "None")) base_steps + 1L else base_steps
            } else max(1L, as.integer(job$total_steps %||% 1L))
            step <- min(total, max(1L, length(lines)))
            txt <- if (length(lines)) tail(lines, 1L) else paste(job$kind, "is starting.")
            list(active = TRUE, kind = job$kind, text = txt, step = step, total = total, elapsed = elapsed)
        })

        output$status <- renderText({
            info <- progress_info()
            if (!info$active) return(info$text)
            sprintf("Step %d/%d · %s · %ds", info$step, info$total, info$text, info$elapsed)
        })

        output$status_banner <- renderUI({
            info <- progress_info()
            if (info$active) {
                pct <- round(100 * info$step / max(1L, info$total))
                session$sendCustomMessage("studio_r_busy", list(
                    active = TRUE,
                    title = sprintf("R is running %s…", info$kind),
                    detail = sprintf("Step %d/%d · %s", info$step, info$total, info$text)
                ))
                return(tags$div(class = "studio-progress-box",
                    tags$div(class = "studio-progress-meta",
                        tags$span(class = "studio-progress-title",
                            tags$span(class = "studio-r-spinner studio-r-spinner-sm", "aria-hidden" = "true"),
                            tags$strong(sprintf("Step %d/%d · %s", info$step, info$total, info$text))),
                        tags$span(class = "studio-progress-elapsed", sprintf("%ds elapsed", info$elapsed))),
                    tags$div(class = "progress",
                        tags$div(class = "progress-bar progress-bar-striped progress-bar-animated",
                                 role = "progressbar", style = paste0("width:", pct, "%"),
                                 "aria-valuenow" = pct, "aria-valuemin" = 0, "aria-valuemax" = 100))))
            }
            txt <- info$text
            if (!nzchar(txt)) return(NULL)
            is_err <- grepl("error|cancel|at least|select|apply|finish|fraction|nonnegative", txt, ignore.case = TRUE)
            is_ok <- grepl("complete", txt, ignore.case = TRUE)
            studio_alert(if (is_ok) "success" else if (is_err) "warning" else "info", NULL, tags$p(txt))
        })

        active <- reactive({
            saved <- req(checkpoint())
            req(identical(saved$qc, qc()))
            saved
        })

        output$results <- renderUI({
            saved <- checkpoint()
            if (is.null(saved)) {
                return(studio_canvas_empty("diagram-project", "Your embedding will appear here",
                    "Run clustering to explore the UMAP, PCA diagnostics, and marker genes.",
                    actions = if (is.null(qc())) studio_link("Go to 2. Quality Control →", "qc", class = "btn btn-sm btn-primary")))
            }
            if (!identical(saved$qc, qc())) {
                return(studio_alert("warning", "QC filters changed",
                    tags$p("The QC or well/cell filters changed since this run. Rerun clustering to explore the current cells."),
                    actions = actionButton(ns("rerun_qc"), "Rerun clustering with updated QC", class = "btn-primary btn-sm")))
            }
            clusters <- levels(SeuratObject::Idents(saved$object))
            pcs <- colnames(SeuratObject::Embeddings(saved$object, "pca"))
            cycle <- SeuratObject::Misc(saved$object, slot = "studio_cell_cycle")
            cmeta <- SeuratObject::Misc(saved$object, slot = "studio_clustering_meta")
            meta_cols <- setdiff(colnames(saved$object[[]]), c("orig.ident", "nCount_RNA", "nFeature_RNA", "seurat_clusters", "cluster_label"))
            color_choices <- c("Cluster label" = "cluster_label", stats::setNames(meta_cols, meta_cols))
            pb_meta_cols <- setdiff(colnames(saved$object[[]]),
                c("orig.ident", "nCount_RNA", "nFeature_RNA", "nCount_SCT", "nFeature_SCT",
                  "detected_genes", "total_counts", "percent_mito", "retained", "well", "barcode",
                  "S.Score", "G2M.Score", "CC.Difference", "seurat_clusters", "cluster_label"))
            pb_meta_choices <- if (length(pb_meta_cols)) stats::setNames(pb_meta_cols, pb_meta_cols) else c("None available" = "")
            pb_default_cond <- intersect(c("condition", "treatment", "group", "stage", "tissue", "organ"), pb_meta_cols)[1L]
            if (is.na(pb_default_cond) && length(pb_meta_cols)) pb_default_cond <- pb_meta_cols[[1L]]
            pb_default_rep <- intersect(c("subject_id", "donor", "sample", "replicate", "batch", "plate"), setdiff(pb_meta_cols, pb_default_cond))[1L]
            if (is.na(pb_default_rep) && length(pb_meta_cols)) pb_default_rep <- pb_meta_cols[[min(2L, length(pb_meta_cols))]]
            pb_cluster_choices <- c("All clusters (pooled)" = "", stats::setNames(clusters, paste("Cluster", clusters)))

            tagList(
                if (!is.null(cmeta) && (!identical(cmeta$normalization, "LogNormalize") ||
                                        !identical(cmeta$integration_method, "None"))) {
                    tags$p(class = "studio-muted small mb-2",
                        sprintf("Workflow: %s%s", cmeta$normalization %||% "LogNormalize",
                                if (!identical(cmeta$integration_method %||% "None", "None")) {
                                    sprintf(" · Integrated layers (%s on %s)", cmeta$integration_method, cmeta$batch_column)
                                } else ""))
                },
                studio_next_step("Inspect markers, label your clusters, or create publication Dot & Violin plots:",
                    studio_link("Plots & Dot Plots →", "plots", class = "btn btn-sm btn-primary"),
                    studio_link("Reference Integration", "integration", class = "btn btn-sm btn-outline-secondary")),
                bslib::navset_card_underline(id = ns("cluster_tabs"), selected = "explore",
                    bslib::nav_panel("UMAP & Expression", value = "explore",
                        tags$div(class = "actions query-controls",
                            guided_select(ns("view"), "View",
                                        c("Clusters", "Gene expression", "Variable genes", "PCA", "PCA loadings",
                                          "PCA heatmap", "Elbow",
                                          if (!is.null(cycle)) c("Cell-cycle PCA", "Phase UMAP", "Phase counts",
                                                                 "Cell-cycle heatmap"))),
                            conditionalPanel("input.view === 'Clusters'", ns = ns,
                                             guided_select(ns("umap_group_by"), "Color UMAP by", color_choices,
                                                           selected = "cluster_label", parameter = "plot_group")),
                            conditionalPanel("input.view === 'Gene expression'", ns = ns,
                                             gene_selector(ns("gene"), "Gene for expression view", parameter = "gene", multiple = FALSE),
                                             uiOutput(ns("gene_feedback"))),
                            conditionalPanel("['PCA', 'PCA loadings', 'PCA heatmap'].includes(input.view)", ns = ns,
                                guided_select(ns("pc"), "Principal component", stats::setNames(seq_along(pcs), pcs)))
                        ),
                        conditionalPanel("['Clusters','Gene expression','PCA','Cell-cycle PCA','Phase UMAP'].includes(input.view)", ns = ns,
                            embedding_controls(ns, "input.view !== 'Gene expression'")),
                        studio_figure(ns, "plot", "Clustering diagnostics",
                            "PCA summarizes variation across scaled features. The elbow shows the standard deviation of each component. UMAP visualizes neighborhood structure from the selected PCs.",
                            downloads = figure_exports(ns), edit = !is.null(edit_code)),
                        conditionalPanel("input.view === 'PCA'", ns = ns,
                            tags$details(tags$summary("PCA coordinates"),
                                         DT::DTOutput(ns("pca_coordinates")))
                        ),
                        tags$div(class = "actions",
                            downloadButton(ns("object"), "Download Seurat RDS"),
                            downloadButton(ns("script"), "Download R script")
                        )
                    ),
                    bslib::nav_panel("PCA & Elbow Diagnostics", value = "pca_elbow",
                        tags$p(class = "studio-muted",
                            "Look for where the Elbow plot bends and flattens out. Update 'Principal components' on the left to include components up to that bend, then rerun if needed."),
                        studio_figure(ns, "elbow_quick", "Elbow plot (variance per PC)",
                            "Shows standard deviation captured by each principal component.", height = 340),
                        studio_figure(ns, "pca_quick", "PCA 2D overview (PC 1 vs PC 2)",
                            "Shows cells projected onto the top two principal components colored by cluster.", height = 380)
                    ),
                    bslib::nav_panel("Marker Genes", value = "markers",
                        tags$h3("Find markers"),
                        tags$div(class = "actions query-controls",
                            guided_checkbox(ns("all_markers"), "Compare each cluster with all remaining cells"),
                            conditionalPanel("!input.all_markers", ns = ns,
                                guided_select(ns("cluster"), "Cluster", clusters),
                                guided_select(ns("comparison"), "Compare with clusters (blank for all remaining)",
                                            clusters, multiple = TRUE)
                            ),
                            conditionalPanel("input.all_markers", ns = ns,
                                guided_numeric(ns("top_markers"), "Top rows per cluster", 10, min = 1, step = 1)
                            ),
                            guided_select(ns("marker_test"), "Test", c("Wilcoxon" = "wilcox", "Logistic regression" = "LR")),
                            guided_numeric(ns("min_pct"), "Minimum detection fraction", 0.1, min = 0, max = 1,
                                         step = 0.05),
                            guided_numeric(ns("logfc"), "Minimum log fold change", 0.25, min = 0, step = 0.05),
                            guided_checkbox(ns("only_positive"), "Positive markers only", parameter_default("only_positive")),
                            actionButton(ns("marker_run"), "Find markers", class = "btn-primary")
                        ),
                        uiOutput(ns("marker_results"))
                    ),
                    bslib::nav_panel("Annotate Clusters", value = "annotate",
                        tags$p(class = "studio-muted",
                            "Assign biological cell-type names to your numeric clusters. Labels update UMAP plots, marker plots, and exported Seurat objects."),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("label_cluster"), "Cluster to label", clusters),
                            guided_text(ns("label"), "Label", placeholder = "Enter a cell type or description", parameter = "cluster_label"),
                            actionButton(ns("save_label"), "Save label", class = "btn-primary")
                        ),
                        tags$details(class = "mb-3", open = "open",
                            tags$summary("Edit all clusters at once"),
                            uiOutput(ns("bulk_labels_ui")),
                            actionButton(ns("save_all_labels"), "Save all cluster labels", class = "btn-sm btn-outline-primary")
                        ),
                        uiOutput(ns("annotate_ai_action")),
                        DT::DTOutput(ns("label_table")),
                        studio_figure(ns, "annotate_umap", "Labeled UMAP preview",
                            "Updates immediately when cluster labels are saved.", height = 400)
                    ),
                    bslib::nav_panel("Pseudobulk DE", value = "pseudobulk",
                        tags$h3("Pseudobulk differential expression across conditions"),
                        tags$p(class = "studio-muted",
                            "Aggregates raw RNA counts per biological replicate with Seurat::AggregateExpression() and compares two conditions across replicate log2-CPM profiles to avoid single-cell pseudoreplication."),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("pb_condition_col"), "Condition column", pb_meta_choices,
                                          selected = pb_default_cond %||% ""),
                            uiOutput(ns("pb_group_ui")),
                            guided_select(ns("pb_replicate_col"), "Biological replicate column", pb_meta_choices,
                                          selected = pb_default_rep %||% ""),
                            guided_select(ns("pb_cluster_value"), "Cluster subset", pb_cluster_choices, selected = ""),
                            guided_select(ns("pb_test"), "Replicate DE test",
                                          c("Welch t-test (log2-CPM)" = "t", "Wilcoxon rank-sum" = "wilcox"), selected = "t"),
                            guided_numeric(ns("pb_min_cells"), "Min cells per replicate", 3, min = 1, step = 1),
                            guided_numeric(ns("pb_fdr"), "Volcano FDR cutoff", 0.05, min = 0.0001, max = 1, step = 0.01),
                            guided_numeric(ns("pb_lfc"), "Volcano |log2FC| cutoff", 0.5, min = 0, step = 0.1)
                        ),
                        tags$div(class = "actions",
                            actionButton(ns("pb_run"), "Run pseudobulk DE", class = "btn-primary"),
                            if (!is.null(edit_code)) actionButton(ns("pb_edit_r"), "Edit as R")
                        ),
                        uiOutput(ns("pb_results"))
                    ),
                    if (!is.null(cycle)) bslib::nav_panel("Cell Cycle", value = "cycle",
                        tags$p(sprintf("%s S genes and %s G2M genes were scored.",
                                       length(cycle$s_genes), length(cycle$g2m_genes))),
                        if (length(cycle$missing)) tags$p(class = "studio-muted", paste("Genes absent from the assay:",
                                                               paste(cycle$missing, collapse = ", "))),
                        if (!is.null(cycle$g0_percentile)) {
                            tags$p(sprintf("G0 requires both scores below the %gth percentile. S < %.5g and G2M < %.5g.",
                                           100 * cycle$g0_percentile, cycle$cutoffs[["S"]], cycle$cutoffs[["G2M"]]))
                        },
                        studio_figure(ns, "cycle_quick", "Cell-cycle phase UMAP",
                            "Cells colored by predicted cell-cycle phase.", height = 380),
                        DT::DTOutput(ns("phase_counts")),
                        tags$div(class = "actions mt-2",
                            downloadButton(ns("cycle_csv"), "Download cell-cycle scores CSV")
                        )
                    )
                )
            )
        })

        output$bulk_labels_ui <- renderUI({
            saved <- active()
            clusters <- levels(SeuratObject::Idents(saved$object))
            cur_labels <- labels()
            tags$div(class = "studio-multi-fields mt-2 mb-2", lapply(clusters, function(cl) {
                fid <- paste0("bulk_lbl_", studio_dom_id(cl))
                val <- unname(cur_labels[cl])
                val <- if (length(val) && !is.na(val)) val else ""
                tags$div(class = "studio-multi-row",
                    tags$label(`for` = ns(fid), class = "studio-multi-label", paste("Cluster", cl)),
                    tags$input(id = ns(fid), type = "text", class = "form-control form-control-sm",
                               value = val, placeholder = "e.g. CD4 T cells"))
            }))
        })

        observeEvent(input$save_all_labels, {
            saved <- active()
            clusters <- levels(SeuratObject::Idents(saved$object))
            updated <- character()
            for (cl in clusters) {
                val <- trimws(input[[paste0("bulk_lbl_", studio_dom_id(cl))]] %||% "")
                if (nzchar(val)) updated[cl] <- val
            }
            labels(updated)
            showNotification("Updated all cluster labels.")
        }, ignoreInit = TRUE)

        observeEvent(input$label_cluster, {
            active()
            label <- unname(labels()[input$label_cluster])
            updateTextInput(session, "label", value = if (length(label) && !is.na(label)) label else "")
        })
        observeEvent(input$save_label, {
            active()
            cluster <- req(input$label_cluster)
            saved <- labels()
            label <- trimws(input$label %||% "")
            if (nzchar(label)) saved[cluster] <- label else saved <- saved[names(saved) != cluster]
            labels(saved)
        }, ignoreInit = TRUE)
        output$label_table <- DT::renderDT({
            active()
            saved <- labels()
            req(length(saved))
            studio_table(data.frame(Cluster = names(saved), Label = unname(saved)))
        })
        output$annotate_ai_action <- renderUI({
            active()
            mk <- markers()
            if (is.null(ask_ai) || !is.data.frame(mk) || !nrow(mk)) return(NULL)
            tags$div(class = "actions mb-2",
                actionButton(ns("ask_label_markers_ann"), "Suggest cluster labels from markers",
                             icon = studio_icon("circle-question"), class = "btn-sm btn-outline-primary")
            )
        })
        trigger_marker_label_ai <- function() {
            req(is.function(ask_ai))
            mk <- markers()
            saved <- active()
            cids <- if (!is.null(saved$object)) levels(SeuratObject::Idents(saved$object)) else character()
            n_cl <- if (length(cids)) length(cids) else length(unique(mk$cluster %||% character()))
            ask_ai(
                parameter = "cluster_label",
                label = "Cluster Cell-Type Annotation",
                question = sprintf(
                    "Based on the computed top marker genes (avg_log2FC, pct.1, pct.2, p_val_adj) and cluster sizes across %d clusters, suggest likely biological cell types for each cluster with key supporting markers and confidence.",
                    n_cl
                )
            )
        }
        observeEvent(input$ask_label_markers, trigger_marker_label_ai(), ignoreInit = TRUE)
        observeEvent(input$ask_label_markers_ann, trigger_marker_label_ai(), ignoreInit = TRUE)
        labeled_object <- reactive(apply_cluster_labels(active()$object, labels()))

        pca_dimensions <- reactive({
            object <- active()$object
            n <- ncol(SeuratObject::Embeddings(object, "pca"))
            pc <- as.integer(input$pc %||% 1L)
            req(pc %in% seq_len(n))
            if (n == 1L) return(pc)
            c(pc, if (pc < n) pc + 1L else pc - 1L)
        })
        output$pca_coordinates <- DT::renderDT({
            scores <- SeuratObject::Embeddings(active()$object, "pca")[, pca_dimensions(), drop = FALSE]
            studio_table(data.frame(Barcode = rownames(scores), scores, row.names = NULL))
        })

        plot_result <- reactive({
            object <- labeled_object()
            view <- req(input$view)
            point_size <- if (view %in% c("Clusters", "Gene expression", "PCA", "Cell-cycle PCA", "Phase UMAP")) {
                embedding_point_size(input$point_size)
            }
            group_col <- if (identical(view, "Clusters") && !is.null(input$umap_group_by) && input$umap_group_by %in% colnames(object[[]])) {
                input$umap_group_by
            } else "cluster_label"
            n_groups <- length(unique(as.character(object[[]][[group_col]])))
            colors <- function() embedding_colors(input$embedding_palette, n_groups)
            if (view %in% c("Cell-cycle PCA", "Phase UMAP", "Phase counts", "Cell-cycle heatmap")) {
                req(!is.null(SeuratObject::Misc(object, slot = "studio_cell_cycle")))
                phase_colors <- stats::setNames(embedding_colors(input$embedding_palette, 5L),
                    c("G0", "G1", "S", "G2M", "Undecided"))
                return(cell_cycle_plot(object, view, colors = phase_colors, point_size = point_size,
                                       labels = isTRUE(input$embedding_labels)))
            }
            switch(view,
                "Clusters" = Seurat::DimPlot(object, reduction = "umap",
                                             group.by = group_col, cols = colors(), pt.size = point_size,
                                             label = input$embedding_labels %||% TRUE, repel = TRUE),
                "Gene expression" = {
                    g <- parse_gene_list(input$gene)
                    gene <- if (length(g)) g[[1L]] else ""
                    validate(need(gene %in% rownames(object), "Select or enter a gene present in the Seurat object."))
                    Seurat::FeaturePlot(object, features = gene, reduction = "umap", pt.size = point_size,
                                        cols = expression_colors(input$expression_palette))
                },
                "Variable genes" = {
                    plot <- Seurat::VariableFeaturePlot(object)
                    genes <- utils::head(SeuratObject::VariableFeatures(object), 10L)
                    Seurat::LabelPoints(plot, points = genes, repel = TRUE, xnudge = 0, ynudge = 0)
                },
                "PCA" = {
                    dims <- pca_dimensions()
                    validate(need(length(dims) == 2L, "This run needs at least two PCs for a PCA plot."))
                    Seurat::DimPlot(object, reduction = "pca", dims = dims, group.by = "cluster_label",
                                    cols = colors(), pt.size = point_size, label = input$embedding_labels %||% TRUE,
                                    repel = TRUE)
                },
                "PCA loadings" = Seurat::VizDimLoadings(object, dims = pca_dimensions()[1L],
                    nfeatures = min(20L, nrow(SeuratObject::Loadings(object[["pca"]]))), balanced = TRUE),
                "PCA heatmap" = Seurat::DimHeatmap(object, dims = pca_dimensions()[1L],
                    nfeatures = min(20L, nrow(SeuratObject::Loadings(object[["pca"]]))),
                    cells = min(100L, ncol(object)), balanced = TRUE, fast = FALSE),
                "Elbow" = Seurat::ElbowPlot(object, ndims = ncol(SeuratObject::Embeddings(object, "pca")))
            )
        })
        output$plot <- renderPlot(plot_result())
        output$elbow_quick <- renderPlot({
            obj <- active()$object
            Seurat::ElbowPlot(obj, ndims = ncol(SeuratObject::Embeddings(obj, "pca")))
        })
        output$pca_quick <- renderPlot({
            obj <- labeled_object()
            n_pca <- ncol(SeuratObject::Embeddings(obj, "pca"))
            validate(need(n_pca >= 2L, "At least 2 PCs are needed for a 2D PCA plot."))
            Seurat::DimPlot(obj, reduction = "pca", dims = c(1L, 2L), group.by = "cluster_label",
                            cols = embedding_colors(input$embedding_palette, length(unique(obj$cluster_label))),
                            label = TRUE, repel = TRUE)
        })
        output$annotate_umap <- renderPlot({
            obj <- labeled_object()
            Seurat::DimPlot(obj, reduction = "umap", group.by = "cluster_label",
                            cols = embedding_colors(input$embedding_palette, length(unique(obj$cluster_label))),
                            label = TRUE, repel = TRUE)
        })
        output$cycle_quick <- renderPlot({
            obj <- labeled_object()
            req(!is.null(SeuratObject::Misc(obj, slot = "studio_cell_cycle")))
            phase_colors <- stats::setNames(embedding_colors(input$embedding_palette, 5L),
                c("G0", "G1", "S", "G2M", "Undecided"))
            cell_cycle_plot(obj, "Phase UMAP", colors = phase_colors, labels = TRUE)
        })
        bind_figure_exports(input, output, "plot", "scrna-studio-umap", plot_result)
        output$phase_counts <- DT::renderDT({
            object <- active()$object
            req(!is.null(SeuratObject::Misc(object, slot = "studio_cell_cycle")))
            studio_table(cell_cycle_table(object))
        })
        output$cycle_csv <- downloadHandler("cell-cycle-cell-scores.csv", function(file) {
            object <- active()$object
            cycle <- req(SeuratObject::Misc(object, slot = "studio_cell_cycle"))
            metadata <- object[[]]
            columns <- c("S.Score", "G2M.Score", "Phase", "CellCyclePhase")
            values <- data.frame(cell = rownames(metadata), metadata[, columns, drop = FALSE],
                                 g0_percentile = cycle$g0_percentile %||% NA_real_,
                                 s_cutoff = cycle$cutoffs[["S"]], g2m_cutoff = cycle$cutoffs[["G2M"]])
            utils::write.csv(values, file, row.names = FALSE, na = "")
        })
        output$object <- downloadHandler("seurat-object.rds", function(file) saveRDS(labeled_object(), file))
        output$script <- downloadHandler("run-clustering.R", function(file) {
            saved <- active()
            code <- r_code_script("clustering", list(qc = saved$qc, clustering = saved$settings), standalone = TRUE)
            writeLines(code, file, useBytes = TRUE)
        })

        observeEvent(input$marker_run, {
            req(is.null(running()), can_start())
            object <- active()$object
            all_clusters <- isTRUE(input$all_markers)
            clusters <- table(SeuratObject::Idents(object))
            groups <- if (all_clusters) names(clusters)[clusters >= 3 & sum(clusters) - clusters >= 3] else
                req(input$cluster)
            skipped <- if (all_clusters) setdiff(names(clusters), groups) else character()
            comparison <- if (!all_clusters) input$comparison
            if (!length(comparison)) comparison <- NULL
            if (!length(groups)) {
                message("No cluster has at least three cells on each side of the comparison.")
                return()
            }
            if (any(groups %in% comparison) || length(clusters) < 2L) {
                message("Select distinct clusters for the marker comparison.")
                return()
            }
            arguments <- list(ident.2 = comparison, test.use = input$marker_test,
                              min.pct = input$min_pct, logfc.threshold = input$logfc, only.pos = isTRUE(input$only_positive))
            if (!isTRUE(arguments$min.pct >= 0 && arguments$min.pct <= 1 &&
                        is.finite(arguments$logfc.threshold) && arguments$logfc.threshold >= 0)) {
                message("Enter a detection fraction from 0 to 1 and a nonnegative log fold change.")
                return()
            }
            log <- tempfile("scrna-progress-")
            task <- tryCatch(future::future({
                tables <- lapply(groups, function(cluster) {
                    cat("Comparing markers for cluster", cluster, "\n", file = log, append = TRUE)
                    table <- do.call(Seurat::FindMarkers,
                        c(list(object = object, ident.1 = cluster, verbose = FALSE), arguments))
                    metadata <- data.frame(
                        cluster = cluster,
                        comparison = if (is.null(arguments$ident.2)) "All remaining" else
                            paste(arguments$ident.2, collapse = ", "),
                        assay = SeuratObject::DefaultAssay(object),
                        test = arguments$test.use,
                        min_detection = arguments$min.pct,
                        logfc_threshold = arguments$logfc.threshold,
                        positive_only = arguments$only.pos
                    )
                    data.frame(gene = rownames(table), table,
                               metadata[rep(1L, nrow(table)), , drop = FALSE], row.names = NULL)
                })
                combined <- do.call(rbind, tables)
                attr(combined, "all_clusters") <- all_clusters
                attr(combined, "skipped_clusters") <- skipped
                combined
            }, globals = list(object = object, arguments = arguments, groups = groups,
                              all_clusters = all_clusters, skipped = skipped, log = log),
               seed = TRUE), error = identity)
            if (inherits(task, "error")) {
                unlink(log)
                message(conditionMessage(task))
                return()
            }
            analysis_busy("Cluster markers")
            running(list(task = task, log = log, kind = "Marker comparison", qc = qc(),
                         total_steps = length(groups), started_at = Sys.time()))
        }, ignoreInit = TRUE)

        displayed_markers <- reactive({
            table <- req(markers())
            if (isTRUE(attr(table, "all_clusters"))) {
                top <- input$top_markers %||% 10L
                validate(need(is.finite(top) && top >= 1 && top == trunc(top), "Enter a whole number above zero."))
                rows <- lapply(split(table, table$cluster), utils::head, n = top)
                return(do.call(rbind, rows))
            }
            table
        })

        output$marker_results <- renderUI({
            active()
            table <- req(markers())
            csv <- downloadButton(ns("marker_csv"), "Download marker CSV")
            if (!nrow(table)) return(tagList(tags$p("No genes passed the marker thresholds."), csv))
            genes <- unique(utils::head(table$gene, 100L))
            tagList(
                tags$p(class = "studio-muted small", "Tip: click any row in the marker table below to inspect that gene in the expression plots."),
                DT::DTOutput(ns("marker_table")),
                tags$div(class = "actions mt-2", csv,
                    if (!is.null(ask_ai)) actionButton(ns("ask_label_markers"), "Suggest cluster labels from markers",
                                                       icon = studio_icon("circle-question"), class = "btn-sm btn-outline-primary")),
                tags$h3("Explore markers"),
                tags$div(class = "actions query-controls",
                    guided_selectize(ns("marker_genes"), "Marker genes", genes,
                                   selected = utils::head(genes, 3L), multiple = TRUE,
                                   options = list(maxItems = 6L)),
                    guided_select(ns("marker_view"), "Plot", c("Violin", "UMAP", "Heatmap"))
                ),
                conditionalPanel("input.marker_view === 'UMAP'", ns = ns,
                    tags$div(class = "actions query-controls",
                        guided_numeric(ns("marker_size"), "Point size", NA_real_, min = .01, max = 10,
                                       step = .05, parameter = "point_size"),
                        expression_palette_input(ns("marker_palette")))),
                conditionalPanel("input.marker_view === 'Heatmap'", ns = ns,
                    tags$p("Log-normalized expression for up to 100 cells per cluster.")),
                studio_figure(ns, "marker_plot", "Marker expression",
                    "The display uses normalized RNA expression. Violins show within-cluster distributions. UMAP colors each cell by expression. The heatmap samples up to 100 cells per cluster.",
                    height = 450, downloads = figure_exports(ns, c(PNG = "marker_png", PDF = "marker_pdf", SVG = "marker_svg")))
            )
        })
        output$marker_table <- DT::renderDT({
            table <- displayed_markers()
            shown <- setdiff(names(table), c("cluster", "comparison", "assay", "test",
                                            "min_detection", "logfc_threshold", "positive_only"))
            if (isTRUE(attr(markers(), "all_clusters"))) {
                return(studio_table(table[, c("cluster", shown), drop = FALSE], selection = "single"))
            }
            studio_table(table[, shown, drop = FALSE], selection = "single")
        })
        observeEvent(input$marker_table_rows_selected, {
            row_idx <- input$marker_table_rows_selected
            req(length(row_idx) == 1L)
            shown <- displayed_markers()
            req(row_idx <= nrow(shown))
            clicked_gene <- shown$gene[[row_idx]]
            all_choices <- unique(utils::head(markers()$gene, 100L))
            cur <- parse_gene_list(input$marker_genes)
            updated <- unique(c(clicked_gene, cur))
            updated <- updated[seq_len(min(6L, length(updated)))]
            updateSelectizeInput(session, "marker_genes", choices = unique(c(all_choices, updated)), selected = updated)
        })
        output$marker_csv <- downloadHandler("cluster-markers.csv", function(file) {
            active()
            utils::write.csv(req(markers()), file, row.names = FALSE)
        })

        marker_plot <- reactive({
            object <- labeled_object()
            genes <- intersect(input$marker_genes, req(markers())$gene)
            validate(need(length(genes) > 0L && length(genes) <= 6L, "Select one to six marker genes."))
            switch(req(input$marker_view),
                "Violin" = Seurat::VlnPlot(object, features = genes, layer = "data", group.by = "cluster_label",
                                          pt.size = 0, ncol = 2L, add.noise = FALSE),
                "UMAP" = Seurat::FeaturePlot(object, features = genes, reduction = "umap", ncol = 2L,
                                              pt.size = embedding_point_size(input$marker_size),
                                              cols = expression_colors(input$marker_palette)),
                "Heatmap" = {
                    cells <- split(colnames(object), SeuratObject::Idents(object))
                    shown <- unlist(lapply(cells, function(group) {
                        group[round(seq(1, length(group), length.out = min(100L, length(group))))]
                    }), use.names = FALSE)
                    Seurat::DoHeatmap(object, features = genes, cells = shown, group.by = "cluster_label",
                                      slot = "data", disp.min = 0)
                }
            )
        })
        output$marker_plot <- renderPlot(marker_plot())
        bind_figure_exports(input, output, "marker_plot", "scrna-studio-markers", marker_plot,
                            ids = c(png = "marker_png", pdf = "marker_pdf", svg = "marker_svg"))

        output$pb_group_ui <- renderUI({
            obj <- active()$object
            col <- input$pb_condition_col %||% ""
            if (!nzchar(col) || !col %in% colnames(obj[[]])) return(NULL)
            vals <- sort(unique(as.character(obj[[]][[col]])), na.last = NA)
            vals <- vals[nzchar(trimws(vals))]
            sel_a <- if (length(vals) >= 1L) vals[[1L]] else ""
            sel_b <- if (length(vals) >= 2L) vals[[2L]] else sel_a
            tagList(
                guided_select(ns("pb_group_a"), "Group A (target)", vals, selected = sel_a),
                guided_select(ns("pb_group_b"), "Group B (reference)", vals, selected = sel_b)
            )
        })
        pb_settings <- reactive({
            cl_val <- input$pb_cluster_value %||% ""
            list(
                condition_col = input$pb_condition_col %||% "",
                group_a = input$pb_group_a %||% "",
                group_b = input$pb_group_b %||% "",
                replicate_col = input$pb_replicate_col %||% "",
                cluster_col = if (nzchar(cl_val)) "seurat_clusters" else "",
                cluster_value = cl_val,
                min_cells_per_rep = as.integer(input$pb_min_cells %||% 3L),
                test = input$pb_test %||% "t",
                fdr_cutoff = as.numeric(input$pb_fdr %||% 0.05),
                lfc_cutoff = as.numeric(input$pb_lfc %||% 0.5)
            )
        })
        observeEvent(input$pb_run, {
            obj <- labeled_object()
            cfg <- pb_settings()
            res <- tryCatch(
                scRNAStudio::pseudobulk_de(
                    object = obj,
                    condition_col = cfg$condition_col,
                    group_a = cfg$group_a,
                    group_b = cfg$group_b,
                    replicate_col = cfg$replicate_col,
                    cluster_col = if (nzchar(cfg$cluster_col)) cfg$cluster_col else NULL,
                    cluster_value = if (nzchar(cfg$cluster_value)) cfg$cluster_value else NULL,
                    min_cells_per_rep = cfg$min_cells_per_rep,
                    test = cfg$test
                ),
                error = identity
            )
            if (inherits(res, "error")) {
                pseudobulk(NULL)
                pb_status(conditionMessage(res))
            } else {
                pseudobulk(res)
                pb_status("")
            }
        }, ignoreInit = TRUE)
        observeEvent(input$pb_edit_r, {
            if (is.null(edit_code)) return()
            edit_code("pseudobulk", pb_settings())
        }, ignoreInit = TRUE)
        pb_volcano_plot <- reactive({
            res <- req(pseudobulk())
            fdr <- input$pb_fdr %||% 0.05
            lfc <- input$pb_lfc %||% 0.5
            scRNAStudio::plot_pseudobulk_volcano(res, fdr_cutoff = fdr, lfc_cutoff = lfc)
        })
        output$pb_volcano <- renderPlot(pb_volcano_plot())
        bind_figure_exports(input, output, "pb_volcano", "scrna-studio-pseudobulk-volcano", pb_volcano_plot,
                            ids = c(png = "pb_png", pdf = "pb_pdf", svg = "pb_svg"))
        output$pb_table <- DT::renderDT({
            res <- req(pseudobulk())
            tbl <- res$table
            tbl$p_val <- signif(tbl$p_val, 3L)
            tbl$p_val_adj <- signif(tbl$p_val_adj, 3L)
            studio_table(tbl)
        })
        output$pb_replicates <- DT::renderDT({
            res <- req(pseudobulk())
            studio_table(res$replicates)
        })
        output$pb_csv <- downloadHandler("pseudobulk-de.csv", function(file) {
            utils::write.csv(req(pseudobulk())$table, file, row.names = FALSE)
        })
        output$pb_results <- renderUI({
            err <- pb_status()
            if (nzchar(err)) return(studio_alert("warning", "Pseudobulk DE could not run", tags$p(err)))
            res <- pseudobulk()
            if (is.null(res)) return(NULL)
            fdr <- input$pb_fdr %||% 0.05
            lfc <- input$pb_lfc %||% 0.5
            sig_n <- sum(res$table$p_val_adj <= fdr & abs(res$table$log2FC) >= lfc, na.rm = TRUE)
            tagList(
                tags$p(class = "studio-muted small mt-2",
                    sprintf("Tested %s genes across %d biological replicates (%s vs %s). %d genes pass FDR <= %g and |log2FC| >= %g.",
                            format(nrow(res$table), big.mark = ","), nrow(res$replicates),
                            res$settings$group_a, res$settings$group_b, sig_n, fdr, lfc)),
                studio_figure(ns, "pb_volcano", "Pseudobulk volcano plot",
                    "Each point is a gene tested across biological replicates (log2-CPM). Dashed lines mark the selected |log2FC| and BH-adjusted FDR thresholds.",
                    height = 420, downloads = figure_exports(ns, c(PNG = "pb_png", PDF = "pb_pdf", SVG = "pb_svg"))),
                tags$div(class = "actions mt-2", downloadButton(ns("pb_csv"), "Download pseudobulk DE CSV")),
                DT::DTOutput(ns("pb_table")),
                tags$details(class = "mt-2", tags$summary("Included biological replicates"),
                    DT::DTOutput(ns("pb_replicates")))
            )
        })
        reactive({
            saved <- checkpoint()
            if (is.null(saved)) return(NULL)
            saved$markers <- markers()
            saved$labels <- labels()
            saved$pseudobulk <- pseudobulk()
            saved
        })
    })
}
