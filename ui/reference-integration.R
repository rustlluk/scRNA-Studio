reference_integration_server <- function(id, project, qc, analysis_busy = reactiveVal(), edit_code = NULL,
                                         roots = c(Workspace = getwd()), population = reactiveVal(),
                                         attach_labels = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        reference <- reactiveVal()
        checkpoint <- reactiveVal()
        markers <- reactiveVal()
        label_transfer <- reactiveVal()
        running <- reactiveVal()
        status <- reactiveVal("")
        exclusions <- metadata_exclusion_server(input, output, session, project,
                                                get_settings = function(loaded) loaded$integration$settings)

        rna_choices <- function(loaded) {
            saved <- isolate(checkpoint())
            if (!is.null(saved$object) && "RNA" %in% names(saved$object@assays)) {
                rownames(saved$object[["RNA"]])
            } else rownames(loaded$sample$counts)
        }
        initialize_gene_selector(project, input, session, "genes", NULL, choices_fn = rna_choices)
        gene_selector_feedback(project, input, output, session, "genes", "genes_feedback", "fix_genes_case",
                               choices_fn = rna_choices)

        finish <- function(job) {
            unlink(job$log)
            running(NULL)
            analysis_busy(NULL)
        }
        cancel <- function() {
            job <- isolate(running())
            if (is.null(job)) return(invisible())
            future::cancel(job$task)
            finish(job)
        }
        session$onSessionEnded(cancel)
        observeEvent(project(), {
            cancel()
            saved <- project()$integration
            reference(saved$reference)
            checkpoint(saved)
            markers(saved$markers)
            label_transfer(saved$label_transfer)
            status("")
        })

        load_reference <- function(path) {
            req(project(), length(path) == 1L, nzchar(path))
            if (!is.null(running())) {
                status("Finish or cancel the current integration or marker calculation first.")
                return()
            }
            tryCatch({
                result <- withProgress(message = "Opening reference counts", value = 0.5,
                                       scRNAStudio::read_integration_reference(path))
                reference(result)
                status("")
            }, error = function(e) status(conditionMessage(e)))
        }
        studio_picker(input, output, session, "load", roots, "Load reference counts",
                      c("h5", "hdf5", "csv", "tsv", "rds"), load_reference)

        output$panel <- renderUI({
            loaded <- req(project())
            settings <- loaded$integration$settings
            filters <- settings$reference_qc
            detected <- detect_gene_species(rownames(loaded$sample$counts))
            studio_split(
                tagList(
                    tags$div(class = "actions",
                        actionButton(ns("load"), "Load reference", icon = studio_icon("folder-open"),
                                     class = "btn-primary")
                    ),
                    tags$p(class = "studio-muted small", textOutput(ns("reference_name"), inline = TRUE)),
                    tags$details(class = "count-preview", open = "open",
                        tags$summary("Quality control"),
                        guided_checkbox(ns("use_qc"), "Use applied QC filters for project cells",
                                      qc_enabled_on_open(settings, "project_qc"), parameter = "integration_qc"),
                        tags$p(class = "studio-muted small", "Project filters come from Step 2 (Quality Control) and Step 3 (Well & Cell Filtering). Configure the reference dataset filters below."),
                        tags$div(class = "actions query-controls",
                            guided_numeric(ns("ref_min_cells"), "Minimum reference cells per gene",
                                         settings$reference_min_cells %||% 0, min = 0, step = 1),
                            guided_numeric(ns("ref_min_features"), "Minimum reference genes per cell",
                                         filters$min_features %||% 1, min = 0, step = 1),
                            guided_numeric(ns("ref_max_features"), "Maximum reference genes per cell",
                                         if (is.finite(filters$max_features %||% Inf)) filters$max_features else NA_real_, min = 0, step = 1),
                            guided_numeric(ns("ref_max_mito"), "Maximum reference mitochondrial %",
                                         filters$max_mito %||% 100, min = 0, max = 100, step = 0.1)
                        ),
                        tags$div(class = "actions query-controls",
                            guided_checkbox(ns("ref_strict_mito"), "Require reference mitochondrial % below the maximum",
                                          isTRUE(filters$mito_strict)),
                            guided_checkbox(ns("skip_missing_mito"), "Skip the reference mitochondrial cutoff if unavailable",
                                          isTRUE(filters$skip_missing_mito))
                        )
                    ),
                    uiOutput(ns("population_subset_ui")),
                    metadata_exclusion_ui(ns, loaded$sample, settings),
                    tags$p(class = "studio-muted small mt-2", textOutput(ns("qc_preview"), inline = TRUE)),
                    uiOutput(ns("reference_hints")),
                    tags$details(
                        tags$summary("Anchor integration & clustering settings"),
                        if (detected != "Unknown") tags$p(class = "studio-muted small",
                            sprintf("Detected project gene casing: %s (useful if enabling cell-cycle regression).", detected)),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("integration_method"), "Anchor method",
                                          c("CCA (default)" = "cca", "RPCA (faster)" = "rpca"),
                                          selected = settings$method %||% "cca"),
                            guided_numeric(ns("features"), "Integration features", settings$features %||% 2000, min = 2),
                            guided_numeric(ns("anchor_dimensions"), "Anchor dimensions", settings$anchor_dimensions %||% 30,
                                         min = 2),
                            guided_numeric(ns("k_anchor"), "Anchor neighbors", settings$k_anchor %||% 10, min = 2),
                            guided_numeric(ns("k_weight"), "Anchor weighting neighbors", settings$k_weight %||% 75, min = 2),
                            guided_numeric(ns("dimensions"), "Clustering PCs", settings$dimensions %||% parameter_default("integration_dimensions"), min = 2, parameter = "integration_dimensions"),
                            guided_numeric(ns("resolution"), "Resolution", settings$resolution %||% parameter_default("integration_resolution"), min = 0.01,
                                         step = 0.1, parameter = "integration_resolution"),
                            guided_numeric(ns("neighbors"), "UMAP neighbors", settings$neighbors %||% parameter_default("integration_neighbors"), min = 2, parameter = "integration_neighbors"),
                            guided_numeric(ns("min_dist"), "UMAP minimum distance", settings$min_dist %||% parameter_default("integration_min_dist"),
                                         min = 0, max = 1, step = 0.05, parameter = "integration_min_dist"),
                            guided_numeric(ns("seed"), "Random seed", settings$seed %||% 42, min = 1),
                            guided_select(ns("cycle_regression"), "Regress cell-cycle scores using",
                                        c("None", "Human", "Mouse"), selected = settings$cycle_regression %||% "None")
                        )
                    ),
                    tags$div(class = "actions mt-2",
                        actionButton(ns("reset_integration"), "Reset to defaults"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("controls")),
                    uiOutput(ns("label_transfer_controls")),
                    uiOutput(ns("status_banner")),
                    tags$span(class = "visually-hidden", textOutput(ns("status")))
                ),
                uiOutput(ns("result"))
            )
        })

        observeEvent(input$reset_integration, {
            reset_parameter_defaults(session,
                numeric = c(ref_min_cells = "ref_min_cells", ref_min_features = "ref_min_features",
                            ref_max_features = "ref_max_features", ref_max_mito = "ref_max_mito", features = "features",
                            anchor_dimensions = "anchor_dimensions", dimensions = "integration_dimensions",
                            k_anchor = "k_anchor", k_weight = "k_weight", resolution = "integration_resolution",
                            neighbors = "integration_neighbors", min_dist = "integration_min_dist", seed = "seed"),
                checkboxes = c(use_qc = "integration_qc", ref_strict_mito = "ref_strict_mito",
                               skip_missing_mito = "skip_missing_mito", use_pop_exclude = "use_pop_exclude"),
                select = c(integration_method = "integration_method", cycle_regression = "cycle_regression"))
            exclusions$reset()
        })
        reference_qc <- reactive({
            maximum <- input$ref_max_features
            if (is.null(maximum) || is.na(maximum)) maximum <- Inf
            list(stage = "All", organ = "All", min_features = req(input$ref_min_features),
                 max_features = maximum, min_counts = 1, max_counts = Inf,
                 max_mito = req(input$ref_max_mito), mito_strict = isTRUE(input$ref_strict_mito),
                 skip_missing_mito = isTRUE(input$skip_missing_mito))
        })
        output$population_subset_ui <- renderUI({
            pop <- population()
            saved_pop <- isolate(project())$integration$settings$population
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
                population() %||% project()$integration$settings$population
            }
        })
        project_qc <- reactive(use_applied_qc(input$use_qc, qc))
        output$reference_name <- renderText({
            sample <- req(reference())
            sprintf("Reference %s · %s genes · %s cells", sample$name,
                    format(nrow(sample$counts), big.mark = ","), format(ncol(sample$counts), big.mark = ","))
        })
        output$qc_preview <- renderText({
            second <- req(reference())
            first <- req(project())$sample
            filters <- reference_qc()
            ex <- effective_exclude()
            pop_gate <- selected_population()
            tryCatch({
                eff_qc <- project_qc() %||% list(stage = "All", organ = "All", min_features = 1, max_features = Inf,
                                                 min_counts = 1, max_counts = Inf, max_mito = 100)
                merged_ex <- merge_exclude_lists(eff_qc$exclude %||% list(), ex)
                if (length(merged_ex)) eff_qc$exclude <- merged_ex
                project_wells <- scRNAStudio::integration_qc(first, eff_qc)
                proj_kept <- project_wells$well[project_wells$retained]
                if (!is.null(pop_gate)) {
                    gate_res <- tryCatch(do.call(scRNAStudio::query_population,
                        c(list(sample = first), utils::modifyList(pop_gate, list(qc = NULL, group_by = "")))), error = function(e) NULL)
                    if (!is.null(gate_res)) proj_kept <- intersect(proj_kept, gate_res$wells$well[gate_res$wells$matched %in% TRUE])
                }
                reference_wells <- scRNAStudio::integration_qc(second, filters, req(input$ref_min_cells))
                shared <- length(intersect(rownames(first$counts), rownames(second$counts)))
                sprintf("%s shared genes. Project retains %s of %s cells. Reference retains %s of %s cells.%s",
                        format(shared, big.mark = ","),
                        length(proj_kept), ncol(first$counts),
                        sum(reference_wells$retained), ncol(second$counts),
                        if (isTRUE(attr(reference_wells, "mito_filter_skipped"))) {
                            " Reference mitochondrial percentages are unavailable. The cutoff is skipped."
                        } else "")
            }, error = conditionMessage)
        })
        comparison_samples <- reactive({
            first <- req(project())$sample
            second <- req(reference())
            list(Project = first, Reference = second)
        })
        comparison_metrics <- reactive(lapply(comparison_samples(), scRNAStudio::qc_metrics))
        output$reference_hints <- renderUI({
            fields <- c("Detected genes" = "detected_genes", "Raw counts" = "total_counts", "Mitochondrial %" = "percent_mito")
            summarized <- lapply(comparison_metrics(), function(metrics) {
                vapply(fields, function(field) {
                    values <- metrics[[field]]
                    values <- values[is.finite(values)]
                    if (length(values)) paste(round(stats::quantile(values, c(.05, .5, .95)), 2), collapse = " · ") else "Unavailable"
                }, character(1L))
            })
            genes <- lapply(comparison_samples(), function(sample) rownames(sample$counts))
            exact <- length(intersect(genes[[1L]], genes[[2L]]))
            folded <- length(intersect(toupper(genes[[1L]]), toupper(genes[[2L]])))
            tags$details(tags$summary("Compare project and reference distributions"),
                tags$p("Each row shows the 5th percentile, median, and 95th percentile before filtering."),
                tags$table(class = "table table-sm",
                    tags$thead(tags$tr(tags$th("Measure"), tags$th("Project"), tags$th("Reference"))),
                    tags$tbody(lapply(names(fields), function(label) {
                        tags$tr(tags$th(scope = "row", label), tags$td(summarized$Project[[label]]),
                                tags$td(summarized$Reference[[label]]))
                    }))),
                if (folded > exact) studio_alert("warning", "Symbol casing mismatch detected",
                    tags$p(sprintf("%d additional symbols match when ignoring case. Review species and symbol casing before integration.",
                                   folded - exact))),
                studio_figure(ns, "integration_distributions", "QC distributions by dataset",
                    "These histograms show the imported cells before filtering. Detected genes and counts are shown on a log10 scale with linear tick marks.",
                    height = 550, downloads = figure_exports(ns, c(PNG = "compare_png", PDF = "compare_pdf", SVG = "compare_svg"))))
        })
        compare_distributions <- reactive({
            metrics <- comparison_metrics()
            rows <- lapply(names(metrics), function(dataset) {
                item <- metrics[[dataset]]
                values <- list("Detected genes (log10)" = log10(1 + item$detected_genes),
                               "Raw counts (log10)" = log10(1 + item$total_counts),
                               "Mitochondrial %" = item$percent_mito)
                do.call(rbind, lapply(names(values), function(metric) {
                    data.frame(dataset = dataset, metric = metric, value = values[[metric]])
                }))
            })
            data <- do.call(rbind, rows)
            data$dataset <- factor(data$dataset, names(metrics))
            log_axis_scale <- function() {
                candidates <- c(0, 5, 10, 25, 50, 100, 200, 500, 1000, 2500, 5000, 10000, 25000, 50000, 100000, 250000, 1000000)
                cand_x <- log10(1 + candidates)
                fmt <- function(v) ifelse(v >= 1e6, paste0(v / 1e6, "M"),
                                          ifelse(v >= 1000, paste0(v / 1000, "k"), as.character(v)))
                ggplot2::scale_x_continuous(
                    breaks = function(limits) {
                        keep <- cand_x[cand_x >= limits[1L] & cand_x <= limits[2L]]
                        if (length(keep) >= 2L) keep else pretty(limits)
                    },
                    labels = function(breaks) {
                        idx <- match(round(breaks, 8L), round(cand_x, 8L))
                        out <- character(length(breaks))
                        matched <- !is.na(idx)
                        out[matched] <- fmt(candidates[idx[matched]])
                        if (any(!matched)) {
                            raw_lbl <- round(pmax(0, 10^breaks[!matched] - 1))
                            out[!matched] <- format(raw_lbl, big.mark = ",", trim = TRUE)
                        }
                        out
                    },
                    guide = ggplot2::guide_axis(check.overlap = TRUE)
                )
            }
            plots <- lapply(unique(data$metric), function(metric) {
                rows <- data[data$metric == metric, , drop = FALSE]
                if (!any(is.finite(rows$value))) return(NULL)
                p <- ggplot2::ggplot(rows, ggplot2::aes(x = value, fill = dataset)) +
                    ggplot2::geom_histogram(bins = 35, show.legend = FALSE, na.rm = TRUE) +
                    ggplot2::facet_wrap(~dataset, drop = FALSE) +
                    ggplot2::scale_fill_manual(values = c(Project = "#6953bc", Reference = "#347f78")) +
                    ggplot2::labs(x = metric, y = "Cells") + ggplot2::theme_minimal()
                if (grepl("(log10)", metric, fixed = TRUE)) p <- p + log_axis_scale()
                p
            })
            patchwork::wrap_plots(Filter(Negate(is.null), plots), ncol = 1L)
        })
        output$integration_distributions <- renderPlot(compare_distributions())
        bind_figure_exports(input, output, "integration_distributions", "integration-qc", compare_distributions,
                            ids = c(png = "compare_png", pdf = "compare_pdf", svg = "compare_svg"))

        output$controls <- renderUI({
            if (!is.null(running())) return(actionButton(ns("cancel"), "Cancel analysis", class = "btn-outline-danger"))
            if (is.null(reference())) {
                return(studio_alert("info", "Reference dataset required",
                    tags$p("Click 'Load reference' above to open a second count matrix or Seurat object before running integration.")))
            }
            actionButton(ns("run"), "Run anchor integration", class = "btn-primary")
        })
        can_start <- function() {
            if (!is.null(analysis_busy())) {
                status("Finish or cancel the running analysis before starting another.")
                return(FALSE)
            }
            TRUE
        }
        draft <- reactive({
            ex <- effective_exclude()
            pop_gate <- selected_population()
            c(list(
                project_qc = project_qc(), reference_qc = reference_qc(),
                reference_min_cells = input$ref_min_cells %||% 0L,
                method = input$integration_method %||% "cca",
                features = input$features %||% 2000L, anchor_dimensions = input$anchor_dimensions %||% 30L,
                dimensions = input$dimensions %||% 15L, k_anchor = input$k_anchor %||% 10L,
                k_weight = input$k_weight %||% 75L, resolution = input$resolution %||% 1,
                neighbors = input$neighbors %||% 50L, min_dist = input$min_dist %||% 0.5,
                seed = input$seed %||% 42L, cycle_regression = input$cycle_regression %||% "None"
            ),
            if (!is.null(pop_gate)) list(population = pop_gate),
            if (length(ex)) list(exclude = ex))
        })
        output$label_transfer_controls <- renderUI({
            ref <- reference()
            if (is.null(ref)) return(NULL)
            ref_cols <- setdiff(names(ref$wells), c("well", "barcode", "plate_row", "plate_column"))
            tags$details(class = "mt-3",
                tags$summary("Reference label transfer (TransferData / MapQuery)"),
                tags$p(class = "studio-muted small",
                    "Project project cells onto the reference PCA/UMAP and transfer cell-type labels from any reference metadata column."),
                if (!length(ref_cols)) {
                    tags$p(class = "studio-muted small",
                        "No label metadata columns were found in this reference dataset (load a labeled Seurat RDS or attach metadata).")
                } else {
                    default_col <- intersect(c("cell_type", "celltype", "cluster_label", "seurat_clusters", "annotation", "label", "type"), ref_cols)[1L]
                    if (is.na(default_col)) default_col <- ref_cols[[1L]]
                    tagList(
                        tags$div(class = "actions query-controls",
                            guided_select(ns("ref_label_col"), "Reference label column",
                                          stats::setNames(ref_cols, ref_cols), selected = default_col),
                            guided_numeric(ns("transfer_dims"), "Transfer PCA dimensions", 20, min = 2, step = 1)
                        ),
                        tags$div(class = "actions",
                            actionButton(ns("run_transfer"), "Transfer labels & project", class = "btn-outline-primary"),
                            if (!is.null(edit_code)) actionButton(ns("transfer_edit_r"), "Edit transfer R")
                        )
                    )
                }
            )
        })
        transfer_draft <- reactive({
            ex <- effective_exclude()
            pop_gate <- selected_population()
            c(list(
                ref_label_col = input$ref_label_col %||% "",
                project_qc = project_qc(),
                reference_qc = reference_qc(),
                reference_min_cells = input$ref_min_cells %||% 0L,
                features = input$features %||% 2000L,
                dims = as.integer(input$transfer_dims %||% 20L),
                k_anchor = min(as.integer(input$k_anchor %||% 10L), 10L),
                k_weight = as.integer(input$k_weight %||% 50L),
                seed = as.integer(input$seed %||% 42L)
            ),
            if (!is.null(pop_gate)) list(population = pop_gate),
            if (length(ex)) list(exclude = ex))
        })
        observeEvent(input$transfer_edit_r, {
            if (is.null(edit_code)) return()
            if (is.null(reference())) {
                status("Open a reference dataset before opening the label-transfer script.")
                return()
            }
            edit_code("label_transfer", transfer_draft(), reference = reference())
        }, ignoreInit = TRUE)
        observeEvent(input$run_transfer, {
            req(is.null(running()), can_start())
            sample <- req(project())$sample
            second <- req(reference())
            settings <- transfer_draft()
            if (!nzchar(settings$ref_label_col)) {
                status("Select a reference metadata column to transfer.")
                return()
            }
            log <- tempfile("scrna-transfer-")
            task <- tryCatch(future::future({
                report <- function(step) cat(step, "\n", file = log, append = TRUE)
                do.call(scRNAStudio::transfer_reference_labels,
                        c(list(sample = sample, reference = second, progress = report), settings))
            }, globals = list(sample = sample, second = second, settings = settings, log = log),
               seed = TRUE), error = identity)
            if (inherits(task, "error")) {
                unlink(log)
                status(conditionMessage(task))
                return()
            }
            analysis_busy("Label transfer")
            running(list(kind = "Label transfer", task = task, log = log, settings = settings, reference = second,
                         started_at = Sys.time()))
        }, ignoreInit = TRUE)
        observeEvent(input$edit_r, {
            if (is.null(edit_code)) return()
            if (is.null(reference())) {
                status("Open a reference dataset before opening the integration script.")
                return()
            }
            edit_code("integration", draft(), reference = reference())
        })
        start_integration <- function() {
            req(is.null(running()), can_start())
            sample <- req(project())$sample
            second <- req(reference())
            settings <- draft()
            log <- tempfile("scrna-integration-")
            task <- tryCatch(future::future({
                report <- function(step) cat(step, "\n", file = log, append = TRUE)
                do.call(scRNAStudio::integrate_reference,
                        c(list(sample = sample, reference = second, progress = report), settings))
            }, globals = list(sample = sample, second = second, settings = settings, log = log),
               seed = TRUE), error = identity)
            if (inherits(task, "error")) {
                unlink(log)
                status(conditionMessage(task))
                return()
            }
            analysis_busy("Reference integration")
            running(list(kind = "Integration", task = task, log = log, settings = settings, reference = second,
                         started_at = Sys.time()))
        }
        observeEvent(input$run, start_integration(), ignoreInit = TRUE)
        observeEvent(input$rerun_integration, start_integration(), ignoreInit = TRUE)
        observeEvent(input$cancel, {
            cancel()
            status("Analysis cancelled.")
        }, ignoreInit = TRUE)
        observe({
            job <- req(running())
            if (!future::resolved(job$task)) {
                invalidateLater(300)
                return()
            }
            result <- tryCatch(future::value(job$task), error = identity)
            finish(job)
            if (inherits(result, "error")) {
                status(conditionMessage(result))
            } else if (job$kind == "Integration") {
                checkpoint(list(object = result, settings = job$settings, reference = job$reference))
                markers(NULL)
                status("Reference integration complete.")
            } else if (job$kind == "Label transfer") {
                label_transfer(result)
                status(sprintf("Reference label transfer complete (%s cells predicted across %d labels).",
                               nrow(result$predictions), nrow(result$summary)))
            } else {
                markers(result)
                status(sprintf("RNA marker comparison complete. %s marker rows returned.", nrow(result)))
            }
        })

        progress_info <- reactive({
            job <- running()
            if (is.null(job)) return(list(active = FALSE, text = status(), step = 0L, total = 0L, elapsed = 0L))
            invalidateLater(300)
            lines <- if (file.exists(job$log)) readLines(job$log, warn = FALSE) else character()
            lines <- lines[nzchar(lines)]
            elapsed <- max(0L, as.integer(round(difftime(Sys.time(), job$started_at, units = "secs"))))
            total <- if (identical(job$kind, "Integration")) 6L else if (identical(job$kind, "Label transfer")) 4L else 1L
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
            is_err <- grepl("error|cancel|finish|open|select|too few", txt, ignore.case = TRUE)
            is_ok <- grepl("complete", txt, ignore.case = TRUE)
            studio_alert(if (is_ok) "success" else if (is_err) "warning" else "info", NULL, tags$p(txt))
        })

        output$result <- renderUI({
            saved <- checkpoint()
            lt <- label_transfer()
            if (is.null(saved$object) && is.null(lt)) {
                return(studio_canvas_empty("layer-group", "Explore a joint embedding or transfer reference labels",
                    "Load a reference, review shared genes and QC, then run CCA/RPCA anchor integration or reference label transfer."))
            }
            joint_panel <- if (is.null(saved$object)) {
                studio_canvas_empty("layer-group", "No anchor integration run yet",
                    "Click 'Run anchor integration' on the left to build a joint CCA or RPCA embedding.")
            } else {
                details <- SeuratObject::Misc(saved$object, slot = "studio_integration")
                clusters <- levels(SeuratObject::Idents(saved$object))
                tagList(
                    tags$h3("Joint analysis"),
                    tags$p(sprintf("Reference %s · %s anchors · %s project cells · %s reference cells · %s integrated features",
                                   saved$reference$name, details$method %||% "CCA", details$project_wells,
                                   details$reference_wells, details$integration_features)),
                    if (isTRUE(details$reference_mito_filter_skipped)) {
                        studio_alert("info", NULL, tags$p("Reference mitochondrial percentages were unavailable, so the run skipped that cutoff."))
                    },
                    if (!identical(reference(), saved$reference)) {
                        studio_alert("warning", "Reference dataset changed",
                            tags$p("This result uses the previous reference. Run integration to update it."),
                            actions = actionButton(ns("rerun_integration"), "Rerun integration", class = "btn-sm btn-primary"))
                    },
                    if (!is.null(saved$settings$project_qc) && !identical(qc(), saved$settings$project_qc)) {
                        studio_alert("warning", "Project QC changed",
                            tags$p("Project QC has changed. Run integration to use the current filters."),
                            actions = actionButton(ns("rerun_integration"), "Rerun integration", class = "btn-sm btn-primary"))
                    },
                    studio_next_step("Inspect the joint embedding or create custom figures in Plots & Dot Plots:",
                        studio_link("Plots & Dot Plots →", "plots", class = "btn btn-sm btn-outline-primary")),
                    tags$div(class = "actions query-controls",
                        guided_select(ns("view"), "View",
                                    c("Project and reference", "Clusters", "RNA expression", "Stacked RNA violins")),
                        conditionalPanel("['RNA expression','Stacked RNA violins'].includes(input.view)", ns = ns,
                                         gene_selector(ns("genes"), "Up to six RNA genes", parameter = "integration_genes", max_items = 6L),
                                         uiOutput(ns("genes_feedback")))
                    ),
                    conditionalPanel("input.view !== 'Stacked RNA violins'", ns = ns,
                        embedding_controls(ns, "input.view !== 'RNA expression'", labels = FALSE)),
                    studio_figure(ns, "plot", "Integrated results",
                        "Anchor integration aligns shared structure between the project and reference (CCA or RPCA). UMAP uses the integrated PCs. Expression views use normalized RNA expression from the original assay.",
                        height = 460, downloads = figure_exports(ns), edit = !is.null(edit_code)),
                    tags$div(class = "actions",
                        downloadButton(ns("embeddings"), "Download cell coordinates CSV"),
                        downloadButton(ns("object"), "Download integrated Seurat RDS"),
                        downloadButton(ns("script"), "Download integration R script")
                    ),
                    tags$h3("RNA markers"),
                    tags$div(class = "actions query-controls",
                        guided_select(ns("cluster"), "Cluster", clusters),
                        actionButton(ns("find_markers"), "Compare with all remaining cells")
                    ),
                    uiOutput(ns("marker_results"))
                )
            }
            transfer_panel <- if (is.null(lt)) {
                studio_canvas_empty("tags", "No label transfer run yet",
                    "Expand 'Reference label transfer (TransferData / MapQuery)' on the left, choose a reference label column, and click 'Transfer labels & project'.")
            } else {
                tagList(
                    tags$h3(sprintf("Transferred labels (%s)", lt$settings$ref_label_col)),
                    tags$p(class = "studio-muted small",
                        sprintf("Predicted %s project cells across %d reference labels using %d shared genes and %d PCA dimensions.",
                                format(nrow(lt$predictions), big.mark = ","), nrow(lt$summary),
                                lt$settings$shared_genes, lt$settings$dims)),
                    tags$div(class = "actions mb-2",
                        if (is.function(attach_labels)) actionButton(ns("attach_predicted_labels"),
                            "Attach predicted labels to project metadata", class = "btn-primary btn-sm"),
                        downloadButton(ns("transfer_csv"), "Download predictions CSV")
                    ),
                    studio_figure(ns, "transfer_plot",
                        if (isTRUE(lt$settings$projected_umap)) "Query projection on reference UMAP" else "Prediction confidence distribution",
                        if (isTRUE(lt$settings$projected_umap)) {
                            "Project cells mapped onto the reference UMAP via Seurat::MapQuery(), colored by predicted cell type."
                        } else {
                            "Distribution of maximum TransferData() prediction scores across project cells."
                        },
                        height = 420, downloads = figure_exports(ns, c(PNG = "transfer_png", PDF = "transfer_pdf", SVG = "transfer_svg"))),
                    tags$h4(class = "mt-3", "Predicted label summary"),
                    DT::DTOutput(ns("transfer_summary")),
                    tags$details(class = "mt-2", tags$summary("Per-cell predictions"),
                        DT::DTOutput(ns("transfer_predictions")))
                )
            }
            bslib::navset_card_underline(id = ns("integration_tabs"),
                selected = if (!is.null(lt) && is.null(saved$object)) "transfer" else "joint",
                bslib::nav_panel("Anchor Integration", value = "joint", joint_panel),
                bslib::nav_panel("Label Transfer", value = "transfer", transfer_panel)
            )
        })

        plot <- reactive({
            object <- req(checkpoint())$object
            view <- req(input$view)
            point_size <- if (view != "Stacked RNA violins") embedding_point_size(input$point_size)
            if (view == "Project and reference") {
                return(Seurat::DimPlot(object, reduction = "umap", group.by = "integration_source",
                                      order = "Project", cols = embedding_colors(input$embedding_palette, 2L),
                                      pt.size = point_size, label = isTRUE(input$embedding_labels), repel = TRUE))
            }
            if (view == "Clusters") return(Seurat::DimPlot(object, reduction = "umap",
                cols = embedding_colors(input$embedding_palette, nlevels(SeuratObject::Idents(object))),
                pt.size = point_size, label = isTRUE(input$embedding_labels), repel = TRUE))
            genes <- parse_gene_list(input$genes)
            validate(need(length(genes) > 0L && length(genes) <= 6L, "Select or enter one to six RNA gene names."))
            absent <- setdiff(genes, rownames(object[["RNA"]]))
            validate(need(!length(absent), paste("Genes absent from the RNA assay:", paste(absent, collapse = ", "))))
            if (view == "RNA expression") {
                return(Seurat::FeaturePlot(object, features = genes, reduction = "umap", assay = "RNA",
                                           pt.size = point_size, cols = expression_colors(input$expression_palette)))
            }
            Seurat::VlnPlot(object, features = genes, assay = "RNA", layer = "data",
                            group.by = "seurat_clusters", stack = TRUE, flip = TRUE, pt.size = 0, add.noise = FALSE)
        })
        output$plot <- renderPlot(plot())
        bind_figure_exports(input, output, "plot", "reference-umap", plot)
        output$embeddings <- downloadHandler("reference-integration-cells.csv", function(file) {
            object <- req(checkpoint())$object
            metadata <- object[[]]
            columns <- names(metadata)
            coordinates <- SeuratObject::Embeddings(object, "umap")
            table <- data.frame(id = rownames(coordinates), metadata[rownames(coordinates), columns], coordinates)
            utils::write.csv(table, file, row.names = FALSE, na = "")
        })
        output$object <- downloadHandler("reference-integration.rds", function(file) {
            saveRDS(req(checkpoint())$object, file)
        })
        output$script <- downloadHandler("run-reference-integration.R", function(file) {
            code <- r_code_script("integration", req(checkpoint())$settings, standalone = TRUE)
            writeLines(code, file, useBytes = TRUE)
        })

        observeEvent(input$find_markers, {
            req(is.null(running()), can_start())
            object <- req(checkpoint())$object
            cluster <- req(input$cluster)
            counts <- table(SeuratObject::Idents(object))
            if (!cluster %in% names(counts) || counts[[cluster]] < 3L || sum(counts) - counts[[cluster]] < 3L) {
                status("Select a cluster with at least three cells on each side of the comparison.")
                return()
            }
            log <- tempfile("scrna-integration-")
            task <- tryCatch(future::future({
                cat("Comparing RNA markers\n", file = log)
                values <- Seurat::FindMarkers(object, ident.1 = cluster, assay = "RNA", verbose = FALSE)
                data.frame(gene = rownames(values), cluster = rep(cluster, nrow(values)),
                           assay = rep("RNA", nrow(values)), values, row.names = NULL)
            }, globals = list(object = object, cluster = cluster, log = log),
               seed = TRUE), error = identity)
            if (inherits(task, "error")) {
                unlink(log)
                status(conditionMessage(task))
                return()
            }
            analysis_busy("Integration markers")
            running(list(kind = "Marker comparison", task = task, log = log, started_at = Sys.time()))
        }, ignoreInit = TRUE)
        output$marker_results <- renderUI({
            req(markers())
            tagList(DT::DTOutput(ns("marker_table")), downloadButton(ns("marker_csv"), "Download RNA marker CSV"))
        })
        output$marker_table <- DT::renderDT(studio_table(req(markers())))
        output$marker_csv <- downloadHandler("integration-rna-markers.csv", function(file) {
            utils::write.csv(req(markers()), file, row.names = FALSE)
        })
        transfer_plot_reactive <- reactive({
            lt <- req(label_transfer())
            if (isTRUE(lt$settings$projected_umap) && "ref.umap" %in% SeuratObject::Reductions(lt$query)) {
                n_lbl <- length(unique(lt$predictions$predicted_label))
                Seurat::DimPlot(lt$query, reduction = "ref.umap", group.by = "predicted.celltype",
                                cols = embedding_colors("Okabe-Ito", n_lbl), label = TRUE, repel = TRUE) +
                    ggplot2::labs(title = sprintf("Query mapped to reference (%s)", lt$settings$ref_label_col))
            } else {
                ggplot2::ggplot(lt$predictions, ggplot2::aes(x = prediction_score, fill = predicted_label)) +
                    ggplot2::geom_histogram(bins = 25L, color = "white", linewidth = 0.2) +
                    ggplot2::theme_minimal() +
                    ggplot2::labs(title = sprintf("Label transfer confidence (%s)", lt$settings$ref_label_col),
                                  x = "Prediction score", y = "Cells", fill = "Predicted label")
            }
        })
        output$transfer_plot <- renderPlot(transfer_plot_reactive())
        bind_figure_exports(input, output, "transfer_plot", "reference-label-transfer", transfer_plot_reactive,
                            ids = c(png = "transfer_png", pdf = "transfer_pdf", svg = "transfer_svg"))
        output$transfer_summary <- DT::renderDT(studio_table(req(label_transfer())$summary))
        output$transfer_predictions <- DT::renderDT(studio_table(req(label_transfer())$predictions))
        output$transfer_csv <- downloadHandler("reference-label-predictions.csv", function(file) {
            utils::write.csv(req(label_transfer())$predictions, file, row.names = FALSE)
        })
        observeEvent(input$attach_predicted_labels, {
            req(is.function(attach_labels))
            lt <- req(label_transfer())
            attach_labels(lt$predictions)
        }, ignoreInit = TRUE)
        reactive({
            saved <- checkpoint()
            lt <- label_transfer()
            if (is.null(saved) && is.null(lt)) return(NULL)
            if (is.null(saved)) saved <- list(reference = reference())
            saved$markers <- markers()
            saved$label_transfer <- lt
            saved
        })
    })
}
