library(shiny)

source("ui/parameter-catalog.R", local = TRUE)
source("ui/query-controls.R", local = TRUE)
source("ui/path-picker.R", local = TRUE)
source("ui/plate-editor.R", local = TRUE)
source("ui/import.R", local = TRUE)
source("ui/analysis-chooser.R", local = TRUE)
source("ui/gene-counts.R", local = TRUE)
source("ui/population-counts.R", local = TRUE)
source("ui/bubble-plots.R", local = TRUE)
source("ui/plots.R", local = TRUE)
source("ui/qc-comparison.R", local = TRUE)
source("ui/network.R", local = TRUE)
source("ui/cell-filter.R", local = TRUE)
source("ui/quality-control.R", local = TRUE)
source("ui/cell-cycle.R", local = TRUE)
source("ui/clustering.R", local = TRUE)
source("ui/reference-integration.R", local = TRUE)

source("ui/r-code-scripts.R", local = TRUE)
source("ui/r-code-worker.R", local = TRUE)
source("ui/r-code.R", local = TRUE)
source("ui/local-help.R", local = TRUE)
source("ui/workspace.R", local = TRUE)

future::plan(future::multisession, workers = I(1L))

ui <- studio_ui()

server <- function(input, output, session) {
    code_data <- reactiveVal()
    code_result <- reactiveVal()
    send_to_code <- function(...) open_code(...)
    ask_ai_proxy <- function(...) ask_about(...)
    navigate <- function(view) bslib::nav_select("workspace", view, session = session)
    roots <- studio_file_roots()

    has_downstream <- function() {
        (exists("qc_raw", inherits = TRUE) && is.function(qc_raw) && !is.null(isolate(qc_raw()))) ||
        (exists("cell_filter", inherits = TRUE) && is.function(cell_filter) && !is.null(isolate(cell_filter()))) ||
        (exists("clustering", inherits = TRUE) && is.function(clustering) && !is.null(isolate(clustering()))) ||
        (exists("integration", inherits = TRUE) && is.function(integration) && !is.null(isolate(integration())))
    }
    plate_profiles <- reactiveVal(list())
    project <- import_server(
        "import", roots = roots, code_state = code_data, navigate = navigate,
        qc = reactive(if (exists("qc", inherits = TRUE) && is.function(qc)) qc() else NULL),
        has_downstream_results = has_downstream,
        plate_profiles = plate_profiles
    )
    qc_profiles <- reactiveVal()
    qc_exclude_sync <- reactiveVal()
    qc_raw <- quality_control_server("qc", project, qc_profiles, edit_code = send_to_code, ask_ai = ask_ai_proxy)
    cell_filter <- cell_filter_server("cell_filter", project, qc_raw, edit_code = send_to_code,
                                      external_exclude = qc_exclude_sync)
    qc <- reactive(scRNAStudio::combine_qc_filter(qc_raw(), cell_filter()))
    analysis_busy <- reactiveVal()
    observe({
        busy <- analysis_busy()
        if (is.null(busy) || !nzchar(busy)) {
            session$sendCustomMessage("studio_r_busy", list(active = FALSE))
        } else {
            detail <- switch(busy,
                "R Code" = "Executing your R script in the background R session…",
                "Clustering" = "Running Seurat PCA, clustering, and UMAP in R…",
                "Cluster markers" = "Computing differential marker genes across clusters in R…",
                "Reference integration" = "Aligning datasets and computing joint UMAP in R…",
                "Integration markers" = "Computing integrated marker genes in R…",
                "Label transfer" = "Transferring reference cell-type labels in R…",
                "Computing in R — results will appear automatically when ready."
            )
            session$sendCustomMessage("studio_r_busy", list(
                active = TRUE,
                title = sprintf("R is running %s…", busy),
                detail = detail
            ))
        }
    })
    suggested_gate <- reactiveVal()
    population <- population_counts_server("population", project, qc, edit_code = send_to_code,
                                            suggested_gate = suggested_gate,
                                            sync_qc_exclude = function(ex) qc_exclude_sync(list(exclude = ex, at = Sys.time())))
    clustering <- clustering_server("cluster", project, qc, analysis_busy, edit_code = send_to_code,
                                    population = population, ask_ai = ask_ai_proxy)
    attach_predicted_labels <- function(pred_df) {
        cur <- isolate(project())
        req(!is.null(cur), is.data.frame(pred_df), nrow(pred_df) > 0L)
        sample <- cur$sample
        keep <- pred_df$well %in% sample$wells$well
        pred_df <- pred_df[keep, , drop = FALSE]
        if (!nrow(pred_df)) {
            showNotification("No predicted cell IDs matched the active project.", type = "warning")
            return(invisible(FALSE))
        }
        sample <- scRNAStudio::set_count_metadata(sample, "predicted_label", pred_df$well, pred_df$predicted_label)
        sample <- scRNAStudio::set_count_metadata(sample, "prediction_score", pred_df$well,
                                                  as.character(round(pred_df$prediction_score, 4L)))
        cur_clust <- isolate(clustering())
        if (!is.null(cur_clust) && inherits(cur_clust$object, "Seurat")) {
            obj_cells <- colnames(cur_clust$object)
            idx <- match(obj_cells, pred_df$well)
            cur_clust$object$predicted_label <- ifelse(is.na(idx), NA_character_, pred_df$predicted_label[idx])
            cur_clust$object$prediction_score <- ifelse(is.na(idx), NA_real_, pred_df$prediction_score[idx])
        }
        project(list(
            sample = sample,
            query = isolate(query()),
            qc = isolate(qc_raw()),
            cell_filter = isolate(cell_filter()),
            clustering = cur_clust,
            integration = isolate(integration()),
            population = isolate(population()),
            bubble_plot = isolate(bubble_plot()),
            plot = isolate(plot()),
            qc_profiles = isolate(qc_profiles()),
            plate_profiles = isolate(plate_profiles()),
            code = isolate(code_data()),
            label_tables = cur$label_tables,
            demo = cur$demo
        ))
        showNotification(sprintf("Attached predicted_label & prediction_score for %s cells to project metadata.",
                                 format(nrow(pred_df), big.mark = ",")), type = "message")
        invisible(TRUE)
    }
    integration <- reference_integration_server("integration", project, qc, analysis_busy, roots = roots,
                                                edit_code = send_to_code, population = population,
                                                attach_labels = attach_predicted_labels)
    analysis_chooser_server("analysis", project, qc = qc, clustering = clustering)
    bubble_plot <- bubble_plots_server("bubble", project, qc, edit_code = send_to_code, population = population)
    plot <- plots_server("plots", project, qc, population, clustering, integration, edit_code = send_to_code)
    query <- gene_counts_server("counts", project, qc, edit_code = send_to_code, population = population)
    open_code <- r_code_server("code", project, clustering, integration, analysis_busy, code_data, navigate,
                               code_result = code_result, ask_ai = ask_ai_proxy)
    ask_about <- local_help_server(
        "local_help", project, open_code,
        function(draft) {
            suggested_gate(draft)
            navigate("population")
        },
        workspace = reactive(input$workspace),
        qc_raw = qc_raw,
        cell_filter = cell_filter,
        qc = qc,
        population = population,
        clustering = clustering,
        integration = integration,
        code_state = code_data,
        code_result = code_result
    )
    observeEvent(input$studio_ask_parameter, {
        context <- input$studio_ask_parameter
        req(context$key %in% names(studio_parameters), is.character(context$label), length(context$label) == 1L)
        ask_about(context$key, context$label)
    })
    observeEvent(input$studio_ai_prompt, {
        prompt <- input$studio_ai_prompt$prompt
        req(is.character(prompt), length(prompt) == 1L, nzchar(prompt))
        ask_about(question = prompt)
    })
    observeEvent(input$open_local_help, ask_about())
    observeEvent(input$sidebar_local_help, ask_about())
    views <- c("home", "data", "qc", "cell_filter", "counts", "population", "plots", "cluster", "integration", "code", "help")
    observeEvent(input$studio_navigate, {
        req(input$studio_navigate %in% views)
        navigate(input$studio_navigate)
    })

    output$home_pipeline <- renderUI({
        loaded <- project()
        has_data <- !is.null(loaded)
        has_qc <- !is.null(qc_raw())
        has_filter <- !is.null(cell_filter())
        clust <- clustering()
        busy <- analysis_busy() %||% ""
        step1_state <- if (has_data) list("Done", "complete") else list("Start here", "ready")
        step2_state <- if (has_qc) list("Done", "complete") else if (has_data) list("Ready", "ready") else list("Not started", "idle")
        step3_state <- if (has_filter) list("Done", "complete") else if (has_qc || has_data) list("Optional", "ready") else list("Not started", "idle")
        step4_state <- if (busy %in% c("Clustering", "Cluster markers")) {
            list("Running", "running")
        } else if (!is.null(clust)) {
            if (identical(clust$qc, qc())) list("Done", "complete") else list("Needs update", "stale")
        } else if (!is.null(qc())) list("Ready", "ready") else list("Not started", "idle")
        step5_state <- if (!is.null(plot()) || !is.null(bubble_plot())) list("Done", "complete") else if (has_data) list("Ready", "ready") else list("Not started", "idle")

        step_card <- function(num, title, desc, state, view) {
            tags$a(href = paste0("#", view, "-panel"), "data-studio-view" = view,
                   class = paste("studio-step", paste0("is-", state[[2L]])),
                tags$div(class = "studio-step-top",
                    tags$span(class = "studio-step-num", num),
                    tags$span(class = paste("studio-step-badge", paste0("is-", state[[2L]])), state[[1L]])),
                tags$strong(title),
                tags$small(desc)
            )
        }
        tags$section(class = "studio-pipeline-card",
            tags$div(class = "studio-pipeline-head",
                tags$h2("Guided Analysis Pipeline"),
                tags$div(class = "actions mb-0",
                    studio_link("View full roadmap", "help", class = "btn btn-sm btn-outline-secondary"),
                    tags$a(href = "guide-slides.html", target = "_blank", rel = "noopener noreferrer",
                           class = "btn btn-sm btn-outline-primary", "Onboarding slides"),
                    tags$a(href = "guide-slides.html?mode=handout", target = "_blank", rel = "noopener noreferrer",
                           class = "btn btn-sm btn-outline-secondary", "Printable handout"))),
            tags$div(class = "studio-pipeline-stepper",
                step_card("1", "Load & Annotate", "Import counts and annotate samples or plates", step1_state, "data"),
                step_card("2", "Quality Control", "Inspect metrics and filter damaged cells", step2_state, "qc"),
                step_card("3", "Filter Cells", "Remove cells or wells by metadata or genes", step3_state, "cell_filter"),
                step_card("4", "Cluster & Label", "UMAP, markers, and biological cell types", step4_state, "cluster"),
                step_card("5", "Plot & Export", "Custom figures, dot plots, and R scripts", step5_state, "plots")
            )
        )
    })

    demo_dismissed <- reactiveVal(FALSE)
    observeEvent(input[["import-demo"]], demo_dismissed(FALSE))
    observeEvent(input$dismiss_demo_guide, demo_dismissed(TRUE))
    output$home_demo <- renderUI({
        loaded <- project()
        if (!isTRUE(loaded$demo) || isTRUE(demo_dismissed())) return(NULL)
        clust <- clustering()
        done_load <- TRUE
        done_qc <- !is.null(qc())
        done_clust <- !is.null(clust) && identical(clust$qc, qc())
        done_markers <- !is.null(clust$markers) && nrow(clust$markers) > 0L
        done_label_plot <- length(clust$labels) > 0L || !is.null(plot()) || !is.null(bubble_plot())

        check_row <- function(done, label, view = NULL, link_text = NULL) {
            tags$li(class = if (done) "is-done" else NULL,
                studio_icon(if (done) "circle-check" else "circle"),
                tags$span(label),
                if (!is.null(view) && !done) studio_link(link_text, view, class = "btn btn-sm btn-outline-primary"))
        }
        tags$div(class = "studio-demo-guide studio-demo-checklist",
            tags$div(class = "studio-demo-head",
                tags$div(
                    tags$strong("PBMC 3k Guided Tour"),
                    tags$p("Complete these five steps to practice a full single-cell workflow from raw counts to labeled UMAP and plots.")
                ),
                actionButton("dismiss_demo_guide", "Dismiss", class = "btn-sm btn-outline-secondary")
            ),
            tags$ol(class = "studio-checklist-items",
                check_row(done_load, "1. PBMC 3k counts loaded (2,700 cells)"),
                check_row(done_qc, "2. Compare and apply Quality Control filters (e.g. Standard 10x starter)", "qc", "Open QC →"),
                check_row(done_clust, "3. Run PCA, Clustering & UMAP (try 10 PCs, resolution 0.5)", "cluster", "Open Clustering →"),
                check_row(done_markers, "4. Run Find Markers (All clusters) to discover canonical signatures", "cluster", "Find Markers →"),
                check_row(done_label_plot, "5. Label clusters (e.g. CD3D T cells, MS4A1 B cells) or create a Dot/Violin Plot", "plots", "Open Plots →")
            ),
            tags$a("10x Genomics · Dataset and attribution",
                   href = "https://www.10xgenomics.com/datasets/3-k-pbm-cs-from-a-healthy-donor-1-standard-1-1-0",
                   target = "_blank", rel = "noopener noreferrer")
        )
    })
    output$studio_has_data <- reactive(!is.null(project()))
    outputOptions(output, "studio_has_data", suspendWhenHidden = FALSE)
    status_dot <- function(label, state) {
        tags$span(class = paste("studio-status-dot", paste0("is-", state)),
                  title = label, tags$span(class = "visually-hidden", label))
    }
    output$nav_status_data <- renderUI(if (!is.null(project())) status_dot("Dataset loaded", "complete"))
    output$nav_status_qc <- renderUI({
        if (!is.null(qc_raw())) status_dot("QC filters applied", "complete") else
            if (!is.null(project())) status_dot("Ready", "ready")
    })
    output$nav_status_cell_filter <- renderUI({
        if (!is.null(cell_filter())) status_dot("Well/cell filter applied", "complete") else
            if (!is.null(qc_raw())) status_dot("Ready", "ready")
    })
    output$nav_status_cluster <- renderUI({
        if ((analysis_busy() %||% "") %in% c("Clustering", "Cluster markers")) status_dot("Running", "running") else
            if (!is.null(clustering())) {
                if (identical(clustering()$qc, qc())) status_dot("Completed", "complete") else
                    status_dot("QC changed", "stale")
            } else if (!is.null(project())) status_dot("Ready", "ready")
    })
    output$nav_status_integration <- renderUI({
        if ((analysis_busy() %||% "") %in% c("Reference integration", "Integration markers", "Label transfer")) status_dot("Running", "running") else
            if (!is.null(integration()$object) || !is.null(integration()$label_transfer)) {
                used <- integration()$settings$project_qc
                if (!is.null(used) && !identical(used, qc())) status_dot("QC changed", "stale") else
                    status_dot("Completed", "complete")
            } else if (!is.null(project())) status_dot("Ready", "ready")
    })
    retained <- reactive({
        sample <- req(project())$sample
        if (is.null(qc())) return(ncol(sample$counts))
        sum(scRNAStudio::evaluate_qc(sample, qc())$retained)
    })
    output$project_status <- renderUI({
        loaded <- project()
        if (is.null(loaded)) return(tags$span(class = "studio-project-name", "No project open"))
        sample <- loaded$sample
        number <- function(x) format(x, big.mark = ",", trim = TRUE)
        tagList(tags$strong(class = "studio-project-name", sample$name),
                tags$span(class = "studio-pill", paste0(number(retained()), " / ",
                    number(ncol(sample$counts)), " cells · ", number(nrow(sample$counts)), " genes")),
                if (!is.null(qc_raw())) tags$span(class = "studio-pill", "QC applied"),
                if (!is.null(cell_filter())) tags$span(class = "studio-pill",
                    if (scRNAStudio::is_plate_dataset(sample)) "Wells filtered" else "Cells filtered"),
                if (!is.null(analysis_busy())) tags$span(class = "studio-pill studio-busy", analysis_busy()))
    })
    save_project <- function(file) {
        code <- code_data()
        code$draft <- input[["code-editor"]] %||% code$draft
        scRNAStudio::save_count_project(file, req(project())$sample, query(), qc_raw(), clustering(),
                                         population(), bubble_plot(), integration(), qc_profiles(), code,
                                         plot = plot(), cell_filter = cell_filter(),
                                         plate_profiles = plate_profiles())
    }
    output$save_project <- downloadHandler("scrna-studio-project.rds", save_project)
    if (studio_window()) {
        observeEvent(input$window_save, {
            path <- input$window_save
            saved <- tryCatch({
                if (!is.character(path) || length(path) != 1L || tolower(tools::file_ext(path)) != "rds")
                    stop("Choose an .rds file.")
                save_project(path)
                showNotification(paste("Saved", basename(path)), type = "message")
                TRUE
            }, error = function(e) {
                showNotification(paste("Could not save project.", conditionMessage(e)), type = "error")
                FALSE
            })
            cat(if (saved) "STUDIO_SAVED\n" else "STUDIO_SAVE_FAILED\n")
            flush(stdout())
        })
        # A renderer crash must not leave the private R session listening.
        session$onSessionEnded(function() shiny::stopApp())
    }
    output$export_metadata <- downloadHandler("cell-metadata.csv", function(file) {
        utils::write.csv(req(project())$sample$wells, file, row.names = FALSE, na = "")
    })
    output$export_object <- downloadHandler("seurat-object.rds", function(file) {
        saved <- req(clustering())
        saveRDS(apply_cluster_labels(saved$object, saved$labels), file)
    })
    observeEvent(input$export_project, {
        req(project())
        showModal(modalDialog(title = "Export project data",
            tags$div(class = "actions", downloadButton("export_metadata", "Cell metadata CSV"),
                     if (!is.null(clustering())) downloadButton("export_object", "Clustered Seurat object")),
            easyClose = TRUE, footer = modalButton("Done")))
    })
    net_status <- reactiveVal()
    observe({
        net_status(studio_current_network_status(session))
    })
    output$network_button_ui <- renderUI({
        st <- net_status() %||% studio_current_network_status(session)
        label <- if (st$lan) sprintf("LAN :%d", st$port) else "Local only"
        icon_name <- if (st$lan) "wifi" else "lock"
        cls <- if (st$lan) "btn-sm btn-warning" else "btn-sm btn-outline-secondary"
        actionButton("open_network", label, icon = studio_icon(icon_name), class = cls,
                     title = "Configure local network (LAN) sharing")
    })
    observeEvent(input$open_network, {
        st <- studio_current_network_status(session)
        net_status(st)
        showModal(studio_network_modal_ui(st, session$clientData$url_hostname %||% ""))
    })
    observeEvent(input$apply_network_mode, {
        st <- studio_current_network_status(session)
        req(!studio_window(), !st$in_container, st$supervised)
        want_lan <- identical(input$network_mode, "lan")
        port_num <- suppressWarnings(as.integer(input$network_port))
        if (length(port_num) != 1L || is.na(port_num) || port_num < 1024L || port_num > 65535L) {
            showNotification("Enter a port number between 1024 and 65535.", type = "error")
            return()
        }
        if (isTRUE(input$network_remember)) {
            studio_write_network_config(want_lan, port_num)
        } else {
            studio_clear_network_config()
        }
        cur_host <- session$clientData$url_hostname %||% "127.0.0.1"
        local_browser <- cur_host %in% c("127.0.0.1", "localhost", "::1", "")
        target_url <- if (want_lan) {
            sprintf("http://%s:%d/", if (nzchar(cur_host)) cur_host else "127.0.0.1", port_num)
        } else if (local_browser) {
            sprintf("http://127.0.0.1:%d/", port_num)
        } else ""
        removeModal()
        session$sendCustomMessage("studio_reconnecting", list(url = target_url, lan = want_lan, port = port_num))
        later::later(function() shiny::stopApp(list(restart = TRUE, lan = want_lan, port = port_num)), delay = 0.25)
    })
    if (identical(Sys.getenv("SCRNA_STUDIO_DESKTOP"), "1")) {
        observeEvent(input$quit_studio, {
            showModal(modalDialog(title = "Quit scRNA Studio?",
                tags$p("Save your project before quitting if you want to keep this session's changes."),
                footer = tagList(modalButton("Keep working"), actionButton("confirm_quit", "Quit"))))
        })
        observeEvent(input$confirm_quit, shiny::stopApp())
    }
}

shinyApp(ui, server)
