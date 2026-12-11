r_code_ui <- function(id) {
    ns <- NS(id)
    tags$div(id = "code-panel", class = "studio-code",
        tags$header(class = "studio-workflow-header",
            tags$h1("R Code"),
            tags$p("Run an R script in a dedicated local session. The selected checkpoint initializes obj, counts, and metadata.")
        ),
        studio_workflow_guide(
            "Run custom R scripts directly against your imported counts, clustered Seurat object, or integrated object.",
            "Verify Console output, inspected Tables/Plots, and save modified obj states as GUI-explorable Checkpoints.",
            "Remember to run a script first before saving obj as a checkpoint, and click Restart R session if changing base checkpoints."
        ),
        conditionalPanel("!output.studio_has_data",
            bslib::card(class = "studio-empty", bslib::card_body(
                tags$div(class = "studio-feature-icon", studio_icon("terminal")),
                tags$h2("Open a dataset to use the R session"),
                tags$p("Open a count matrix or resume a saved project to initialize obj, counts, and metadata in the R console."),
                studio_link("Open data", "data", "#open-data", "btn btn-primary")
            ))
        ),
        conditionalPanel("output.studio_has_data",
            tags$div(class = "studio-code-grid",
                tags$section("aria-label" = "R editor",
                    tags$div(class = "actions query-controls",
                        guided_select(ns("source"), "Starting checkpoint", c("Imported counts" = "raw"),
                                      parameter = "code_source"),
                        guided_file(ns("script_file"), "Open an R script", accept = ".R", parameter = "code_file")
                    ),
                    tags$div(class = "actions",
                        actionButton(ns("new_script"), "New script"),
                        downloadButton(ns("download_script"), "Download script")
                    ),
                    textAreaInput(ns("editor"), "R script", "", width = "100%", rows = 22,
                                  placeholder = "Enter R code. For example, head(obj[[]])"),
                    tags$div(class = "actions",
                        tags$button(type = "button", class = "btn btn-primary", "data-code-editor" = ns("editor"),
                                    "data-code-event" = ns("execute"), "data-code-mode" = "script", "Run script"),
                        tags$button(type = "button", class = "btn btn-outline-secondary", "data-code-editor" = ns("editor"),
                                    "data-code-event" = ns("execute"), "data-code-mode" = "selection", "Run selection"),
                        actionButton(ns("stop"), "Stop"),
                        actionButton(ns("restart"), "Restart R session")
                    ),
                    uiOutput(ns("status_alert")),
                    tags$span(class = "visually-hidden", role = "status", textOutput(ns("status"), inline = TRUE)),
                    tags$details(tags$summary("API & Function Reference"), uiOutput(ns("api")))
                ),
                tags$section("aria-label" = "R results",
                    bslib::navset_card_underline(id = ns("outputs"), selected = "console",
                        bslib::nav_panel("Console", value = "console",
                                         verbatimTextOutput(ns("console")),
                                         uiOutput(ns("ai_error_action"))),
                        bslib::nav_panel("Tables", value = "tables", uiOutput(ns("table_control")),
                                         DT::DTOutput(ns("table"))),
                        bslib::nav_panel("Plots", value = "plots", uiOutput(ns("plot_control")),
                                         imageOutput(ns("plot"), height = "auto")),
                        bslib::nav_panel("Checkpoints & history", value = "history",
                            guided_text(ns("checkpoint_name"), "New checkpoint name", parameter = "code_checkpoint"),
                            tags$div(class = "actions",
                                actionButton(ns("save_object"), "Save obj as checkpoint"),
                                actionButton(ns("activate_checkpoint"), "Explore selected checkpoint in GUI")
                            ),
                            tags$p("Select a named checkpoint under Starting checkpoint to explore its RNA counts in the guided workspace."),
                            uiOutput(ns("checkpoint_list")),
                            DT::DTOutput(ns("history")),
                            uiOutput(ns("history_controls")),
                            verbatimTextOutput(ns("history_script"))
                        )
                    )
                )
            )
        )
    )
}

r_code_server <- function(id, project, clustering, integration, analysis_busy, code_state, navigate,
                          code_result = NULL, ask_ai = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        worker <- reactiveVal()
        initialized <- reactiveVal(FALSE)
        job <- reactiveVal()
        result <- reactiveVal()
        source <- reactiveVal("raw")
        last_run <- reactiveVal()
        status <- reactiveVal("Ready")
        directory <- tempfile("scrna-studio-r-")
        dir.create(directory)

        default_state <- function() list(history = list(), checkpoints = list(), draft = "")
        current_state <- function() code_state() %||% default_state()
        release <- function() {
            if (identical(analysis_busy(), "R Code")) analysis_busy(NULL)
            job(NULL)
        }
        stop_worker <- function() {
            process <- isolate(worker())
            if (!is.null(process)) {
                if (process$is_alive()) {
                    try(process$kill_tree(), silent = TRUE)
                    try(process$close(grace = 0), silent = TRUE)
                }
                try(process$cleanup(), silent = TRUE)
            }
            worker(NULL)
            initialized(FALSE)
            release()
        }
        session$onSessionEnded(function() {
            isolate(stop_worker())
            unlink(directory, recursive = TRUE)
        })

        choices <- reactive({
            saved <- current_state()$checkpoints
            c("Imported counts" = "raw",
              if (!is.null(clustering())) c("Clustered object" = "clustering"),
              if (!is.null(integration()$object)) c("Integrated object" = "integration"),
              if (length(saved)) stats::setNames(names(saved), vapply(saved, function(x) x$name, character(1L))))
        })
        starting_input <- reactive({
            selected <- source()
            selected_object <- switch(selected,
                raw = NULL,
                clustering = {
                    saved <- req(clustering())
                    apply_cluster_labels(saved$object, saved$labels)
                },
                integration = req(integration())$object,
                req(current_state()$checkpoints[[selected]])$object)
            list(sample = req(project())$sample, object = selected_object,
                 reference = current_state()$reference %||% integration()$reference)
        })
        set_source <- function(id) {
            stop_worker()
            source(id)
            last_run(NULL)
            result(NULL)
            if (is.function(code_result)) code_result(NULL)
        }
        observeEvent(project(), {
            loaded <- req(project())
            state <- loaded$code %||% default_state()
            state$history <- lapply(state$history, function(run) {
                if (identical(run$status, "Running")) run$status <- "Interrupted"
                run
            })
            code_state(state)
            selected <- loaded$code$active %||% "raw"
            set_source(selected)
            updateTextAreaInput(session, "editor", value = current_state()$draft %||% "")
            status("Ready")
        }, priority = 95)
        observeEvent(choices(), {
            available <- choices()
            selected <- isolate(source())
            if (!selected %in% available) {
                set_source("raw")
                selected <- "raw"
            }
            updateSelectInput(session, "source", choices = available, selected = selected)
        })
        observeEvent(input$source, {
            selected <- req(input$source)
            req(selected %in% choices())
            if (!identical(selected, source())) {
                if (!is.null(job())) {
                    updateSelectInput(session, "source", selected = source())
                    status("Stop the running task before changing checkpoints.")
                    return()
                }
                set_source(selected)
                status("Checkpoint selected. Run code to initialize its R session.")
            }
        }, ignoreInit = TRUE)

        save_draft <- function(code) {
            state <- current_state()
            state$draft <- code
            code_state(state)
            updateTextAreaInput(session, "editor", value = code)
        }
        open_script <- function(workflow, settings, reference = NULL) {
            req(project())
            if (!is.null(job())) {
                showNotification("Stop the R Code task before opening a different script.", type = "warning")
                return(invisible(FALSE))
            }
            if (is.null(workflow)) {
                current <- input$editor %||% current_state()$draft
                save_draft(paste(current, "# Draft from local AI help. Review before running.", settings, sep = "\n\n"))
                status("R draft appended. Review it before running.")
                navigate("code")
                return(invisible(TRUE))
            }
            target_source <- if (identical(workflow, "cell_plot") &&
                                 (settings$source %||% "") %in% c("clustering", "integration") &&
                                 settings$source %in% unname(choices())) {
                settings$source
            } else if (identical(workflow, "pseudobulk") && "clustering" %in% unname(choices())) {
                "clustering"
            } else "raw"
            if (!identical(source(), target_source) || !is.null(reference)) set_source(target_source)
            updateSelectInput(session, "source", selected = target_source)
            if (!is.null(reference)) {
                state <- current_state()
                state$reference <- reference
                code_state(state)
            }
            save_draft(r_code_script(workflow, settings))
            status("Review the generated script, then click Run script.")
            navigate("code")
            invisible(TRUE)
        }
        observeEvent(input$new_script, {
            save_draft("")
            status("New script")
        })
        observeEvent(input$script_file, {
            file <- input$script_file
            if (!grepl("\\.[rR]$", file$name)) {
                status("Choose an R script with an .R extension.")
                return()
            }
            tryCatch({
                save_draft(paste(readLines(file$datapath, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
                status(paste("Opened", file$name))
            }, error = function(e) status(conditionMessage(e)))
        })
        output$download_script <- downloadHandler("scrna-studio-script.R", function(file) {
            writeLines(input$editor %||% current_state()$draft, file, useBytes = TRUE)
        })

        queue <- function(task) {
            if (!is.null(analysis_busy())) stop("Finish or stop the running analysis before starting another.", call. = FALSE)
            if (task$kind == "run") dir.create(task$directory)
            if (is.null(worker())) worker(start_r_code_worker())
            task$started_at <- Sys.time()
            analysis_busy("R Code")
            job(task)
        }
        observeEvent(input$execute, {
            req(project())
            code <- input$execute$code
            if (!is.character(code) || length(code) != 1L || !nzchar(trimws(code))) {
                status(if (identical(input$execute$mode, "selection")) "Highlight R code to run the selection." else "Enter R code first.")
                return()
            }
            tryCatch({
                state <- current_state()
                id <- length(state$history) + 1L
                path <- file.path(directory, paste0("run-", id))
                task <- list(kind = "run", id = id, code = code, mode = input$execute$mode,
                             source = source(), parent = last_run(), directory = path, sent = FALSE)
                queue(task)
                state$draft <- input$execute$script %||% input$editor %||% code
                state$history[[id]] <- list(id = id, timestamp = format(Sys.time(), tz = "UTC", usetz = TRUE),
                                            source = task$source, parent = task$parent, mode = task$mode,
                                            code = task$code, status = "Running")
                code_state(state)
                status("Running R code…")
            }, error = function(e) status(conditionMessage(e)))
        })

        finish_history <- function(task, state_label) {
            if (task$kind != "run") return()
            state <- current_state()
            state$history[[task$id]]$status <- state_label
            code_state(state)
        }
        observeEvent(input$stop, {
            task <- req(job())
            finish_history(task, "Stopped")
            stop_worker()
            if (!is.null(task$directory)) unlink(task$directory, recursive = TRUE)
            last_run(NULL)
            status("Stopped. The next run starts a fresh R session from the selected checkpoint.")
        })
        observeEvent(input$restart, {
            task <- job()
            if (!is.null(task)) finish_history(task, "Stopped")
            set_source(source())
            if (!is.null(task$directory)) unlink(task$directory, recursive = TRUE)
            status("R session reset. The next run starts from the selected checkpoint.")
        })

        observeEvent(input$save_object, {
            req(project())
            tryCatch({
                active_run <- last_run()
                if (is.null(result()$schema) || isTRUE(result()$errors) || is.null(worker()) ||
                    !worker()$is_alive() || is.null(active_run)) {
                    stop("Run code successfully with a Seurat object in obj before saving a checkpoint.", call. = FALSE)
                }
                name <- trimws(input$checkpoint_name %||% "")
                if (!nzchar(name) || name %in% names(choices())) stop("Enter a new checkpoint name.", call. = FALSE)
                queue(list(kind = "save", name = name, source = source(), run = active_run, sent = FALSE))
                status("Saving the Seurat object…")
            }, error = function(e) status(conditionMessage(e)))
        })

        observe({
            task <- req(job())
            process <- req(worker())
            invalidateLater(150, session)
            isolate(tryCatch({
                if (!process$is_alive()) stop("The R worker exited before returning a result.")
                if (!task$sent) {
                    if (identical(process$get_state(), "starting")) {
                        if (identical(process$poll_process(0), "ready")) process$read()
                    }
                    if (!identical(process$get_state(), "idle")) return()
                    if (task$kind == "run") {
                        initial <- if (!initialized()) starting_input()
                        process$call(run_studio_code, args = list(code = task$code, initial = initial, directory = task$directory))
                    } else {
                        process$call(capture_studio_object)
                    }
                    task$sent <- TRUE
                    job(task)
                    return()
                }
                if (!identical(process$poll_process(0), "ready")) return()
                reply <- process$read()
                if (is.null(reply) || reply$code == process$status[["MSG"]]) return()
                if (reply$code != process$status[["DONE"]]) stop(paste0(reply$message, if (nzchar(reply$stderr %||% "")) paste0("\n", reply$stderr)))
                if (!is.null(reply$error)) stop(conditionMessage(reply$error), call. = FALSE)
                if (task$kind == "run") {
                    initialized(TRUE)
                    old <- result()$directory
                    if (!is.null(old)) unlink(old, recursive = TRUE)
                    value <- reply$result
                    value$directory <- task$directory
                    value$console <- paste0(value$console, reply$stdout, reply$stderr)
                    result(value)
                    if (is.function(code_result)) code_result(value)
                    finish_history(task, if (isTRUE(value$errors)) "Error" else "Completed")
                    last_run(task$id)
                    status(if (isTRUE(value$errors)) "R returned an error. See Console." else "Run complete.")
                } else {
                    state <- current_state()
                    key <- paste0("checkpoint-", length(state$checkpoints) + 1L)
                    state$checkpoints[[key]] <- list(name = task$name, object = reply$result, parent = task$source,
                                                     run = task$run, timestamp = format(Sys.time(), tz = "UTC", usetz = TRUE))
                    code_state(state)
                    status(paste("Saved checkpoint", task$name))
                }
                release()
            }, error = function(e) {
                finish_history(task, "Error")
                stop_worker()
                last_run(NULL)
                status(conditionMessage(e))
            }))
        })

        observeEvent(input$activate_checkpoint, {
            tryCatch({
                if (!is.null(analysis_busy())) stop("Finish or stop the running analysis first.", call. = FALSE)
                checkpoint <- current_state()$checkpoints[[source()]]
                if (is.null(checkpoint)) stop("Select a named checkpoint under Starting checkpoint.", call. = FALSE)
                sample <- scRNAStudio::count_sample_from_seurat(checkpoint$object, checkpoint$name)
                state <- current_state()
                state$active <- source()
                state$draft <- input$editor %||% state$draft
                project(list(sample = sample, code = state))
                navigate("data")
            }, error = function(e) status(conditionMessage(e)))
        })

        output$status <- renderText(status())
        output$status_alert <- renderUI({
            active_job <- job()
            if (!is.null(active_job)) {
                invalidateLater(500, session)
                elapsed <- max(0L, as.integer(round(difftime(Sys.time(), active_job$started_at %||% Sys.time(), units = "secs"))))
                headline <- if (identical(active_job$kind, "save")) "R is saving the Seurat checkpoint…" else "R is executing your script…"
                return(tags$div(class = "studio-progress-box",
                    tags$div(class = "studio-progress-meta",
                        tags$span(class = "studio-progress-title",
                            tags$span(class = "studio-r-spinner studio-r-spinner-sm", "aria-hidden" = "true"),
                            tags$strong(headline)),
                        tags$span(class = "studio-progress-elapsed", sprintf("%ds elapsed", elapsed))),
                    tags$div(class = "progress",
                        tags$div(class = "progress-bar progress-bar-striped progress-bar-animated",
                                 role = "progressbar", style = "width:100%",
                                 "aria-valuenow" = 100, "aria-valuemin" = 0, "aria-valuemax" = 100))))
            }
            txt <- status()
            if (!nzchar(txt)) return(NULL)
            is_err <- grepl("error|stop|cancel|choose|enter|before|finish|select", txt, ignore.case = TRUE)
            is_ok <- grepl("complete|saved checkpoint|opened|ready", txt, ignore.case = TRUE)
            type <- if (is_err) "warning" else if (is_ok) "success" else "info"
            studio_alert(type, NULL, tags$p(txt))
        })
        output$console <- renderText(result()$console %||% "Run a script or highlighted selection to see console output.")
        output$ai_error_action <- renderUI({
            res <- result()
            if (is.null(ask_ai) || is.null(res)) return(NULL)
            con <- res$console %||% ""
            has_issue <- isTRUE(res$errors) || grepl("(^|\\n)\\s*(Error|Warning):", con)
            if (!has_issue) return(NULL)
            tags$div(class = "actions mt-2",
                actionButton(ns("ask_fix_error"), "Ask AI to explain / fix R error",
                             icon = studio_icon("circle-question"), class = "btn-sm btn-outline-primary")
            )
        })
        observeEvent(input$ask_fix_error, {
            req(is.function(ask_ai))
            res <- req(result())
            con_tail <- paste(utils::tail(strsplit(trimws(res$console %||% ""), "\n", fixed = TRUE)[[1L]], 12L), collapse = "\n")
            code_txt <- trimws(input$editor %||% current_state()$draft %||% "")
            code_snippet <- if (nzchar(code_txt)) paste0("\n\nCode:\n```r\n", substr(code_txt, 1L, 1800L), "\n```") else ""
            ask_ai(
                parameter = "code_source",
                label = "R Code Console Debug",
                question = paste0(
                    "Explain this R error or warning from scRNA Studio (Seurat 6.0.1 / Assay5) and provide a corrected ```r block:\n\nConsole:\n",
                    con_tail, code_snippet
                )
            )
        }, ignoreInit = TRUE)
        output$table_control <- renderUI({
            tables <- result()$tables
            if (!length(tables)) return(tags$p("Display a data frame or matrix in your script to view it here."))
            selectInput(ns("table_id"), "Result table", choices = seq_along(tables))
        })
        output$table <- DT::renderDT({
            tables <- result()$tables
            req(length(tables))
            index <- as.integer(input$table_id %||% 1L)
            studio_table(tables[[min(index, length(tables))]], rownames = TRUE)
        })
        output$plot_control <- renderUI({
            plots <- result()$plots
            if (!length(plots)) return(tags$p("Draw a plot in your script to view it here."))
            selectInput(ns("plot_id"), "Result plot", choices = seq_along(plots))
        })
        output$plot <- renderImage({
            plots <- result()$plots
            req(length(plots))
            index <- as.integer(input$plot_id %||% 1L)
            list(src = plots[[min(index, length(plots))]], contentType = "image/png", alt = "Plot from R Code")
        }, deleteFile = FALSE)

        output$api <- renderUI({
            schema <- result()$schema
            tagList(
                if (is.null(schema)) tags$p("Run code to inspect the available object, assays, layers, and reductions."),
                if (!is.null(schema)) tags$dl(
                    tags$dt("Cells in obj"), tags$dd(schema$cells),
                    tags$dt("Assays and layers"), tags$dd(paste(vapply(names(schema$assays), function(assay) {
                        paste0(assay, " (", paste(schema$assays[[assay]], collapse = ", "), ")")
                    }, character(1L)), collapse = " · ")),
                    tags$dt("Reductions"), tags$dd(if (length(schema$reductions)) paste(schema$reductions, collapse = ", ") else "None"),
                    tags$dt("Metadata columns"), tags$dd(paste(schema$metadata, collapse = ", "))
                ),
                tags$ul(
                    tags$li(tags$code("obj[[]]"), " shows per-cell metadata."),
                    tags$li(tags$code('LayerData(obj, assay = "RNA", layer = "counts")'), " reads raw counts."),
                    tags$li(tags$code("DimPlot(obj)"), " visualizes an available embedding.")
                ),
                tags$a("Read Essential Seurat commands", href = seurat_tutorials[["commands"]],
                       target = "_blank", rel = "noopener noreferrer")
            )
        })
        output$checkpoint_list <- renderUI({
            checkpoints <- current_state()$checkpoints
            if (!length(checkpoints)) return(NULL)
            tags$ul(lapply(checkpoints, function(item) {
                tags$li(sprintf("%s · %s · run %s", item$name, item$parent, item$run))
            }))
        })
        output$history <- DT::renderDT({
            history <- current_state()$history
            req(length(history))
            rows <- lapply(history, function(entry) {
                data.frame(Run = entry$id, Time = entry$timestamp, Source = entry$source,
                           Parent = entry$parent %||% NA_integer_, Scope = entry$mode, Status = entry$status)
            })
            studio_table(do.call(rbind, rows))
        })
        output$history_controls <- renderUI({
            history <- current_state()$history
            req(length(history))
            selectInput(ns("history_id"), "Inspect executed code", rev(seq_along(history)))
        })
        output$history_script <- renderText({
            history <- current_state()$history
            req(length(history))
            id <- as.integer(input$history_id %||% length(history))
            history[[id]]$code
        })
        open_script
    })
}
