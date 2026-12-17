import_ui <- function(id) {
    ns <- NS(id)
    tagList(
        tags$header(id = "open-data", class = "studio-workflow-header",
            tags$h1("Data & sample metadata"),
            tags$p("Open a count matrix (10x droplet, H5, CSV/TSV, or RDS), annotate samples, conditions, or plate wells, and optionally map barcodes to wells.")),
        tags$details(class = "studio-screen-guide",
            tags$summary(studio_icon("circle-info"), " How to use & interpret this screen"),
            tags$div(class = "studio-guide-grid",
                tags$div(tags$strong("Goal"), tags$p("Load your droplet or plate-based count matrix and attach sample, donor, condition, or plate-well annotations before QC.")),
                tags$div(tags$strong("What to look for"), tags$p("Confirm cell count, gene count, dataset layout (droplet barcodes vs. plate coordinates), and detected mitochondrial prefix (MT- Human vs. mt- Mouse).")),
                tags$div(tags$strong("Common pitfall"), tags$p("Check species casing early, attach sample-level conditions for multi-sample 10x runs, and for plate protocols rename raw barcodes to well labels before QC."))
            )),
        tags$section(class = "studio-import-card",
            tags$div(class = "studio-feature-icon", studio_icon("database")),
            tags$div(
                tags$h2("Count data"),
                tags$p("10x count folder or parent folder, H5, CSV/TSV, or count RDS.")),
            actionButton(ns("load"), "Load data", icon = studio_icon("folder-open"), class = "btn-primary"),
            shinyFiles::shinyFilesButton(ns("resume"), "Resume project", "Select a project file",
                                         multiple = FALSE)),
        uiOutput(ns("load_feedback")),
        uiOutput(ns("preview"))
    )
}

import_server <- function(id, roots = c(Workspace = getwd()), code_state = reactiveVal(),
                          navigate = NULL, qc = reactiveVal(),
                          has_downstream_results = function() FALSE,
                          plate_profiles = reactiveVal(list())) {
    moduleServer(id, function(input, output, session) {
        project <- reactiveVal()
        error <- reactiveVal("")
        pending_update <- reactiveVal(NULL)
        load_seq <- reactiveVal(0L)
        shinyFiles::shinyFileChoose(input, "resume", session = session, roots = roots, filetypes = "rds")

        load_project <- function(load, notify = FALSE) {
            error("")
            tryCatch(
                withProgress(message = "Opening count data", value = 0.5, {
                    loaded <- load()
                    plate_profiles(loaded$plate_profiles %||% list())
                    load_seq(isolate(load_seq()) + 1L)
                    project(loaded)
                }),
                error = function(e) {
                    error(conditionMessage(e))
                    if (notify) showNotification(conditionMessage(e), type = "error")
                }
            )
        }

        show_picker <- studio_picker(input, output, session, "load", roots, "Load count data",
                      c("h5", "hdf5", "csv", "tsv", "rds"), function(path) {
            load_project(function() {
                reader <- if (dir.exists(path)) scRNAStudio::read_count_folder else scRNAStudio::read_count_sample
                labels <- if (dir.exists(path)) scRNAStudio::find_barcode_label_tables(path)
                list(sample = reader(path), query = NULL, label_tables = labels)
            }, notify = studio_window())
            if (is.function(navigate)) navigate("data")
        })
        observeEvent(input$load_home, show_picker())

        observeEvent(input$demo, {
            load_project(function() {
                sample <- scRNAStudio::read_count_folder(file.path("demo", "pbmc3k"))
                sample$name <- "PBMC 3k"
                list(sample = sample, demo = TRUE)
            }, notify = TRUE)
        })
        resume_project <- function(path) {
            req(length(path) == 1L, nzchar(path))
            load_project(function() {
                opened <- scRNAStudio::open_count_project(path)
                if (!is.null(opened$legacy_bubble_plot)) {
                    showNotification("The saved dot plot used a retired layout. Choose genes and groups to draw it again.",
                                     type = "warning")
                }
                opened
            }, notify = studio_window())
        }
        observeEvent(input$resume, {
            resume_project(shinyFiles::parseFilePaths(roots, input$resume)$datapath)
        })
        if (studio_window()) {
            observeEvent(input$resume_native, resume_project(input$resume_native))
        }

        shinyFiles::shinyFileChoose(input, "metadata", session = session, roots = roots,
                                    filetypes = c("csv", "tsv", "txt"))
        shinyFiles::shinyFileChoose(input, "barcode_file", session = session, roots = roots,
                                    filetypes = c("csv", "tsv", "txt"))

        perform_labels <- function(path) {
            current <- req(project())
            error("")
            tryCatch({
                sample <- scRNAStudio::rename_count_cells(current$sample, path)
                project(list(sample = sample, label_tables = current$label_tables, code = code_state(),
                             demo = current$demo))
                showNotification("Cell IDs updated. Open Well & Sample Assignment to inspect the plate map.", type = "message")
            }, error = function(e) error(conditionMessage(e)))
        }
        apply_labels <- function(path) {
            if (isTRUE(has_downstream_results())) {
                pending_update(list(kind = "labels", path = path))
                showModal(modalDialog(
                    title = "Rename cell IDs and reset downstream results?",
                    tags$p("Renaming cells from barcodes will reset completed QC, clustering, or integration results in this session so they can be rerun with the updated cell IDs."),
                    footer = tagList(modalButton("Cancel"),
                                     actionButton(session$ns("confirm_metadata_reset"), "Rename and reset", class = "btn-warning"))
                ))
                return()
            }
            perform_labels(path)
        }
        observeEvent(input$apply_barcode_labels, {
            choices <- req(project())$label_tables
            index <- match(input$barcode_table, as.character(seq_along(choices)))
            req(!is.na(index))
            apply_labels(choices[[index]])
        })
        observeEvent(input$barcode_file, {
            path <- shinyFiles::parseFilePaths(roots, input$barcode_file)$datapath
            req(length(path) == 1L)
            apply_labels(path)
        })

        perform_metadata_update <- function(update, source, record_history = TRUE) {
            current <- req(project())
            error("")
            tryCatch({
                sample <- update(current$sample)
                previous <- current$sample$wells
                if (isTRUE(record_history)) {
                    now <- Sys.time()
                    edit_time <- format(now, "%Y-%m-%d %H:%M:%OS3", tz = "UTC", usetz = TRUE)
                    while (!is.null(sample$metadata_history) && nrow(sample$metadata_history) > 0L &&
                           identical(utils::tail(sample$metadata_history$time, 1L), edit_time)) {
                        now <- now + 0.002
                        edit_time <- format(now, "%Y-%m-%d %H:%M:%OS3", tz = "UTC", usetz = TRUE)
                    }
                    changes <- lapply(names(sample$wells), function(column) {
                        old <- previous[[column]] %||% rep(NA_character_, nrow(previous))
                        new <- sample$wells[[column]]
                        if (identical(old, new)) return(NULL)
                        changed <- which(xor(is.na(old), is.na(new)) | (!is.na(old) & !is.na(new) & old != new))
                        if (!length(changed)) return(NULL)
                        data.frame(time = edit_time, source = source,
                                   cell = previous$well[changed], column = column,
                                   old_value = as.character(old[changed]), new_value = as.character(new[changed]))
                    })
                    sample$metadata_history <- do.call(rbind, c(list(sample$metadata_history), changes))
                }
                if (identical(previous, sample$wells)) {
                    showNotification("The selected annotations already have that value.")
                    return()
                }
                project(list(sample = sample, code = code_state(), label_tables = current$label_tables,
                             demo = current$demo))
                msg <- if (identical(source, "Undo")) {
                    "Reverted last metadata assignment."
                } else if (identical(source, "Redo")) {
                    "Reapplied undone metadata assignment."
                } else "Cell metadata updated."
                showNotification(msg)
            }, error = function(e) error(conditionMessage(e)))
        }

        update_metadata <- function(update, source, record_history = TRUE) {
            if (isTRUE(has_downstream_results())) {
                pending_update(list(kind = "metadata", update = update, source = source, record_history = record_history))
                showModal(modalDialog(
                    title = "Update metadata and reset downstream results?",
                    tags$p("You have completed QC, clustering, or integration results in this session. Updating cell metadata will clear those results so they can be rerun with the new annotations."),
                    footer = tagList(modalButton("Cancel"),
                                     actionButton(session$ns("confirm_metadata_reset"), "Update metadata", class = "btn-warning"))
                ))
                return()
            }
            perform_metadata_update(update, source, record_history = record_history)
        }

        observeEvent(input$confirm_metadata_reset, {
            req(!is.null(pending_update()))
            action <- pending_update()
            pending_update(NULL)
            removeModal()
            if (identical(action$kind, "labels")) {
                perform_labels(action$path)
            } else if (identical(action$kind, "metadata")) {
                perform_metadata_update(action$update, action$source, record_history = action$record_history)
            }
        })

        plate_map <- plate_editor_server(input, output, session, project, update_metadata, qc = qc, roots = roots,
                                         plate_profiles = plate_profiles, load_seq = load_seq)
        observeEvent(input$metadata, {
            path <- shinyFiles::parseFilePaths(roots, input$metadata)$datapath
            req(length(path) == 1L)
            update_metadata(function(sample) scRNAStudio::attach_count_metadata(sample, path), "Metadata import")
        })
        observeEvent(input$edit_metadata, {
            req(input$metadata_column, input$metadata_wells)
            value <- input$metadata_value %||% ""
            update_metadata(function(sample) scRNAStudio::set_count_metadata(
                sample, trimws(input$metadata_column), input$metadata_wells, if (nzchar(value)) value else NA_character_),
                "Cell editor")
        })
        output$metadata_categories <- renderUI({
            wells <- req(project())$sample$wells
            column <- trimws(input$metadata_column %||% "")
            if (!nzchar(column) || !column %in% names(wells)) return(NULL)
            categories <- sort(unique(as.character(wells[[column]])), na.last = NA)
            categories <- categories[nzchar(categories)]
            tagList(selectizeInput(session$ns("metadata_from"), "Categories to rename or combine",
                                   choices = categories, multiple = TRUE),
                    actionButton(session$ns("recode_metadata"), "Update selected categories"))
        })
        observeEvent(input$recode_metadata, {
            wells <- req(project())$sample$wells
            column <- trimws(req(input$metadata_column))
            cells <- wells$well[wells[[column]] %in% req(input$metadata_from)]
            req(length(cells))
            value <- input$metadata_value %||% ""
            update_metadata(function(sample) scRNAStudio::set_count_metadata(
                sample, column, cells, if (nzchar(value)) value else NA_character_), "Category editor")
        })
        observeEvent(project(), {
            session$onFlushed(function() {
                updateSelectizeInput(session, "metadata_wells", choices = isolate(project()$sample$wells$well), server = TRUE)
            }, once = TRUE)
        })
        output$metadata_preview <- DT::renderDT(studio_table(req(project())$sample$wells))
        output$metadata_history <- DT::renderDT(studio_table(req(project()$sample$metadata_history)))
        output$metadata_history_csv <- downloadHandler("annotation-history.csv", function(file) {
            utils::write.csv(req(project()$sample$metadata_history), file, row.names = FALSE, na = "")
        })
        output$metadata_csv <- downloadHandler("cell-metadata.csv", function(file) {
            wells <- req(project())$sample$wells
            utils::write.csv(data.frame(well = wells$well, annotation = ""), file, row.names = FALSE)
        })
        output$sample_metadata_csv <- downloadHandler("sample-sheet-template.csv", function(file) {
            wells <- req(project())$sample$wells
            samples <- sort(unique(as.character(wells$sample %||% "Sample")))
            utils::write.csv(data.frame(
                sample = samples,
                subject_id = "",
                condition = "",
                tissue = "",
                batch = "",
                stringsAsFactors = FALSE
            ), file, row.names = FALSE)
        })

        output$error <- renderText(error())
        output$load_feedback <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Could not load data", tags$p(error()))
        })
        dataset_signature <- reactive({
            loaded <- req(project())
            sample <- loaded$sample
            list(name = sample$name, wells = sample$wells$well, n_genes = nrow(sample$counts),
                 label_tables = loaded$label_tables, mapped = sample$barcode_labels)
        })
        output$preview <- renderUI({
            req(dataset_signature())
            loaded <- isolate(project())
            sample <- loaded$sample
            feature_names <- rownames(sample$counts)
            casing <- if (any(startsWith(feature_names, "MT-"))) "MT-" else
                if (any(startsWith(feature_names, "mt-"))) "mt-" else "None detected"
            species_guess <- detect_gene_species(feature_names)
            has_plate_coords <- scRNAStudio::is_plate_dataset(sample)
            default_tab <- if (has_plate_coords && !length(loaded$label_tables)) "assign" else
                if (has_plate_coords && !is.null(sample$barcode_labels)) "assign" else "overview"
            assign_tab_title <- if (has_plate_coords) "Plate & Well Assignment" else "Sample & Cell Metadata"

            tags$section(class = "count-preview",
                tags$h2(sample$name),
                tags$dl(class = "studio-metrics",
                    tags$div(tags$dt("Cells"), tags$dd(format(ncol(sample$counts), big.mark = ","))),
                    tags$div(tags$dt("Genes"), tags$dd(format(nrow(sample$counts), big.mark = ","))),
                    tags$div(tags$dt("Samples"), tags$dd(length(unique(sample$wells$sample)))),
                    tags$div(tags$dt("Layout"), tags$dd(if (has_plate_coords) "Plate coordinates" else "Droplet / cell barcodes")),
                    tags$div(tags$dt("Mitochondrial prefix"), tags$dd(casing)),
                    tags$div(tags$dt("Detected species casing"), tags$dd(species_guess))),
                studio_next_step("Annotate samples or wells if needed, then review Quality Control or explore Gene Counts.",
                    studio_link("2. Quality Control →", "qc", class = "btn btn-primary btn-sm"),
                    studio_link("Explore Gene Counts", "counts", class = "btn btn-outline-secondary btn-sm")),
                bslib::navset_card_underline(id = session$ns("data_tabs"), selected = default_tab,
                    bslib::nav_panel("Overview & Barcodes", value = "overview",
                        tags$details(open = if (length(loaded$label_tables) && is.null(sample$barcode_labels)) "open",
                            tags$summary("Rename cells from barcodes (optional — for plate protocols)"),
                            tags$p("Match a barcode or Sequence column to well, wellID, or cell label values. The original barcodes remain available in metadata."),
                            if (!is.null(sample$barcode_labels)) {
                                studio_alert("success", "Barcode labels applied",
                                    tags$p(sprintf("%s mapped %s of %s cells and extracted plate coordinates.",
                                                   sample$barcode_labels$file, sample$barcode_labels$matched, sample$barcode_labels$total)))
                            },
                            if (length(loaded$label_tables)) tags$div(class = "actions query-controls",
                                selectInput(session$ns("barcode_table"), "Mapping found in this folder",
                                            stats::setNames(seq_along(loaded$label_tables), basename(loaded$label_tables))),
                                actionButton(session$ns("apply_barcode_labels"), "Apply barcode labels", class = "btn-primary")),
                            shinyFiles::shinyFilesButton(session$ns("barcode_file"), "Choose another mapping file",
                                                         "Select a barcode CSV or TSV", multiple = FALSE)),
                        tags$details(tags$summary("Count sources"),
                            tags$ul(lapply(unname(sample$sources), tags$li)))
                    ),
                    bslib::nav_panel(assign_tab_title, value = "assign",
                        plate_editor_ui(session$ns, sample)
                    ),
                    bslib::nav_panel("Metadata Table & CSV", value = "metadata",
                        tags$p("Attach a compact sample-level CSV (keyed by sample) to annotate entire 10x libraries at once, or a per-cell CSV (keyed by well, cell_id, or barcode + sample)."),
                        tags$div(class = "actions",
                            downloadButton(session$ns("sample_metadata_csv"), "Download sample-sheet CSV"),
                            downloadButton(session$ns("metadata_csv"), "Download per-cell CSV"),
                            shinyFiles::shinyFilesButton(session$ns("metadata"), "Attach metadata CSV/TSV", "Select a CSV or TSV", multiple = FALSE)),
                        tags$details(tags$summary("Edit individual cells or recode categories"),
                            tags$div(class = "actions query-controls",
                                guided_text(session$ns("metadata_column"), "Annotation column"),
                                guided_selectize(session$ns("metadata_wells"), "Cells to edit", choices = NULL, multiple = TRUE),
                                guided_text(session$ns("metadata_value"), "New value", placeholder = "Leave empty to clear"),
                                actionButton(session$ns("edit_metadata"), "Update selected cells")
                            ),
                            uiOutput(session$ns("metadata_categories"))
                        ),
                        tags$div(class = "well-table", DT::DTOutput(session$ns("metadata_preview"))),
                        uiOutput(session$ns("metadata_history_panel"))
                    )
                )
            )
        })
        output$metadata_history_panel <- renderUI({
            hist <- req(project())$sample$metadata_history
            req(!is.null(hist), nrow(hist) > 0L)
            tags$details(tags$summary("Annotation history"),
                downloadButton(session$ns("metadata_history_csv"), "Download annotation history"),
                DT::DTOutput(session$ns("metadata_history")))
        })
        project
    })
}
