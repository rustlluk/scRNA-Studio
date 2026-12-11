gene_counts_server <- function(id, project, qc = reactiveVal(), edit_code = NULL, population = reactiveVal()) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        query <- reactiveVal()
        error <- reactiveVal("")
        initialize_gene_selector(project, input, session, "genes", "query")
        gene_selector_feedback(project, input, output, session)
        filters <- metadata_filter_server(input, output, session, project, "query")
        exclusions <- metadata_exclusion_server(input, output, session, project, "query")

        observeEvent(project(), {
            query(project()$query)
            error("")
        })

        output$panel <- renderUI({
            loaded <- req(project())
            sample <- loaded$sample
            settings <- loaded$query
            studio_split(
                tagList(tags$div(class = "actions query-controls",
                    gene_selector(ns("genes"), "Genes", settings$genes %||% character()),
                    uiOutput(ns("gene_feedback")),
                    guided_numeric(ns("threshold"), "Count must exceed", settings$threshold %||% 0, min = 0),
                    expression_layer_input(ns("layer"), settings$layer %||% "counts"),
                    metadata_filter_ui(ns, sample, settings),
                    metadata_exclusion_ui(ns, sample, settings),
                    uiOutput(ns("pop_exclude_ui")),
                    guided_select(ns("group_by"), "Group by", metadata_choices(sample),
                                selected = settings$group_by %||% ""),
                    guided_checkbox(ns("use_qc"), "Use applied QC", qc_enabled_on_open(settings)),
                    actionButton(ns("run"), "Show counts", class = "btn-primary"),
                    if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                ),
                uiOutput(ns("error_alert")),
                tags$span(class = "visually-hidden", textOutput(ns("error")))),
                uiOutput(ns("report"))
            )
        })
        output$pop_exclude_ui <- renderUI({
            inherited_population_exclude_ui(ns, population, selected = isolate(input$use_pop_exclude))
        })

        draft <- reactive({
            ex <- merge_exclude_lists(exclusions$values(), inherited_population_exclude(input, population))
            c(list(
                genes = parse_gene_list(input$genes), threshold = input$threshold,
                group_by = input$group_by %||% "", filters = filters(), layer = input$layer %||% "counts",
                qc = use_applied_qc(input$use_qc, qc)
            ), if (length(ex)) list(exclude = ex))
        })
        open_or_run <- function(open) {
            loaded <- req(project())
            tryCatch({
                settings <- draft()
                if (open) return(edit_code("counts", settings))
                do.call(scRNAStudio::query_gene_counts, c(list(sample = loaded$sample), settings))
                error("")
                query(settings)
            }, error = function(e) {
                error(conditionMessage(e))
            })
        }
        observeEvent(input$run, open_or_run(FALSE), ignoreInit = TRUE)
        observeEvent(input$edit_r, if (!is.null(edit_code)) open_or_run(TRUE))

        result <- reactive({
            settings <- req(query())
            do.call(scRNAStudio::query_gene_counts, c(list(sample = req(project())$sample), settings))
        })
        output$error <- renderText(error())
        output$error_alert <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Query error", tags$p(error()))
        })
        output$report <- renderUI({
            if (is.null(query())) return(studio_canvas_empty("chart-simple", "See expression by gene",
                "Choose genes and run the query to see detection rates and inspect individual cells."))
            summary <- result()$summary
            options <- stats::setNames(seq_len(nrow(summary)), paste(summary$gene, summary$group, sep = " · "))
            tagList(
                tags$p(sprintf("%s layer · expression above %s", summary$layer[1], summary$threshold[1])),
                DT::DTOutput(ns("summary")),
                tags$div(class = "actions",
                    downloadButton(ns("summary_csv"), "Download summary CSV"),
                    downloadButton(ns("well_csv"), "Download cell counts CSV"),
                    tags$button(type = "button", class = "btn btn-default", onclick = "window.print()",
                                "Print or save as PDF")
                ),
                studio_next_step("Combine gene rules in Population Gating or compare groups visually in Plots:",
                    studio_link("Population Gating", "population", class = "btn btn-sm btn-outline-primary"),
                    studio_link("Plots & Dot Plots", "plots", class = "btn btn-sm btn-outline-secondary")),
                guided_select(ns("selection"), "Inspect cells", options),
                tags$div(class = "well-table", DT::DTOutput(ns("wells")))
            )
        })
        output$summary <- DT::renderDT({
            summary <- result()$summary[, c("gene", "group", "status", "wells_tested", "total_count",
                                             "positive_wells", "positive_percent", "positive_count")]
            names(summary) <- c("Gene", "Group", "Status", "Cells tested", "Total expression",
                                "Positive cells", "Positive (%)", "Expression in positive cells")
            summary$'Positive (%)' <- round(summary$'Positive (%)', 2)
            studio_table(summary, selection = "single")
        })
        observeEvent(input$summary_rows_selected, {
            row <- input$summary_rows_selected
            req(length(row) == 1L, row <= nrow(result()$summary))
            updateSelectInput(session, "selection", selected = as.character(row))
        })
        output$wells <- DT::renderDT({
            selected <- result()$summary[as.integer(req(input$selection)), ]
            wells <- result()$wells
            shown <- wells[wells$gene %in% selected$gene & wells$group %in% selected$group,
                  setdiff(names(wells), c("gene", "group", "threshold", "stage", "organ_filter",
                                         "group_by", "layer", "metadata_filters", "applied_qc")), drop = FALSE]
            studio_table(shown)
        })

        output$summary_csv <- downloadHandler("gene-counts.csv", function(file) {
            utils::write.csv(result()$summary, file, row.names = FALSE, na = "")
        })
        output$well_csv <- downloadHandler("cell-counts.csv", function(file) {
            utils::write.csv(result()$wells, file, row.names = FALSE, na = "")
        })
        query
    })
}
