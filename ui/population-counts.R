population_counts_server <- function(id, project, qc, edit_code = NULL, suggested_gate = reactiveVal(),
                                     sync_qc_exclude = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        presets <- reactive(scRNAStudio::population_presets(input$species %||% "Human"))
        filters <- metadata_filter_server(input, output, session, project, "population")
        exclusions <- metadata_exclusion_server(input, output, session, project, "population")
        applied <- reactiveVal()
        error <- reactiveVal("")
        for (g_id in c("required", "any_of", "forbidden", "expression_gene", "receptors")) {
            initialize_gene_selector(project, input, session, g_id, "population")
            gene_selector_feedback(project, input, output, session, g_id, paste0(g_id, "_feedback"), paste0("fix_", g_id, "_case"))
        }
        observeEvent(project(), {
            applied(project()$population)
            error("")
        })

        output$panel <- renderUI({
            loaded <- req(project())
            sample <- loaded$sample
            settings <- loaded$population
            detected <- detect_gene_species(rownames(sample$counts))
            default_species <- if (detected %in% c("Human", "Mouse")) detected else "Human"

            studio_split(
                tagList(
                    tags$div(class = "actions query-controls",
                        guided_text(ns("label"), "Population name", settings$label %||% "Population"),
                        guided_select(ns("species"), "Starter gene symbols", c("Human", "Mouse"), selected = default_species),
                        guided_select(ns("preset"), "Marker template", c("Custom", "T cells", "B cells", "Monocytes", "Cycling cells"))
                    ),
                    tags$div(class = "actions query-controls",
                        gene_selector(ns("required"), "Require every gene", settings$required %||% character(), parameter = "required"),
                        uiOutput(ns("required_feedback")),
                        gene_selector(ns("any_of"), "Require at least one of these genes", settings$any_of %||% character(), parameter = "any_of"),
                        uiOutput(ns("any_of_feedback")),
                        gene_selector(ns("forbidden"), "Exclude if any of these genes are expressed",
                                      settings$forbidden %||% character(), parameter = "forbidden"),
                        uiOutput(ns("forbidden_feedback")),
                        guided_select(ns("group_by"), "Group by", metadata_choices(sample), selected = settings$group_by %||% "")
                    ),
                    tags$details(class = "count-preview", open = if (length(settings$receptors) || nzchar(settings$expression_gene %||% "")) "open" else NULL,
                        tags$summary("Target panel & per-cell gene inspection"),
                        tags$div(class = "actions query-controls",
                            gene_selector(ns("receptors"), "Target panel genes", settings$receptors %||% character(), parameter = "receptors"),
                            uiOutput(ns("receptors_feedback")),
                            gene_selector(ns("expression_gene"), "Inspect a gene", settings$expression_gene %||% character(),
                                          parameter = "expression_gene", multiple = FALSE),
                            uiOutput(ns("expression_gene_feedback"))
                        )
                    ),
                    metadata_exclusion_ui(ns, sample, settings),
                    tags$details(class = "count-preview",
                        tags$summary("Threshold, layer & saved gates"),
                        tags$div(class = "actions query-controls",
                            metadata_filter_ui(ns, sample, settings),
                            expression_layer_input(ns("layer"), settings$layer %||% "counts"),
                            guided_numeric(ns("threshold"), "Expression must exceed", settings$threshold %||% 0, min = 0),
                            guided_select(ns("missing"), "Missing rule genes",
                                          c("Mark affected cells unresolved" = "Unresolved", "Ignore missing rule genes"),
                                          selected = settings$missing %||% "Unresolved"),
                            guided_checkbox(ns("use_qc"), "Use applied QC filters", value = qc_enabled_on_open(settings)),
                            guided_file(ns("import_gate"), "Open saved gate", accept = ".csv")
                        )
                    ),
                    tags$div(class = "actions mt-2",
                        actionButton(ns("run"), "Count population", class = "btn-primary"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("error_alert")),
                    tags$span(class = "visually-hidden", textOutput(ns("error")))
                ),
                uiOutput(ns("report"))
            )
        })

        update_gene_field <- function(field, genes) {
            vals <- parse_gene_list(genes)
            all_genes <- if (!is.null(project())) rownames(project()$sample$counts) else character()
            if (identical(field, "expression_gene")) {
                sel <- if (length(vals)) vals[[1L]] else ""
                updateSelectizeInput(session, field, choices = gene_selector_choices(all_genes, sel), selected = sel, server = TRUE)
            } else {
                updateSelectizeInput(session, field, choices = gene_selector_choices(all_genes, vals),
                                     selected = if (length(vals)) vals else character(), server = TRUE)
            }
        }

        observeEvent(list(input$preset, input$species), {
            gate <- presets()[[input$preset %||% "Custom"]]
            if (is.null(gate)) return()
            updateTextInput(session, "label", value = input$preset)
            update_gene_field("required", gate$required)
            update_gene_field("any_of", gate$any_of)
            update_gene_field("forbidden", gate$forbidden)
        })
        observeEvent(suggested_gate(), {
            rules <- suggested_gate()
            updateSelectInput(session, "preset", selected = "Custom")
            for (field in names(rules)) {
                if (field == "label") {
                    updateTextInput(session, field, value = paste(rules[[field]], collapse = ", "))
                } else {
                    update_gene_field(field, rules[[field]])
                }
            }
            showNotification("Draft rules filled in. Review them before counting the population.")
            suggested_gate(NULL)
        })

        run_query <- function(settings) {
            do.call(scRNAStudio::query_population, c(list(sample = req(project())$sample), settings))
        }
        draft <- reactive({
            applied_qc <- use_applied_qc(input$use_qc, qc)
            expr_gene <- parse_gene_list(input$expression_gene)
            ex <- exclusions$values()
            c(list(
                required = parse_gene_list(input$required), any_of = parse_gene_list(input$any_of),
                forbidden = parse_gene_list(input$forbidden), threshold = input$threshold,
                filters = filters(), group_by = input$group_by %||% "", layer = input$layer %||% "counts",
                expression_gene = if (length(expr_gene)) expr_gene[[1L]] else "",
                receptors = parse_gene_list(input$receptors), qc = applied_qc, missing = input$missing %||% "Unresolved",
                label = input$label
            ), if (length(ex)) list(exclude = ex))
        })
        open_or_run <- function(open) {
            tryCatch({
                settings <- draft()
                if (open) return(edit_code("population", settings))
                run_query(settings)
                applied(settings)
                error("")
            }, error = function(e) error(conditionMessage(e)))
        }
        observeEvent(input$run, open_or_run(FALSE), ignoreInit = TRUE)
        observeEvent(input$edit_r, if (!is.null(edit_code)) open_or_run(TRUE))
        observeEvent(input$sync_qc_exclude, {
            settings <- req(applied())
            req(is.function(sync_qc_exclude), length(settings$exclude) > 0L)
            sync_qc_exclude(settings$exclude)
        }, ignoreInit = TRUE)

        result <- reactive(run_query(req(applied())))
        output$error <- renderText(error())
        output$error_alert <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Population gate error", tags$p(error()))
        })
        output$report <- renderUI({
            if (is.null(applied())) return(studio_canvas_empty("filter", "Find cells that match your gate",
                "Set gene detection rules and run the gate to see matching cells and their expression."))
            data <- result()
            settings <- applied()
            groups <- unique(data$summary$group)
            rules_used <- data$summary[1L, , drop = FALSE]
            gene_list <- function(genes) if (nzchar(genes)) genes else "None"
            ex_text <- if (length(settings$exclude)) format_exclude_summary(settings$exclude) else "None"
            tagList(
                tags$h3(settings$label),
                studio_next_step("Visualize expression within this gated population or run unsupervised clustering:",
                    studio_link("Plot gated cells →", "plots", class = "btn btn-sm btn-primary"),
                    studio_link("4. Clustering & Markers →", "cluster", class = "btn btn-sm btn-outline-secondary"),
                    studio_link("Explore Gene Counts", "counts", class = "btn btn-sm btn-outline-secondary")),
                if (length(settings$exclude)) studio_alert("info", "Well / metadata exclusions active",
                    tags$p(sprintf("Discarded from this gate (%s). These discard rules automatically carry over to Gene Counts, Plots, Dot Plots, Clustering, and Integration (or can be pushed into Step 3 Well & Cell Filtering).", ex_text)),
                    actions = if (is.function(sync_qc_exclude)) {
                        actionButton(ns("sync_qc_exclude"), "Push discard rules to Well & Cell Filtering", class = "btn-sm btn-outline-primary")
                    }),
                tags$details(
                    tags$summary("Rules used for this result"),
                    tags$dl(
                        tags$dt("Require every gene"), tags$dd(gene_list(rules_used$required)),
                        tags$dt("Require any gene"), tags$dd(gene_list(rules_used$any_of)),
                        tags$dt("Exclude any gene"), tags$dd(gene_list(rules_used$forbidden)),
                        tags$dt("Expression threshold"), tags$dd(paste(rules_used$layer, "above", rules_used$threshold)),
                        tags$dt("Missing genes"), tags$dd(rules_used$missing_policy),
                        if (length(settings$exclude)) tagList(tags$dt("Discarded wells / metadata"), tags$dd(ex_text))
                    ),
                    if (nzchar(rules_used$applied_qc)) tags$p("This result includes the saved QC filters.")
                ),
                tags$p(class = "studio-muted", "Population percentages use all selected cells. Target panel percentages use population matches."),
                if (length(data$missing_genes)) {
                    studio_alert("warning", "Unavailable rule genes",
                        tags$p(paste("Genes unavailable in this count layer:", paste(data$missing_genes, collapse = ", "))))
                },
                if (any(data$summary$unresolved > 0L)) {
                    studio_alert("info", "Unresolved cells present",
                        tags$p("Percentages are undefined for groups with unresolved cells because missing rule genes could change the outcome."))
                },
                DT::DTOutput(ns("summary")),
                tags$div(class = "actions mt-2",
                    downloadButton(ns("save_gate"), "Download gate CSV"),
                    downloadButton(ns("summary_csv"), "Download population summary CSV"),
                    downloadButton(ns("well_csv"), "Download all selected cells CSV")
                ),
                tags$div(class = "actions query-controls",
                    guided_select(ns("inspect_group"), "Inspect group", groups),
                    guided_select(ns("inspect_matches"), "Show cells", c("Matches", "Unresolved", "All selected"))
                ),
                tags$div(class = "well-table", DT::DTOutput(ns("wells")))
            )
        })
        output$summary <- DT::renderDT({
            data <- result()$summary
            columns <- c("group", "measure", "denominator_type", "denominator", "matched", "unresolved", "percent",
                         "mean_positive_count")
            data <- data[, columns]
            names(data) <- c("Group", "Measure", "Denominator type", "Cells in denominator", "Matches",
                             "Unresolved", "Percent", "Mean count above threshold")
            studio_table(data)
        })
        output$wells <- DT::renderDT({
            data <- result()$wells
            group <- input$inspect_group %||% "Pooled"
            selected <- switch(input$inspect_matches %||% "Matches",
                Matches = data$matched %in% TRUE,
                Unresolved = is.na(data$matched),
                "All selected" = rep(TRUE, nrow(data))
            )
            selected <- selected & seq_len(nrow(data)) %in% result()$group_rows[[group]]
            columns <- c("well", applied()$group_by[nzchar(applied()$group_by %||% "")], "matched",
                         if (nzchar(applied()$expression_gene %||% "")) "expression_count",
                         names(data)[startsWith(names(data), "count:")])
            columns <- intersect(columns, names(data))
            validate(need(any(selected), "No cells in this view."))
            studio_table(data[selected, columns, drop = FALSE])
        })
        gate_text_fields <- c("label", "required", "any_of", "forbidden", "expression_gene", "receptors")
        output$save_gate <- downloadHandler("population-gate.csv", function(file) {
            settings <- req(applied())
            values <- lapply(settings[gate_text_fields], paste, collapse = ", ")
            values$layer <- settings$layer %||% "counts"
            values$threshold <- settings$threshold %||% 0
            values$missing <- settings$missing %||% "Unresolved"
            utils::write.csv(as.data.frame(values), file, row.names = FALSE)
        })
        observeEvent(input$import_gate, {
            tryCatch({
                gate <- utils::read.csv(input$import_gate$datapath, colClasses = "character", na.strings = NULL)
                threshold <- suppressWarnings(as.numeric(gate$threshold))
                if (nrow(gate) != 1L || !all(gate_text_fields %in% names(gate)) ||
                    !isTRUE(gate$layer %in% c("counts", "data")) ||
                    !isTRUE(gate$missing %in% c("Unresolved", "Ignore missing rule genes")) ||
                    !isTRUE(is.finite(threshold) & threshold >= 0)) stop("Choose a valid population gate CSV.")
                updateTextInput(session, "label", value = gate$label)
                for (field in setdiff(gate_text_fields, "label")) update_gene_field(field, gate[[field]])
                updateSelectInput(session, "layer", selected = gate$layer)
                updateNumericInput(session, "threshold", value = threshold)
                updateSelectInput(session, "missing", selected = gate$missing)
                error("")
            }, error = function(e) error(conditionMessage(e)))
        })
        output$summary_csv <- downloadHandler("population-summary.csv", function(file) {
            utils::write.csv(result()$summary, file, row.names = FALSE, na = "")
        })
        output$well_csv <- downloadHandler("population-wells.csv", function(file) {
            utils::write.csv(result()$wells, file, row.names = FALSE, na = "")
        })
        applied
    })
}
