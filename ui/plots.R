studio_plot_types <- c(
    histogram = "Histogram", violin = "Violin plot", box = "Box plot",
    scatter = "Scatter plot", bar = "Cell-count bar chart", dot = "Dot plot"
)

studio_plot_subtitles <- c(
    histogram = "Distribution of one metric",
    violin = "Expression spread across groups",
    box = "Medians & quartiles across groups",
    scatter = "Two genes, metrics, or UMAP/PCA",
    bar = "Cell counts per sample or cluster",
    dot = "Multi-gene × multi-group summary"
)

studio_plot_icons <- c(
    histogram = "chart-simple", violin = "chart-area", box = "sliders",
    scatter = "braille", bar = "chart-column", dot = "grip"
)

studio_plot_help <- c(
    histogram = "Divide a numeric range into bins and count cells in each bin. Grouping draws one histogram per group on the same scale.",
    violin = "Compare the shape and spread of numeric values. Wider sections show where values are more concentrated. The box shows the median and quartiles.",
    box = "Compare the median and quartiles of a numeric value across groups. Points beyond the whiskers show individual observations.",
    scatter = "Draw one point per cell using two genes, fields, or coordinates. Grouping colors points by category.",
    bar = "Count the cells in each category of a metadata field. Leave the grouping empty to see the total.",
    dot = "Compare gene detection across groups. Dot size shows the percentage detected and color shows mean expression."
)

studio_plot_sources <- c(
    qc = "Quality-control metrics", expression = "Gene expression", metadata = "Cell metadata",
    clustering = "Clustering result", integration = "Integration result"
)

studio_source_help <- c(
    qc = "Plot detected genes, raw counts, or mitochondrial percentage per cell. Use metadata to split or color the cells.",
    expression = "Choose RNA genes from the count matrix. Values can be raw counts or log-normalized expression.",
    metadata = "Use imported or edited cell annotations. Numeric columns can be plotted on an axis. Any annotation can define groups.",
    clustering = "Use the PCA or UMAP coordinates and cell annotations from completed clustering. Only cells included in that run have coordinates.",
    integration = "Use the completed joint embedding and its annotations for both datasets. It reflects the QC used for the integration run."
)

plot_population_input <- function(ns, saved, selected, population) {
    gate <- population %||% saved$population
    gate_name <- if (!is.null(gate)) gate$label %||% "Completed population"
    choices <- c("All eligible cells" = "", if (!is.null(gate_name)) stats::setNames("gate", paste("Matches", gate_name, sep = " · ")))
    guided_select(ns("plot_population"), "Cells to plot", choices,
                  selected = selected %||% if (is.null(saved$population)) "" else "gate")
}

plots_server <- function(id, project, qc, population, clustering, integration, edit_code = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        exclusions <- metadata_exclusion_server(input, output, session, project, "plot")
        applied <- reactiveVal()
        result <- reactiveVal()
        error <- reactiveVal("")
        for (axis in c("x", "y")) {
            g_id <- paste0(axis, "_gene")
            gene_selector_feedback(project, input, output, session, g_id, paste0(g_id, "_feedback"), paste0("fix_", g_id, "_case"))
        }

        object_for <- function(source) {
            if (source == "clustering") {
                saved <- clustering()
                if (!is.null(saved)) apply_cluster_labels(saved$object, saved$labels %||% character())
            } else if (source == "integration") {
                integration()$object
            }
        }
        draw <- function(settings) {
            tryCatch({
                sample <- req(project())$sample
                drawn <- scRNAStudio::build_cell_plot(sample, settings, object_for(settings$source))
                result(drawn)
                applied(settings)
                error("")
            }, error = function(e) error(conditionMessage(e)))
        }
        observeEvent(project(), {
            result(NULL)
            applied(NULL)
            error("")
            if (!is.null(project()$plot)) draw(project()$plot)
        }, priority = -10)

        output$panel <- renderUI({
            loaded <- req(project())
            default <- loaded$plot$type %||% if (!is.null(loaded$bubble_plot) || !is.null(loaded$legacy_bubble_plot)) {
                "dot"
            } else "histogram"
            tagList(
                tags$div(class = "studio-plot-picker", role = "group", "aria-label" = "Choose plot type",
                    lapply(names(studio_plot_types), function(pt) {
                        tags$button(type = "button", class = "studio-plot-card",
                            "data-studio-plot-card" = pt,
                            "data-studio-plot-target" = ns("plot_type"),
                            "aria-pressed" = if (identical(pt, default)) "true" else "false",
                            tags$span(class = "studio-feature-icon", studio_icon(studio_plot_icons[[pt]])),
                            tags$span(class = "studio-plot-card-copy",
                                tags$strong(studio_plot_types[[pt]]),
                                tags$small(studio_plot_subtitles[[pt]])))
                    })
                ),
                tags$div(class = "visually-hidden",
                    guided_select(ns("plot_type"), "Plot type", stats::setNames(names(studio_plot_types), studio_plot_types),
                                  selected = default, selectize = FALSE)),
                tags$p(class = "studio-muted small mb-3", textOutput(ns("type_help"), inline = TRUE)),
                conditionalPanel("input.plot_type === 'dot'", ns = ns, uiOutput(NS("bubble", "panel"))),
                conditionalPanel("input.plot_type !== 'dot'", ns = ns,
                    studio_split(
                        tagList(
                            uiOutput(ns("source_choice")),
                            tags$p(class = "studio-muted small", textOutput(ns("source_help"), inline = TRUE)),
                            uiOutput(ns("fields")),
                            conditionalPanel("input.data_source !== 'integration'", ns = ns,
                                tags$details(class = "count-preview",
                                    tags$summary("QC & population subset"),
                                    guided_checkbox(ns("use_qc"), "Use applied QC filters", qc_enabled_on_open(loaded$plot)),
                                    uiOutput(ns("population_choice"))
                                ),
                                uiOutput(ns("pop_exclude_ui")),
                                metadata_exclusion_ui(ns, loaded$sample, loaded$plot)
                            ),
                            tags$details(tags$summary("Appearance & labels"),
                                tags$div(class = "actions query-controls",
                                    guided_text(ns("plot_title"), "Title", loaded$plot$title %||% ""),
                                    guided_text(ns("plot_subtitle"), "Subtitle", loaded$plot$subtitle %||% ""),
                                    guided_text(ns("plot_x_lab"), "X-axis label", loaded$plot$x_lab %||% ""),
                                    guided_text(ns("plot_y_lab"), "Y-axis label", loaded$plot$y_lab %||% ""),
                                    guided_text(ns("plot_color_lab"), "Legend label", loaded$plot$legend_lab %||% ""),
                                    guided_select(ns("theme_name"), "Theme",
                                        c("Minimal" = "minimal", "Classic" = "classic", "Black & white" = "bw", "Linedraw" = "linedraw"),
                                        selected = loaded$plot$theme_name %||% "minimal"),
                                    guided_numeric(ns("axis_size"), "Axis label size", loaded$plot$axis_size %||% 10, min = 6, max = 24),
                                    guided_select(ns("x_angle"), "X-axis label angle",
                                        c("Automatic" = "", "0°" = "0", "45°" = "45", "90°" = "90"),
                                        selected = if (!is.null(loaded$plot$x_angle) && is.finite(loaded$plot$x_angle)) as.character(loaded$plot$x_angle) else ""),
                                    guided_select(ns("legend_position"), "Legend position",
                                        c("Right" = "right", "Bottom" = "bottom", "Top" = "top", "Left" = "left", "Hidden" = "none"),
                                        selected = loaded$plot$legend_position %||% "right"),
                                    guided_text(ns("plot_fill_color"), "Primary color (hex)", loaded$plot$fill_color %||% "#5946ce"),
                                    guided_select(ns("plot_palette"), "Group palette",
                                        c("Viridis" = "viridis_d", "Okabe-Ito (colorblind-safe)" = "okabe_ito",
                                          "Cividis" = "cividis_d", "Magma" = "magma_d", "Plasma" = "plasma_d",
                                          "Dark 2" = "dark2", "Single color" = "single"),
                                        selected = loaded$plot$palette %||% "viridis_d"),
                                    conditionalPanel("input.plot_type === 'histogram'", ns = ns,
                                        guided_numeric(ns("hist_bins"), "Histogram bins", loaded$plot$hist_bins %||% 30L, min = 5, max = 200)
                                    ),
                                    conditionalPanel("input.plot_type === 'violin'", ns = ns,
                                        guided_checkbox(ns("show_box"), "Show inner boxplot",
                                                        if (is.null(loaded$plot$show_box)) TRUE else isTRUE(loaded$plot$show_box))
                                    ),
                                    conditionalPanel("input.plot_type === 'violin' || input.plot_type === 'box'", ns = ns,
                                        guided_checkbox(ns("show_points"), "Overlay individual cells", isTRUE(loaded$plot$show_points))
                                    ),
                                    conditionalPanel("input.plot_type === 'scatter' || input.plot_type === 'violin' || input.plot_type === 'box'", ns = ns,
                                        guided_numeric(ns("plot_point_size"), "Point size", loaded$plot$point_size %||% 0.9, min = 0.1, max = 10, step = 0.1),
                                        guided_numeric(ns("point_alpha"), "Point opacity", loaded$plot$point_alpha %||% 0.65, min = 0.05, max = 1, step = 0.05)
                                    ),
                                    conditionalPanel("input.plot_type === 'histogram' || input.plot_type === 'scatter'", ns = ns,
                                        guided_checkbox(ns("log_x"), "Log1p X axis", isTRUE(loaded$plot$log_x))
                                    ),
                                    conditionalPanel("input.plot_type === 'violin' || input.plot_type === 'box' || input.plot_type === 'scatter'", ns = ns,
                                        guided_checkbox(ns("log_y"), "Log1p Y axis", isTRUE(loaded$plot$log_y))
                                    ),
                                    conditionalPanel("input.plot_type === 'bar'", ns = ns,
                                        guided_checkbox(ns("bar_percent"), "Show percentages (%)", isTRUE(loaded$plot$bar_percent))
                                    )
                                )
                            ),
                            tags$div(class = "actions mt-2",
                                actionButton(ns("draw"), "Create plot", class = "btn-primary"),
                                if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                            ),
                            uiOutput(ns("error_alert")),
                            tags$span(class = "visually-hidden", textOutput(ns("error")))
                        ),
                        uiOutput(ns("report"))
                    )
                )
            )
        })
        output$type_help <- renderText(studio_plot_help[[req(input$plot_type)]])
        output$source_choice <- renderUI({
            saved <- req(project())$plot
            base <- if (identical(input$plot_type, "bar")) "metadata" else c("qc", "expression", "metadata")
            valid <- c(base, if (!is.null(clustering())) "clustering",
                       if (!is.null(integration()$object)) "integration")
            choices <- stats::setNames(valid, studio_plot_sources[valid])
            previous <- isolate(input$data_source)
            candidates <- c(previous, saved$source, valid)
            selected <- candidates[which(candidates %in% valid)[1L]]
            guided_select(ns("data_source"), "Data source", choices, selected = selected)
        })
        output$source_help <- renderText(studio_source_help[[req(input$data_source)]])
        output$population_choice <- renderUI({
            saved <- req(project())$plot
            plot_population_input(ns, saved, isolate(input$plot_population), population())
        })
        output$pop_exclude_ui <- renderUI({
            inherited_population_exclude_ui(ns, population, selected = isolate(input$use_pop_exclude))
        })

        data_fields <- reactive({
            source <- req(input$data_source)
            sample <- req(project())$sample
            scRNAStudio::cell_plot_fields(sample, source, object_for(source))
        })
        output$fields <- renderUI({
            type <- req(input$plot_type)
            source <- req(input$data_source)
            saved <- req(project())$plot
            fields <- data_fields()
            axis_input <- function(name, label, index) {
                selected <- if (identical(saved$source, source)) saved[[name]]
                if (source == "expression") {
                    if (!is.null(selected)) selected <- intersect(selected, fields$axes)
                    gid <- paste0(name, "_gene")
                    return(tagList(
                        gene_selector(ns(gid), label, genes = selected %||% character(),
                                      parameter = "plot_gene", multiple = FALSE,
                                      placeholder = "Type a gene symbol"),
                        uiOutput(ns(paste0(gid, "_feedback")))
                    ))
                }
                axes <- fields$axes
                display <- if (source == "qc") c("Detected genes", "Raw counts", "Mitochondrial (%)") else axes
                fallback <- axes[[min(index, length(axes))]]
                guided_select(ns(name), label, stats::setNames(axes, display),
                              selected = if (length(selected) && selected %in% axes) selected else fallback,
                              parameter = "plot_axis")
            }
            if (type != "bar" && !length(fields$axes)) {
                return(studio_alert("warning", NULL, tags$p("This source has no numeric fields. Choose a cell-count bar chart or select a different source.")))
            }
            tagList(
                if (type != "bar") axis_input("x", if (type == "scatter") "X axis" else "Value", 1L),
                if (type == "scatter") axis_input("y", "Y axis", 2L),
                if (source == "expression" && type != "bar") expression_layer_input(ns("layer"), saved$layer %||% "data"),
                guided_select(ns("group"), if (type == "bar") "Count cells by" else "Group by",
                    c("All cells" = "", stats::setNames(fields$groups, fields$groups)),
                    selected = if (identical(saved$source, source)) saved$group else NULL,
                    parameter = "plot_group"))
        })
        for (axis in c("x", "y")) local({
            field <- axis
            id <- paste0(field, "_gene")
            observeEvent(input[[paste0(id, "_ready")]], {
                saved <- req(project())$plot
                choices <- rownames(project()$sample$counts)
                selected <- if (identical(saved$source, "expression")) intersect(saved[[field]], choices)
                updateSelectizeInput(session, id, choices = gene_selector_choices(choices, selected %||% character()), selected = selected %||% "", server = TRUE)
            })
        })

        build_settings <- function() {
            source <- req(input$data_source)
            type <- req(input$plot_type)
            req(type != "dot")
            gate <- if (source != "integration" && identical(input$plot_population, "gate")) {
                current <- population() %||% project()$plot$population
                if (is.null(current)) {
                    error("Run Population Gating before selecting its matching cells.")
                    return(NULL)
                }
                current
            }
            ex <- if (source != "integration") merge_exclude_lists(exclusions$values(), inherited_population_exclude(input, population)) else list()
            x_g <- parse_gene_list(input$x_gene)
            y_g <- parse_gene_list(input$y_gene)
            ang_raw <- trimws(as.character(input$x_angle %||% ""))
            x_ang <- if (nzchar(ang_raw)) suppressWarnings(as.numeric(ang_raw)) else NULL
            c(list(
                type = type, source = source,
                x = if (source == "expression") (if (length(x_g)) x_g[[1L]] else "") else input$x,
                y = if (source == "expression") (if (length(y_g)) y_g[[1L]] else "") else input$y,
                layer = input$layer %||% "data", group = input$group %||% "",
                qc = if (source != "integration") use_applied_qc(input$use_qc, qc),
                population = gate,
                title = input$plot_title %||% "",
                subtitle = input$plot_subtitle %||% "",
                x_lab = input$plot_x_lab %||% "",
                y_lab = input$plot_y_lab %||% "",
                legend_lab = input$plot_color_lab %||% "",
                theme_name = input$theme_name %||% "minimal",
                axis_size = input$axis_size %||% 10,
                x_angle = x_ang,
                legend_position = input$legend_position %||% "right",
                fill_color = input$plot_fill_color %||% "#5946ce",
                palette = input$plot_palette %||% "viridis_d",
                hist_bins = input$hist_bins %||% 30L,
                log_x = isTRUE(input$log_x),
                log_y = isTRUE(input$log_y),
                show_points = isTRUE(input$show_points),
                show_box = if (is.null(input$show_box)) TRUE else isTRUE(input$show_box),
                point_size = input$plot_point_size %||% 0.9,
                point_alpha = input$point_alpha %||% 0.65,
                bar_percent = isTRUE(input$bar_percent)
            ), if (length(ex)) list(exclude = ex))
        }
        observeEvent(input$draw, {
            settings <- build_settings()
            if (!is.null(settings)) draw(settings)
        })
        observeEvent(input$edit_r, {
            req(!is.null(edit_code))
            settings <- build_settings()
            if (!is.null(settings)) {
                error("")
                edit_code("cell_plot", settings)
            }
        })
        output$error <- renderText(error())
        output$error_alert <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Could not draw plot", tags$p(error()))
        })
        output$report <- renderUI({
            settings <- applied()
            if (is.null(settings)) return(studio_canvas_empty("chart-column", "Your plot will appear here",
                "Choose a plot type and data source, then click Create plot."))
            current <- result()
            tagList(
                tags$p(sprintf("%s · %s cells", studio_plot_sources[[settings$source]], format(current$cells, big.mark = ",")),
                    if (!is.null(settings$population)) paste(" · Gate", settings$population$label),
                    if (length(settings$exclude)) paste(" · Discarded:", format_exclude_summary(settings$exclude)),
                    if (current$omitted) sprintf(" · %s cells with missing values omitted", current$omitted)),
                studio_figure(ns, "figure", studio_plot_types[[settings$type]], studio_plot_help[[settings$type]],
                              downloads = c(list(downloadButton(ns("csv"), "CSV", class = "btn-sm")), figure_exports(ns)),
                              edit = !is.null(edit_code)),
                tags$details(tags$summary("Plot values"), DT::DTOutput(ns("table"))))
        })
        plot <- reactive(req(result())$plot)
        output$figure <- renderPlot(plot(), res = 100)
        output$table <- DT::renderDT(studio_table(req(result())$table))
        output$csv <- downloadHandler("plot-values.csv", function(file) {
            utils::write.csv(req(result())$table, file, row.names = FALSE, na = "")
        })
        bind_figure_exports(input, output, "figure", "scrna-studio-plot", plot)
        applied
    })
}
