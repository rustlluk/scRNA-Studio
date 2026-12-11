bubble_plots_server <- function(id, project, qc, edit_code = NULL, population = reactiveVal()) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        applied <- reactiveVal()
        query_applied <- reactiveVal()
        gates <- reactiveVal(list())
        error <- reactiveVal("")
        initialize_gene_selector(project, input, session, "genes", "bubble_plot")
        gene_selector_feedback(project, input, output, session)
        for (g_id in c("required", "any_of", "forbidden")) local({
            gid <- g_id
            initialize_gene_selector(project, input, session, gid, NULL,
                selected_fn = function(loaded) {
                    all <- isolate(gates())
                    idx <- isolate(selected_gate())
                    if (length(all) && idx %in% seq_along(all)) all[[idx]][[1L]][[gid]] else character()
                })
            gene_selector_feedback(project, input, output, session, gid, paste0(gid, "_feedback"), paste0("fix_", gid, "_case"))
        })
        filters <- metadata_filter_server(input, output, session, project, "bubble_plot")
        exclusions <- metadata_exclusion_server(input, output, session, project, "bubble_plot")

        observeEvent(project(), {
            saved <- project()$bubble_plot
            applied(saved)
            query_applied(saved)
            gates(saved$gates %||% project()$legacy_bubble_plot$gates %||% list())
            error("")
        })
        output$panel <- renderUI({
            loaded <- req(project())
            settings <- loaded$bubble_plot
            studio_split(
                tagList(
                    tags$p(class = "studio-muted small",
                           "Dot size shows the percentage of cells above the threshold. Color shows mean expression across each group."),
                    tags$div(class = "actions query-controls",
                        gene_selector(ns("genes"), "Plot genes", settings$genes %||% character()),
                        uiOutput(ns("gene_feedback")),
                        guided_select(ns("source"), "Rows", c("Metadata groups", "Custom populations"),
                                    selected = if (length(settings$gates %||% loaded$legacy_bubble_plot$gates)) "Custom populations" else "Metadata groups")
                    ),
                    conditionalPanel("input.source === 'Metadata groups'", ns = ns,
                        guided_select(ns("group_by"), "Group by", metadata_choices(loaded$sample, "All cells"),
                                    selected = settings$group_by %||% "")
                    ),
                    conditionalPanel("input.source === 'Custom populations'", ns = ns,
                        uiOutput(ns("gate_editor")),
                        guided_select(ns("overlap"), "Overlapping gate components", c("Unique cells", "Per component"),
                                    selected = settings$overlap %||% "Unique cells")
                    ),
                    tags$details(class = "count-preview",
                        tags$summary("Layer, threshold & cell filter"),
                        tags$div(class = "actions query-controls",
                            expression_layer_input(ns("layer"), settings$layer %||% "data"),
                            guided_numeric(ns("threshold"), "Expression must exceed", settings$threshold %||% 0, min = 0),
                            metadata_filter_ui(ns, loaded$sample, settings),
                            guided_checkbox(ns("use_qc"), "Use applied QC filters", qc_enabled_on_open(settings)),
                            uiOutput(ns("population_choice"))
                        ),
                        uiOutput(ns("pop_exclude_ui")),
                        metadata_exclusion_ui(ns, loaded$sample, settings)
                    ),
                    tags$details(tags$summary("Appearance & color scale"),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("scale_mode"), "Expression scaling",
                                c("Raw mean expression" = "raw", "Per-gene Z-score" = "zscore"),
                                selected = settings$scale_mode %||% "raw"),
                            guided_select(ns("palette"), "Color palette",
                                list(
                                    "Perceptual (Viridis family)" = c(
                                        "Viridis" = "D", "Cividis (colorblind-safe)" = "E",
                                        "Magma" = "A", "Plasma" = "C", "Mako" = "G", "Rocket" = "F"
                                    ),
                                    "Clean sequential" = c(
                                        "Light Grey → Blue" = "grey_blue",
                                        "Light Grey → Red" = "grey_red",
                                        "White → Purple" = "white_purple"
                                    ),
                                    "Diverging (great for Z-scores)" = c(
                                        "Blue – White – Red" = "blue_white_red",
                                        "Purple – White – Teal" = "purple_white_teal"
                                    ),
                                    "Custom" = c("Custom hex colors" = "custom")
                                ),
                                selected = settings$palette %||% parameter_default("palette")),
                            conditionalPanel("input.palette === 'custom'", ns = ns,
                                guided_text(ns("color_low"), "Low color (hex)", settings$color_low %||% "#e5e7eb"),
                                guided_text(ns("color_mid"), "Mid color (optional hex)", settings$color_mid %||% ""),
                                guided_text(ns("color_high"), "High color (hex)", settings$color_high %||% "#5946ce")
                            ),
                            conditionalPanel(
                                "input.palette === 'blue_white_red' || input.palette === 'purple_white_teal' || input.palette === 'custom'",
                                ns = ns,
                                guided_numeric(ns("color_midpoint"), "Diverging midpoint (blank for auto)",
                                               settings$color_midpoint %||% NA_real_)
                            ),
                            guided_numeric(ns("color_min"), "Color minimum (blank for automatic)", settings$color_min %||% NA_real_),
                            guided_numeric(ns("color_max"), "Color maximum (blank for automatic)", settings$color_max %||% NA_real_),
                            guided_select(ns("sizing"), "Dot sizing", c("Continuous", "Percentage bins"),
                                        selected = settings$sizing %||% "Continuous"),
                            conditionalPanel("input.sizing === 'Percentage bins'", ns = ns,
                                guided_text(ns("bins"), "Bin upper limits (%)", settings$bins %||% "25, 50, 75, 100")
                            ),
                            guided_numeric(ns("dot_size"), "Maximum dot size", settings$dot_size %||% parameter_default("dot_size"), min = 1, max = 20),
                            guided_checkbox(ns("dot_stroke"), "Draw dot borders", isTRUE(settings$dot_stroke)),
                            guided_checkbox(ns("flip"), "Flip axes", isTRUE(settings$flip)),
                            guided_checkbox(ns("cluster_order"), "Order groups by mean expression similarity",
                                          isTRUE(settings$cluster_order)),
                            guided_checkbox(ns("cluster_genes"), "Order genes by expression similarity",
                                          isTRUE(settings$cluster_genes))
                        )
                    ),
                    tags$details(tags$summary("Labels, theme & layout"),
                        tags$div(class = "actions query-controls",
                            guided_text(ns("plot_title"), "Title", settings$title %||% ""),
                            guided_text(ns("plot_subtitle"), "Subtitle", settings$subtitle %||% ""),
                            guided_text(ns("plot_x_lab"), "X-axis label", settings$x_lab %||% ""),
                            guided_text(ns("plot_y_lab"), "Y-axis label", settings$y_lab %||% ""),
                            guided_text(ns("plot_color_lab"), "Color legend label", settings$color_lab %||% ""),
                            guided_text(ns("plot_size_lab"), "Size legend label", settings$size_lab %||% ""),
                            guided_select(ns("theme_name"), "Theme",
                                c("Minimal" = "minimal", "Classic" = "classic", "Black & white" = "bw", "Linedraw" = "linedraw"),
                                selected = settings$theme_name %||% "minimal"),
                            guided_numeric(ns("axis_size"), "Axis label size", settings$axis_size %||% parameter_default("axis_size"), min = 6, max = 24),
                            guided_select(ns("x_angle"), "X-axis label angle", c("0°" = "0", "45°" = "45", "90°" = "90"),
                                selected = as.character(settings$x_angle %||% "45")),
                            guided_select(ns("legend_position"), "Legend position",
                                c("Right" = "right", "Bottom" = "bottom", "Top" = "top", "Left" = "left", "Hidden" = "none"),
                                selected = settings$legend_position %||% "right")
                        )
                    ),
                    tags$div(class = "actions mt-2",
                        actionButton(ns("run"), "Draw dot plot", class = "btn-primary"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("error_alert")),
                    tags$span(class = "visually-hidden", textOutput(ns("error")))
                ),
                uiOutput(ns("report"))
            )
        })
        output$population_choice <- renderUI({
            settings <- req(project())$bubble_plot
            plot_population_input(ns, settings, isolate(input$plot_population), population())
        })
        output$pop_exclude_ui <- renderUI({
            inherited_population_exclude_ui(ns, population, selected = isolate(input$use_pop_exclude))
        })

        selected_gate <- reactive({
            all <- gates()
            id <- input$gate_id %||% 1L
            if (!length(all) || !id %in% seq_along(all)) return(1L)
            as.integer(id)
        })
        gate_selection <- reactiveVal(1L)
        output$gate_editor <- renderUI({
            all <- gates()
            tagList(
                if (length(all)) guided_select(ns("gate_id"), "Population",
                    stats::setNames(seq_along(all), names(all)), selected = gate_selection()),
                uiOutput(ns("gate_fields")),
                tags$div(class = "actions",
                    actionButton(ns("save_gate"), "Save population edits"),
                    actionButton(ns("add_gate"), "Add population"),
                    actionButton(ns("duplicate_gate"), "Duplicate"),
                    actionButton(ns("up_gate"), "Move up"),
                    actionButton(ns("down_gate"), "Move down"),
                    actionButton(ns("delete_gate"), "Delete")
                )
            )
        })
        output$gate_fields <- renderUI({
            all <- gates()
            index <- selected_gate()
            gate <- if (length(all)) all[[index]][[1L]] else list()
            tagList(
                guided_text(ns("gate_name"), "Population name", if (length(all)) names(all)[index] else "Population"),
                gene_selector(ns("required"), "Require every gene", gate$required %||% character(), parameter = "required"),
                uiOutput(ns("required_feedback")),
                gene_selector(ns("any_of"), "Require at least one of these genes", gate$any_of %||% character(), parameter = "any_of"),
                uiOutput(ns("any_of_feedback")),
                gene_selector(ns("forbidden"), "Exclude if any of these genes are expressed", gate$forbidden %||% character(), parameter = "forbidden"),
                uiOutput(ns("forbidden_feedback"))
            )
        })
        save_gate <- function(add = FALSE) {
            all <- gates()
            index <- if (add || !length(all)) length(all) + 1L else selected_gate()
            name <- trimws(input$gate_name %||% "")
            if (!nzchar(name) || name %in% names(all)[-index]) {
                error("Enter a distinct population name.")
                return()
            }
            components <- if (index <= length(all)) all[[index]] else list()
            components[[1L]] <- list(required = parse_gene_list(input$required), any_of = parse_gene_list(input$any_of),
                                     forbidden = parse_gene_list(input$forbidden))
            all[[index]] <- components
            names(all)[index] <- name
            gate_selection(index)
            gates(all)
            error("")
        }
        observeEvent(input$save_gate, save_gate())
        observeEvent(input$add_gate, {
            all <- gates()
            if (!length(all)) {
                save_gate(add = TRUE)
            } else {
                name <- tail(make.unique(c(names(all), "Population")), 1L)
                all[[name]] <- list(list(required = character(), any_of = character(), forbidden = character()))
                gate_selection(length(all))
                gates(all)
            }
        })
        observeEvent(input$duplicate_gate, {
            all <- gates()
            req(length(all))
            name <- tail(make.unique(c(names(all), names(all)[selected_gate()])), 1L)
            all[[name]] <- all[[selected_gate()]]
            gate_selection(length(all))
            gates(all)
        })
        observeEvent(input$delete_gate, {
            index <- selected_gate()
            all <- gates()[-index]
            gate_selection(max(1L, min(index, length(all))))
            gates(all)
        })
        move_gate <- function(by) {
            all <- gates()
            index <- selected_gate()
            target <- index + by
            req(target %in% seq_along(all))
            order <- seq_along(all)
            order[c(index, target)] <- c(target, index)
            gate_selection(target)
            gates(all[order])
        }
        observeEvent(input$up_gate, move_gate(-1L))
        observeEvent(input$down_gate, move_gate(1L))

        figure_fields <- c(
            "sizing", "bins", "color_min", "color_max", "flip", "cluster_order", "cluster_genes",
            "palette", "scale_mode", "dot_size", "axis_size", "dot_stroke",
            "theme_name", "x_angle", "legend_position",
            "color_low", "color_mid", "color_high", "color_midpoint",
            "title", "subtitle", "x_lab", "y_lab", "color_lab", "size_lab"
        )
        run_query <- function(settings) {
            args <- settings[setdiff(names(settings), figure_fields)]
            do.call(scRNAStudio::bubble_plot_data, c(list(sample = req(project())$sample), args))
        }
        read_figure_inputs <- function(fallback = list()) {
            x_ang_raw <- input$x_angle %||% fallback$x_angle %||% 45
            x_ang <- suppressWarnings(as.numeric(x_ang_raw))
            if (!is.finite(x_ang)) x_ang <- 45
            list(
                sizing = input$sizing %||% fallback$sizing %||% "Continuous",
                bins = input$bins %||% fallback$bins %||% "25, 50, 75, 100",
                color_min = if (!is.null(input$color_min)) input$color_min else (fallback$color_min %||% NA_real_),
                color_max = if (!is.null(input$color_max)) input$color_max else (fallback$color_max %||% NA_real_),
                flip = if (!is.null(input$flip)) isTRUE(input$flip) else isTRUE(fallback$flip),
                cluster_order = if (!is.null(input$cluster_order)) isTRUE(input$cluster_order) else isTRUE(fallback$cluster_order),
                cluster_genes = if (!is.null(input$cluster_genes)) isTRUE(input$cluster_genes) else isTRUE(fallback$cluster_genes),
                palette = input$palette %||% fallback$palette %||% parameter_default("palette"),
                scale_mode = input$scale_mode %||% fallback$scale_mode %||% "raw",
                dot_size = input$dot_size %||% fallback$dot_size %||% parameter_default("dot_size"),
                axis_size = input$axis_size %||% fallback$axis_size %||% parameter_default("axis_size"),
                dot_stroke = if (!is.null(input$dot_stroke)) isTRUE(input$dot_stroke) else isTRUE(fallback$dot_stroke),
                theme_name = input$theme_name %||% fallback$theme_name %||% "minimal",
                x_angle = x_ang,
                legend_position = input$legend_position %||% fallback$legend_position %||% "right",
                color_low = input$color_low %||% fallback$color_low %||% "#e5e7eb",
                color_mid = input$color_mid %||% fallback$color_mid %||% "",
                color_high = input$color_high %||% fallback$color_high %||% "#5946ce",
                color_midpoint = if (!is.null(input$color_midpoint)) input$color_midpoint else (fallback$color_midpoint %||% NA_real_),
                title = input$plot_title %||% fallback$title %||% "",
                subtitle = input$plot_subtitle %||% fallback$subtitle %||% "",
                x_lab = input$plot_x_lab %||% fallback$x_lab %||% "",
                y_lab = input$plot_y_lab %||% fallback$y_lab %||% "",
                color_lab = input$plot_color_lab %||% fallback$color_lab %||% "",
                size_lab = input$plot_size_lab %||% fallback$size_lab %||% ""
            )
        }
        validate_figure <- function(fig) {
            if (!isTRUE(fig$dot_size >= 1 && fig$dot_size <= 20 &&
                        fig$axis_size >= 6 && fig$axis_size <= 24)) {
                stop("Set maximum dot size from 1 to 20 mm and axis labels from 6 to 24 pt.")
            }
            if (isTRUE(fig$color_min >= fig$color_max)) stop("The color maximum must exceed the minimum.")
            if (identical(fig$sizing, "Percentage bins")) {
                bins <- suppressWarnings(as.numeric(unlist(strsplit(trimws(fig$bins), "[,;[:space:]]+"), use.names = FALSE)))
                if (!length(bins) || anyNA(bins) || any(diff(bins) <= 0) || min(bins) <= 0 || tail(bins, 1L) != 100) {
                    stop("Enter increasing percentage limits above zero and ending at 100.")
                }
            }
            fig
        }
        draft <- reactive({
            applied_qc <- use_applied_qc(input$use_qc, qc)
            custom <- identical(input$source, "Custom populations")
            if (custom && !length(gates())) stop("Add a custom population before drawing the plot.")
            gate <- if (identical(input$plot_population, "gate")) {
                selected <- population() %||% project()$bubble_plot$population
                if (is.null(selected)) stop("Run Population Gating before selecting its matching cells.")
                selected
            }
            ex <- merge_exclude_lists(exclusions$values(), inherited_population_exclude(input, population))
            fig <- validate_figure(read_figure_inputs())
            settings <- c(
                list(genes = parse_gene_list(input$genes), layer = input$layer %||% "data",
                     threshold = input$threshold %||% 0, group_by = input$group_by %||% "",
                     gates = if (custom) gates(), overlap = input$overlap %||% "Unique cells",
                     qc = applied_qc, filters = filters(), population = gate),
                fig,
                if (length(ex)) list(exclude = ex)
            )
            settings
        })
        open_or_run <- function(open) {
            tryCatch({
                settings <- draft()
                if (open) return(edit_code("bubble", list(query = settings[setdiff(names(settings), figure_fields)],
                                                         figure = settings[figure_fields])))
                run_query(settings)
                applied(settings)
                query_applied(settings)
                error("")
            }, error = function(e) error(conditionMessage(e)))
        }
        observeEvent(input$run, open_or_run(FALSE))
        observeEvent(input$edit_r, if (!is.null(edit_code)) open_or_run(TRUE))

        result <- reactive(run_query(req(query_applied())))
        output$error <- renderText(error())
        output$error_alert <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Dot plot error", tags$p(error()))
        })
        output$report <- renderUI({
            if (is.null(applied())) return(studio_canvas_empty("braille", "Compare expression across groups",
                "Choose genes and draw a dot plot to compare detection and mean expression."))
            data <- result()
            tagList(
                if (length(data$missing_genes)) studio_alert("warning", NULL,
                    tags$p(paste("Unavailable genes:", paste(data$missing_genes, collapse = ", ")))),
                if (anyNA(data$table$percent)) tags$p(class = "studio-muted", "Groups with no eligible cells or unresolved rules and missing genes have no dot."),
                studio_figure(ns, "plot", "Expression by group",
                    "Dot area maps the percentage above the detection threshold. Color is the mean expression across all cells in the group. Missing values and zero detection have no dot.",
                    height = paste0(plot_size()[["height"]] * 80, "px"),
                    downloads = c(list(downloadButton(ns("csv"), "CSV", class = "btn-sm")), figure_exports(ns)),
                    edit = !is.null(edit_code)),
                tags$details(tags$summary("Plot values"), DT::DTOutput(ns("plot_values")))
            )
        })
        output$plot_values <- DT::renderDT({
            fields <- c("population", "gene", "denominator", "numerator", "unresolved", "percent", "mean_expression")
            studio_table(result()$table[, fields])
        })
        active_figure <- reactive({
            saved <- req(applied())
            tryCatch(
                validate_figure(read_figure_inputs(saved)),
                error = function(e) saved[intersect(figure_fields, names(saved))]
            )
        })
        plot_size <- reactive({
            data <- result()$table
            axes <- c(length(unique(data$gene)), length(unique(data$population)))
            if (isTRUE(active_figure()$flip)) axes <- rev(axes)
            c(width = max(7, 2 + 0.3 * axes[1L]), height = max(4, 1.5 + 0.29 * axes[2L]))
        })
        plot <- reactive(do.call(scRNAStudio::plot_expression_bubbles,
                                 c(list(table = result()$table), active_figure())))
        output$plot <- renderPlot(plot(), res = 100)
        output$csv <- downloadHandler("dot-plot-values.csv", function(file) {
            utils::write.csv(result()$table, file, row.names = FALSE, na = "")
        })
        bind_figure_exports(input, output, "plot", "dot-plot", plot, plot_size)
        applied
    })
}
