qc_comparison_ui <- function(ns, sample) {
    columns <- metadata_choices(sample)
    tags$details(class = "count-preview",
        tags$summary("Compare QC filters"),
        tags$p("Capture the current preview as Filter A, adjust the thresholds, then capture Filter B. Capturing a filter leaves the applied settings in place."),
        tags$div(class = "actions query-controls",
            actionButton(ns("capture_a"), "Capture Filter A"),
            actionButton(ns("capture_b"), "Capture Filter B"),
            guided_select(ns("compare_group"), "Group retention by", columns),
            gene_selector(ns("compare_genes"), "Compare detection of these genes", parameter = "compare_genes"),
            uiOutput(ns("compare_genes_feedback"))
        ),
        tags$details(tags$summary("Compare a population gate"),
            gene_selector(ns("compare_required"), "Require every gene", parameter = "compare_required"),
            uiOutput(ns("compare_required_feedback")),
            gene_selector(ns("compare_any"), "Require at least one of these genes", parameter = "compare_any"),
            uiOutput(ns("compare_any_feedback")),
            gene_selector(ns("compare_forbidden"), "Exclude if any of these genes are expressed", parameter = "compare_forbidden"),
            uiOutput(ns("compare_forbidden_feedback"))
        ),
        uiOutput(ns("comparison_status_alert")),
        tags$span(class = "visually-hidden", textOutput(ns("comparison_status"))),
        uiOutput(ns("comparison"))
    )
}

qc_comparison_server <- function(input, output, session, project, settings, preview, profiles) {
    ns <- session$ns
    filter_a <- reactiveVal()
    filter_b <- reactiveVal()
    error <- reactiveVal("")
    for (g_id in c("compare_genes", "compare_required", "compare_any", "compare_forbidden")) {
        initialize_gene_selector(project, input, session, g_id, NULL)
        gene_selector_feedback(project, input, output, session, g_id, paste0(g_id, "_feedback"), paste0("fix_", g_id, "_case"))
    }
    observeEvent(project(), {
        saved <- project()$qc_profiles
        filter_a(saved$a)
        filter_b(saved$b)
        profiles(saved)
        error("")
    })
    capture <- function(profile) {
        candidate <- preview()
        if (is.character(candidate)) {
            error(candidate)
            return()
        }
        profile(settings())
        profiles(list(a = filter_a(), b = filter_b()))
        error("")
    }
    observeEvent(input$capture_a, capture(filter_a))
    observeEvent(input$capture_b, capture(filter_b))
    output$comparison_status <- renderText({
        if (nzchar(error())) return(error())
        a <- if (is.null(filter_a())) "Filter A pending" else "Filter A captured"
        b <- if (is.null(filter_b())) "Filter B pending" else "Filter B captured"
        paste(a, b, sep = " · ")
    })
    output$comparison_status_alert <- renderUI({
        if (nzchar(error())) return(studio_alert("danger", "Cannot capture QC filter", tags$p(error())))
        has_a <- !is.null(filter_a())
        has_b <- !is.null(filter_b())
        a <- if (has_a) "Filter A captured" else "Filter A pending"
        b <- if (has_b) "Filter B captured" else "Filter B pending"
        type <- if (has_a && has_b) "success" else "info"
        studio_alert(type, NULL, tags$p(paste(a, b, sep = " · ")))
    })
    comparison <- reactive({
        gate <- list(required = parse_gene_list(input$compare_required), any_of = parse_gene_list(input$compare_any),
                     forbidden = parse_gene_list(input$compare_forbidden))
        scRNAStudio::compare_qc(req(project())$sample, req(filter_a()), req(filter_b()),
                                 group_by = input$compare_group %||% "", genes = parse_gene_list(input$compare_genes),
                                 gate = if (any(lengths(gate))) gate)
    })
    html_table <- function(data) {
        tags$table(class = "table table-striped", tags$thead(tags$tr(lapply(names(data), tags$th))),
                   tags$tbody(lapply(seq_len(nrow(data)), function(i) {
                       tags$tr(lapply(data[i, , drop = FALSE], function(value) {
                           tags$td(if (is.na(value)) "—" else format(value, digits = 4, trim = TRUE))
                       }))
                   })))
    }
    profile_description <- function(label, settings) {
        filters <- if (length(settings$filters)) vapply(names(settings$filters), function(column) {
            paste(column, paste(settings$filters[[column]], collapse = ", "), sep = " = ")
        }, character(1L))
        limit <- function(value) if (is.infinite(value)) "unlimited" else as.character(value)
        tags$div(
            tags$h4(label),
            tags$p(sprintf("Genes %s–%s · Counts %s–%s · Mitochondrial %s %s%%",
                           settings$min_features, limit(settings$max_features),
                           settings$min_counts, limit(settings$max_counts),
                           if (isTRUE(settings$mito_strict)) "<" else "≤", settings$max_mito)),
            if (isTRUE(settings$exclude_non_sample)) tags$p("Exclude flagged Empty / Control / qc_exclude wells"),
            if (length(filters)) tags$p(paste(filters, collapse = " · ")),
            if (length(settings$excluded_genes)) tags$p(paste("Exclude detections of",
                paste(settings$excluded_genes, collapse = ", ")))
        )
    }
    changed_cells <- reactive({
        data <- comparison()$cells
        data[data$transition %in% c("A only", "B only"), c("well", "transition"), drop = FALSE]
    })
    report <- function(interactive = FALSE) {
        data <- comparison()
        switched <- changed_cells()
        tagList(
            tags$div(class = "actions query-controls", profile_description("Filter A", filter_a()),
                     profile_description("Filter B", filter_b())),
            tags$h4("Retention and overlap"),
            if (interactive) DT::DTOutput(ns("retention_table")) else html_table(data$retention),
            if (!is.null(data$detection)) tagList(tags$h4("Detection among retained cells"),
                if (interactive) DT::DTOutput(ns("detection_table")) else html_table(data$detection)),
            tags$h4(sprintf("Cells with different retention (%d)", nrow(switched))),
            if (nrow(switched)) {
                if (interactive) DT::DTOutput(ns("transition_table")) else html_table(utils::head(switched, 20L))
            },
            if (!interactive && nrow(switched) > 20L) tags$p("The cell CSV contains all transitions.")
        )
    }
    output$comparison <- renderUI({
        req(filter_a(), filter_b())
        sample <- req(project())$sample
        columns <- metadata_choices(sample)
        row <- names(sample$wells)[tolower(names(sample$wells)) %in% c("row", "well_row")]
        column <- names(sample$wells)[tolower(names(sample$wells)) %in% c("column", "col", "well_column", "well_col")]
        tagList(
            report(interactive = TRUE),
            tags$details(tags$summary("Plate retention map"),
                tags$p("Choose the metadata columns containing well coordinates. Cells at the same coordinate are averaged."),
                tags$div(class = "actions query-controls",
                    guided_select(ns("plate_row"), "Well row", columns, selected = if (length(row)) row[1L] else ""),
                    guided_select(ns("plate_column"), "Well column", columns,
                                selected = if (length(column)) column[1L] else ""),
                    guided_select(ns("plate_group"), "Plate identifier", columns,
                                selected = if ("plate" %in% names(sample$wells)) "plate" else "")
                ),
                studio_figure(ns, "plate_map", "Plate retention",
                    "Each tile shows the fraction of cells retained at a well coordinate for one QC profile.",
                    downloads = figure_exports(ns, c(PNG = "plate_png", PDF = "plate_pdf", SVG = "plate_svg")))
            ),
            tags$div(class = "actions",
                downloadButton(ns("comparison_html"), "HTML report"),
                downloadButton(ns("retention_csv"), "Retention CSV"),
                downloadButton(ns("transition_csv"), "Cell transitions CSV"),
                if (!is.null(comparison()$detection)) downloadButton(ns("detection_csv"), "Detection CSV"))
        )
    })
    output$retention_table <- DT::renderDT(studio_table(comparison()$retention))
    output$detection_table <- DT::renderDT(studio_table(req(comparison()$detection)))
    output$transition_table <- DT::renderDT(studio_table(changed_cells()))
    plate_plot <- reactive({
        row <- req(input$plate_row)
        column <- req(input$plate_column)
        validate(need(row != column, "Choose different columns for row and column coordinates."))
        data <- comparison()$cells
        wells <- req(project())$sample$wells
        plate <- input$plate_group %||% ""
        grid <- data.frame(row = wells[[row]], column = wells[[column]],
                           plate = if (nzchar(plate)) wells[[plate]] else "All cells",
                           A = data$retained_a, B = data$retained_b)
        grid <- grid[stats::complete.cases(grid), ]
        validate(need(nrow(grid), "No cells have both coordinates."))
        grid <- stats::aggregate(cbind(A, B) ~ row + column + plate, grid, mean)
        map <- rbind(transform(grid, profile = "Filter A", retention = A),
                     transform(grid, profile = "Filter B", retention = B))
        map$row <- factor(map$row, levels = rev(sort(unique(map$row))))
        map$column <- factor(map$column, levels = sort(unique(map$column)))
        ggplot2::ggplot(map, ggplot2::aes(x = column, y = row, fill = retention)) +
            ggplot2::geom_tile(color = "white") + ggplot2::facet_grid(plate ~ profile) +
            ggplot2::scale_fill_viridis_c(limits = c(0, 1), labels = scales::label_percent()) +
            ggplot2::labs(x = "Well column", y = "Well row", fill = "Retained") + ggplot2::theme_minimal()
    })
    output$plate_map <- renderPlot(plate_plot())
    bind_figure_exports(input, output, "plate_map", "qc-plate-retention", plate_plot,
                        ids = c(png = "plate_png", pdf = "plate_pdf", svg = "plate_svg"))
    output$comparison_html <- downloadHandler("qc-comparison.html", function(file) {
        document <- tags$html(lang = "en",
            tags$head(tags$meta(charset = "utf-8"), tags$title("QC filter comparison"),
                      tags$style("body{font-family:system-ui;margin:2rem;color:#172222}table{border-collapse:collapse}td,th{padding:.35rem .7rem;border:1px solid #ccc;text-align:left}@media print{button{display:none}}")),
            tags$body(tags$h1("QC filter comparison"), tags$p(req(project())$sample$name),
                      tags$button(type = "button", onclick = "window.print()", "Print or save as PDF"), report()))
        writeLines(paste0("<!doctype html>\n", as.character(document)), file, useBytes = TRUE)
    })
    csv_download <- function(name, field) {
        downloadHandler(name, function(file) {
            utils::write.csv(req(comparison()[[field]]), file, row.names = FALSE, na = "")
        })
    }
    output$retention_csv <- csv_download("qc-retention.csv", "retention")
    output$transition_csv <- csv_download("qc-cell-transitions.csv", "cells")
    output$detection_csv <- csv_download("qc-detection.csv", "detection")
}
