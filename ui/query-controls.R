studio_dom_id <- function(x) {
    x <- as.character(x %||% "")
    if (!length(x)) return(character())
    vapply(x, function(val) {
        if (nzchar(val) && grepl("^[A-Za-z0-9_]+$", val) && !startsWith(val, "id_")) {
            return(val)
        }
        paste0("id_", paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(val)))), collapse = ""))
    }, character(1L), USE.NAMES = FALSE)
}

parse_gene_list <- function(text) {
    raw <- as.character(text %||% character())
    raw <- raw[!is.na(raw) & nzchar(trimws(raw))]
    if (!length(raw)) return(character())
    chunks <- trimws(unlist(strsplit(raw, "[,;\t\r\n]+"), use.names = FALSE))
    chunks <- chunks[nzchar(chunks)]
    if (!length(chunks)) return(character())
    out <- character()
    for (chunk in chunks) {
        if (!grepl("[[:space:]]", chunk)) {
            out <- c(out, chunk)
        } else if (isTRUE(scRNAStudio::is_gene_alias_phrase(chunk))) {
            out <- c(out, chunk)
        } else {
            words <- strsplit(chunk, "[[:space:]]+")[[1L]]
            words <- words[nzchar(words)]
            n_w <- length(words)
            i <- 1L
            while (i <= n_w) {
                matched_phrase <- NULL
                max_len <- min(6L, n_w - i + 1L)
                if (max_len >= 2L) {
                    cands <- vapply(seq.int(max_len, 2L), function(len) {
                        paste(words[seq.int(i, i + len - 1L)], collapse = " ")
                    }, character(1L))
                    hits <- scRNAStudio::is_gene_alias_phrase(cands)
                    if (any(hits)) {
                        hit_idx <- which(hits)[[1L]]
                        matched_phrase <- cands[[hit_idx]]
                        i <- i + (max_len - hit_idx + 1L)
                    }
                }
                if (!is.null(matched_phrase)) {
                    out <- c(out, matched_phrase)
                } else {
                    out <- c(out, words[[i]])
                    i <- i + 1L
                }
            }
        }
    }
    unique(out[nzchar(out)])
}

detect_gene_species <- function(feature_names) {
    features <- as.character(feature_names %||% character())
    features <- features[nzchar(features)]
    if (!length(features)) return("Unknown")
    has_human_mt <- any(startsWith(features, "MT-"))
    has_mouse_mt <- any(startsWith(features, "mt-"))
    if (has_human_mt && !has_mouse_mt) return("Human")
    if (has_mouse_mt && !has_human_mt) return("Mouse")
    sample_genes <- utils::head(features[!grepl("^(MT-|mt-|ERCC-)", features)], 500L)
    if (!length(sample_genes)) return("Unknown")
    upper_count <- sum(grepl("^[A-Z0-9.-]+$", sample_genes))
    title_count <- sum(grepl("^[A-Z][a-z0-9.-]+$", sample_genes))
    if (upper_count > title_count * 1.5) "Human" else if (title_count > upper_count * 1.5) "Mouse" else "Unknown"
}

metadata_choices <- function(sample, empty = "None", include_well = FALSE) {
    exclude_cols <- if (isTRUE(include_well)) "barcode" else c("well", "barcode")
    columns <- setdiff(names(sample$wells), exclude_cols)
    labels <- columns
    if (isTRUE(include_well)) labels[columns == "well"] <- "Well / Cell ID (well)"
    c(stats::setNames("", empty), stats::setNames(columns, labels))
}

metadata_filter_ui <- function(ns, sample, settings) {
    tagList(
        guided_select(ns("filter_column"), "Filter by metadata", metadata_choices(sample),
                    selected = names(settings$filters)[1L] %||% ""),
        uiOutput(ns("filter_values"))
    )
}

metadata_filter_server <- function(input, output, session, project, settings_field) {
    output$filter_values <- renderUI({
        loaded <- req(project())
        column <- input$filter_column %||% ""
        req(nzchar(column), column %in% names(loaded$sample$wells))
        values <- as.character(loaded$sample$wells[[column]])
        guided_selectize(session$ns("values"), "Keep values", sort(unique(values[nzchar(values) & !is.na(values)])),
                       selected = loaded[[settings_field]]$filters[[column]], multiple = TRUE)
    })
    reactive({
        column <- input$filter_column %||% ""
        if (!nzchar(column)) return(list())
        validate(need(length(input$values), "Select at least one metadata value."))
        stats::setNames(list(input$values), column)
    })
}

format_exclude_summary <- function(exclude) {
    if (!is.list(exclude) || !length(exclude)) return("")
    paste(vapply(names(exclude), function(col) {
        sprintf("%s != %s", col, paste(exclude[[col]], collapse = ", "))
    }, character(1L)), collapse = " · ")
}

merge_exclude_lists <- function(a = list(), b = list()) {
    cols <- union(names(a), names(b))
    out <- stats::setNames(lapply(cols, function(col) {
        vals <- unique(as.character(c(a[[col]], b[[col]])))
        vals[!is.na(vals) & nzchar(vals)]
    }), cols)
    out[lengths(out) > 0L]
}

inherited_population_exclude <- function(input, population) {
    pop <- if (is.function(population)) population() else population
    if (!is.list(pop) || !length(pop$exclude)) return(list())
    if (isTRUE(input$use_pop_exclude %||% TRUE)) pop$exclude else list()
}

inherited_population_exclude_ui <- function(ns, population, selected = NULL) {
    pop <- if (is.function(population)) population() else population
    if (!is.list(pop) || !length(pop$exclude)) return(NULL)
    label <- paste0("Also discard from Population Gating (", format_exclude_summary(pop$exclude), ")")
    guided_checkbox(ns("use_pop_exclude"), label, value = if (is.null(selected)) TRUE else isTRUE(selected))
}

metadata_exclusion_ui <- function(ns, sample, settings) {
    ex <- settings$exclude %||% list()
    has_ex <- length(ex) > 0L
    tagList(
        tags$details(class = "count-preview", open = if (has_ex) "open" else NULL,
            tags$summary("Discard wells, subjects, or metadata from analysis"),
            tags$div(class = "actions query-controls",
                guided_selectize(ns("exclude_wells"), "Discard specific wells / cells",
                                 choices = ex$well %||% character(), selected = ex$well %||% character(),
                                 multiple = TRUE, parameter = "exclude_wells",
                                 options = list(plugins = list("remove_button"), splitOn = I("/[,;\\s]+/"),
                                                placeholder = "Search or paste well / cell IDs")),
                guided_select(ns("exclude_column"), "Discard by metadata field",
                              metadata_choices(sample, empty = "None", include_well = TRUE),
                              selected = "", parameter = "exclude_column"),
                uiOutput(ns("exclude_values_ui"))
            ),
            uiOutput(ns("pinned_excludes_ui"))
        )
    )
}

metadata_exclusion_server <- function(input, output, session, project, settings_field = NULL, get_settings = NULL) {
    ns <- session$ns
    pinned <- reactiveVal(list())

    apply_rules <- function(ex) {
        if (is.list(ex) && length(ex)) {
            ex_cols <- ex[setdiff(names(ex), "well")]
            pinned(ex_cols[lengths(ex_cols) > 0L])
            sel_wells <- as.character(ex$well %||% character())
        } else {
            pinned(list())
            sel_wells <- character()
        }
        session$onFlushed(function() {
            wells <- isolate(project()$sample$wells$well) %||% character()
            updateSelectizeInput(session, "exclude_wells", choices = unique(c("", sel_wells, wells)),
                                 selected = sel_wells, server = TRUE)
        }, once = TRUE)
    }

    observeEvent(project(), {
        loaded <- project()
        settings <- if (is.null(loaded)) NULL else if (is.function(get_settings)) get_settings(loaded) else if (!is.null(settings_field)) loaded[[settings_field]] else NULL
        apply_rules(settings$exclude)
    })

    output$exclude_values_ui <- renderUI({
        loaded <- req(project())
        column <- input$exclude_column %||% ""
        req(nzchar(column), column %in% names(loaded$sample$wells))
        vals <- as.character(loaded$sample$wells[[column]])
        vals <- sort(unique(vals[nzchar(vals) & !is.na(vals)]))
        existing <- isolate(pinned()[[column]]) %||% character()
        tagList(
            guided_selectize(ns("exclude_values"), "Discard values", utils::head(vals, 500L),
                             selected = existing, multiple = TRUE, parameter = "exclude_values"),
            actionButton(ns("pin_exclude"), "Add discard rule", class = "btn-sm btn-outline-secondary")
        )
    })

    observeEvent(input$pin_exclude, {
        col <- input$exclude_column %||% ""
        vals <- as.character(input$exclude_values %||% character())
        req(nzchar(col), length(vals) > 0L)
        cur <- pinned()
        cur[[col]] <- unique(c(cur[[col]], vals))
        pinned(cur)
        updateSelectInput(session, "exclude_column", selected = "")
    })

    observeEvent(input$clear_excludes, pinned(list()))

    output$pinned_excludes_ui <- renderUI({
        rules <- pinned()
        if (!length(rules)) return(NULL)
        tags$div(class = "studio-pinned-rules",
            tags$small(class = "studio-muted d-block mb-1", "Pinned metadata discard rules:"),
            tags$div(class = "actions",
                lapply(names(rules), function(col) {
                    tags$span(class = "studio-pill",
                              sprintf("%s != %s", col, paste(rules[[col]], collapse = ", ")))
                }),
                actionButton(ns("clear_excludes"), "Clear pinned rules", class = "btn-sm btn-outline-secondary")
            )
        )
    })

    list(
        values = reactive({
            out <- pinned()
            w <- as.character(input$exclude_wells %||% character())
            w <- unique(w[nzchar(w)])
            if (length(w)) out[["well"]] <- unique(c(out[["well"]], w))
            col <- input$exclude_column %||% ""
            vals <- as.character(input$exclude_values %||% character())
            vals <- unique(vals[nzchar(vals)])
            if (nzchar(col) && length(vals)) out[[col]] <- unique(c(out[[col]], vals))
            out[lengths(out) > 0L]
        }),
        set_rules = function(new_ex) {
            merged <- merge_exclude_lists(isolate(pinned()), new_ex)
            cur_w <- as.character(isolate(input$exclude_wells) %||% character())
            cur_w <- unique(cur_w[nzchar(cur_w)])
            if (length(cur_w)) merged[["well"]] <- unique(c(merged[["well"]], cur_w))
            apply_rules(merged)
        },
        reset = function() {
            pinned(list())
            updateSelectInput(session, "exclude_column", selected = "")
            wells <- isolate(project()$sample$wells$well) %||% character()
            updateSelectizeInput(session, "exclude_wells", choices = unique(c("", wells)),
                                 selected = character(), server = TRUE)
        }
    )
}

expression_layer_input <- function(id, layer = "counts") {
    guided_select(id, "Expression layer", c("Raw counts" = "counts", "Log-normalized expression" = "data"),
                selected = layer, parameter = "layer")
}

use_applied_qc <- function(value, qc) {
    if (isTRUE(value %||% TRUE)) qc()
}

qc_enabled_on_open <- function(settings, field = "qc") {
    is.null(settings) || !is.null(settings[[field]])
}

gene_selector_choices <- function(features, selected = character(), species = NULL, include_empty = TRUE) {
    features <- unique(as.character(features %||% character()))
    features <- features[!is.na(features) & nzchar(features)]
    selected <- parse_gene_list(selected)
    vals <- unique(c(if (isTRUE(include_empty)) "", selected, features))
    if (!length(vals)) vals <- ""
    hints <- scRNAStudio::gene_alias_hints(vals, species = species)
    aliases <- unname(hints[vals])
    aliases[is.na(aliases)] <- ""
    data.frame(value = vals, label = vals, aliases = aliases, stringsAsFactors = FALSE)
}

gene_selector <- function(id, label, genes = character(), parameter = sub("^.*-", "", id),
                          multiple = TRUE, max_items = NULL,
                          placeholder = "Type gene symbol, CD marker, or protein name") {
    genes <- parse_gene_list(genes)
    render_js <- paste0(
        "{",
        "option: function(item, escape) {",
        "if (!item.value) return '<div class=\"option selectize-dropdown-emptyoptionlabel\"></div>';",
        "var label = escape(item.label || item.value || '');",
        "var aliases = item.aliases ? ' <span class=\"studio-gene-alias\">— ' + escape(item.aliases) + '</span>' : '';",
        "return '<div class=\"option\">' + label + aliases + '</div>';",
        "},",
        "item: function(item, escape) {",
        "return '<div class=\"item\">' + escape(item.label || item.value || '') + '</div>';",
        "}",
        "}"
    )
    opts <- list(
        create = TRUE, persist = FALSE,
        splitOn = I("/[,;\\t\\n\\r]+/"),
        searchField = list("label", "aliases"),
        render = I(render_js),
        placeholder = placeholder
    )
    if (!is.null(max_items)) opts$maxItems <- as.integer(max_items)
    widget <- guided_selectize(id, label, choices = if (multiple) genes else c("", genes),
                               selected = if (multiple) genes else if (length(genes)) genes[[1L]] else "",
                               multiple = multiple, parameter = parameter, options = opts)
    htmltools::tagQuery(widget)$find(paste0("#", id))$addAttrs("data-studio-gene-selector" = "true")$allTags()
}

initialize_gene_selector <- function(project, input, session, id, settings_field = NULL,
                                     selected_fn = NULL, choices_fn = NULL) {
    observeEvent(input[[paste0(id, "_ready")]], {
        loaded <- req(project())
        selected <- if (is.function(selected_fn)) selected_fn(loaded) else {
            if (!is.null(settings_field)) loaded[[settings_field]][[id]]
        }
        selected <- parse_gene_list(selected)
        base_choices <- if (is.function(choices_fn)) choices_fn(loaded) else rownames(loaded$sample$counts)
        updateSelectizeInput(session, id, choices = gene_selector_choices(base_choices, selected),
                             selected = if (length(selected)) selected else character(), server = TRUE)
    })
}

studio_alert <- function(type = "info", title = NULL, ..., actions = NULL) {
    cls <- paste("alert", paste0("alert-", type), "studio-alert")
    tags$div(class = cls, role = if (type %in% c("danger", "warning")) "alert" else "status",
             if (!is.null(title)) tags$strong(class = "studio-alert-title", title),
             tags$div(class = "studio-alert-body", ...),
             if (!is.null(actions)) tags$div(class = "actions studio-alert-actions", actions))
}

studio_next_step <- function(label, ...) {
    tags$div(class = "studio-next-step",
             tags$span(class = "studio-next-label", studio_icon("arrow-right"), tags$strong("Next step: "), label),
             tags$div(class = "actions", ...))
}

studio_split <- function(controls, canvas) {
    tags$div(class = "studio-split",
        tags$section(class = "studio-parameters", "aria-label" = "Parameters",
                     tags$h2("Parameters"), controls),
        tags$section(class = "studio-results", "aria-label" = "Results", canvas)
    )
}

studio_canvas_empty <- function(icon, title, description, actions = NULL) {
    tags$div(class = "studio-canvas-empty", tags$span(class = "studio-feature-icon", studio_icon(icon)),
             tags$h2(title), tags$p(description),
             if (!is.null(actions)) tags$div(class = "actions", actions))
}

embedding_controls <- function(ns, categorical, labels = TRUE) {
    tags$details(class = "studio-plot-settings",
        tags$summary("Figure appearance"),
        tags$div(class = "actions query-controls",
            guided_numeric(ns("point_size"), "Point size", NA_real_, min = .01, max = 10, step = .05),
            conditionalPanel(categorical, ns = ns,
                tags$div(class = "actions query-controls",
                    guided_select(ns("embedding_palette"), "Group colors", c("Okabe-Ito", "Viridis")),
                    guided_checkbox(ns("embedding_labels"), "Show group labels", labels))),
            conditionalPanel(paste0("!(", categorical, ")"), ns = ns,
                expression_palette_input(ns("expression_palette")))))
}

expression_palette_input <- function(id) {
    guided_select(id, "Expression colors", c("Viridis", "Cividis", "Inferno"), parameter = "expression_palette")
}

expression_colors <- function(value, n = 8L) {
    grDevices::hcl.colors(n, if ((value %||% "") %in% c("Viridis", "Cividis", "Inferno")) value else "Viridis")
}

embedding_point_size <- function(value) {
    if (is.null(value) || !is.finite(value)) return(NULL)
    validate(need(value >= .01 && value <= 10, "Choose a point size between 0.01 and 10."))
    value
}

embedding_colors <- function(value, n) {
    if (!identical(value, "Viridis") && n <= 8L) return(grDevices::palette.colors(n, "Okabe-Ito"))
    grDevices::hcl.colors(n, "Viridis")
}

studio_table <- function(data, digits = 4L, rownames = FALSE, selection = "none", filter = "top") {
    data <- as.data.frame(data, check.names = FALSE)
    widget <- DT::datatable(data, rownames = rownames, selection = selection, filter = filter,
                           class = "compact stripe hover",
                           options = list(order = list(), pageLength = 10L, autoWidth = FALSE, scrollX = TRUE,
                                          language = list(emptyTable = "No rows to display")))
    decimals <- names(data)[vapply(data, function(column) {
        is.numeric(column) && any(is.finite(column) & column != trunc(column))
    }, logical(1L))]
    if (length(decimals)) widget <- DT::formatSignif(widget, decimals, digits = digits)
    widget
}

studio_figure <- function(ns, id, label, explanation, height = 400, downloads = NULL, edit = FALSE) {
    tags$figure(class = "studio-figure", "aria-label" = label,
        tags$figcaption(class = "studio-figure-toolbar",
            tags$strong(label),
            tags$details(tags$summary("How is this calculated?"), tags$p(explanation)),
            if (edit) tags$button(type = "button", class = "btn btn-sm", "data-studio-action" = ns("edit_r"), "Edit as R"),
            if (length(downloads)) tags$details(class = "studio-figure-downloads",
                tags$summary("Export figure"),
                tags$div(class = "actions query-controls",
                    guided_numeric(ns(paste0(id, "_width")), "Width (in)", NA_real_, min = 1, max = 50,
                                   step = .5, parameter = "export_width"),
                    guided_numeric(ns(paste0(id, "_height")), "Height (in)", NA_real_, min = 1, max = 50,
                                   step = .5, parameter = "export_height"),
                    guided_numeric(ns(paste0(id, "_dpi")), "PNG DPI", 300, min = 72, max = 600,
                                   step = 25, parameter = "export_dpi")),
                tags$div(class = "actions", downloads))
        ),
        plotOutput(ns(id), height = height)
    )
}

export_plot_size <- function(input, id, defaults = c(width = 10, height = 7)) {
    overrides <- vapply(names(defaults), function(dimension) {
        input[[paste(id, dimension, sep = "_")]] %||% NA_real_
    }, numeric(1L))
    changed <- !is.na(overrides)
    validate(need(all(overrides[changed] >= 1 & overrides[changed] <= 50),
                  "Enter a figure size from 1 to 50 inches, or leave it empty for automatic sizing."))
    defaults[changed] <- overrides[changed]
    dpi_val <- suppressWarnings(as.numeric(input[[paste0(id, "_dpi")]] %||% 300))
    if (!is.finite(dpi_val) || dpi_val < 72 || dpi_val > 600) dpi_val <- 300
    c(defaults, dpi = dpi_val)
}

bind_figure_exports <- function(input, output, id, file, plot, defaults = function() c(width = 10, height = 7),
                                ids = c(png = "png", pdf = "pdf", svg = "svg")) {
    for (extension in names(ids)) {
        output[[ids[[extension]]]] <- ggplot_download(file, extension, plot,
            function() export_plot_size(input, id, defaults()))
    }
}

figure_exports <- function(ns, ids = c(PNG = "png", PDF = "pdf", SVG = "svg")) {
    lapply(names(ids), function(format) downloadButton(ns(ids[[format]]), format, class = "btn-sm"))
}

ggplot_download <- function(name, extension, plot, size = function() c(width = 10, height = 7)) {
    device <- if (extension == "svg") grDevices::svg else extension
    downloadHandler(paste0(name, ".", extension), function(file) {
        dimensions <- size()
        dpi_val <- if ("dpi" %in% names(dimensions) && is.finite(dimensions[["dpi"]])) dimensions[["dpi"]] else 300
        ggplot2::ggsave(file, plot(), device = device, width = dimensions[["width"]],
                        height = dimensions[["height"]], dpi = dpi_val, limitsize = FALSE)
    })
}

gene_selector_feedback <- function(project, input, output, session,
                                   id = "genes", feedback_id = "gene_feedback",
                                   fix_id = "fix_gene_case", choices_fn = NULL) {
    genes <- reactive({
        loaded <- req(project())
        if (is.function(choices_fn)) choices_fn(loaded) else rownames(loaded$sample$counts)
    })
    missing_symbols <- reactive({
        setdiff(parse_gene_list(input[[id]]), genes())
    })
    resolved_missing <- reactive({
        missing <- missing_symbols()
        if (!length(missing)) return(NULL)
        scRNAStudio::resolve_gene_aliases(missing, genes())
    })
    corrections <- reactive({
        res <- resolved_missing()
        if (is.null(res) || !nrow(res)) return(character())
        ok <- !is.na(res$match) & nzchar(res$match) & res$kind %in% c("case", "alias")
        if (!any(ok)) return(character())
        stats::setNames(res$match[ok], res$query[ok])
    })
    ambiguous_hints <- reactive({
        res <- resolved_missing()
        if (is.null(res) || !nrow(res)) return(character())
        amb <- which(res$kind == "ambiguous")
        if (!length(amb)) return(character())
        vapply(amb, function(i) {
            paste0(res$query[[i]], " → ", paste(utils::head(res$candidates[[i]], 5L), collapse = " / "))
        }, character(1L))
    })
    output[[feedback_id]] <- renderUI({
        missing <- missing_symbols()
        if (!length(missing)) return(NULL)
        fixes <- corrections()
        amb <- ambiguous_hints()
        tagList(
            tags$p(class = "gene-feedback",
                paste("Unavailable symbols:", paste(missing, collapse = ", "))),
            if (length(fixes)) tagList(
                tags$p(class = "gene-feedback",
                    paste(paste(names(fixes), fixes, sep = " → "), collapse = " · ")),
                actionButton(session$ns(fix_id), "Use matching gene symbols", class = "btn-sm")),
            if (length(amb)) tags$p(class = "gene-feedback",
                paste("Possible matches:", paste(amb, collapse = " · ")))
        )
    })
    observeEvent(input[[fix_id]], {
        fixes <- corrections()
        values <- parse_gene_list(input[[id]])
        replace <- values %in% names(fixes)
        values[replace] <- unname(fixes[values[replace]])
        values <- unique(values)
        updateSelectizeInput(session, id, choices = gene_selector_choices(genes(), values),
                             selected = values, server = TRUE)
    })
}
