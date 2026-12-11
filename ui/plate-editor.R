recommended_metadata_fields <- function() {
    list(
        "Subject / Donor" = list(
            list(name = "subject_id", hint = "Donor or animal ID (e.g. S01, M01)", suggestions = character()),
            list(name = "age", hint = "Age with unit or number (e.g. 8w, 45)", suggestions = character()),
            list(name = "sex", hint = "Biological sex (e.g. F, M)", suggestions = c("F", "M", "Unknown")),
            list(name = "genotype", hint = "Strain or genotype (e.g. WT, KO)", suggestions = c("WT", "Het", "KO")),
            list(name = "disease_status", hint = "Healthy, Case, Control, etc.", suggestions = c("Healthy", "Control", "Disease")),
            list(name = "cohort", hint = "Study cohort or litter ID", suggestions = character())
        ),
        "Sample & Tissue" = list(
            list(name = "tissue", hint = "Tissue or organ (e.g. Blood, Spleen)", suggestions = character()),
            list(name = "anatomical_region", hint = "Sub-region or compartment", suggestions = character()),
            list(name = "sort_gate", hint = "FACS sort gate (e.g. CD4+ live)", suggestions = character()),
            list(name = "developmental_stage", hint = "Stage (e.g. Adult, E14.5)", suggestions = character())
        ),
        "Experimental Design" = list(
            list(name = "condition", hint = "Experimental arm (e.g. Baseline, Treated)", suggestions = c("Control", "Treated", "Baseline")),
            list(name = "treatment", hint = "Drug, stimulus, or perturbation", suggestions = character()),
            list(name = "dose", hint = "Concentration or dose level", suggestions = character()),
            list(name = "timepoint", hint = "Collection time (e.g. 0h, 6h, 24h)", suggestions = c("0h", "6h", "24h", "7d")),
            list(name = "replicate", hint = "Biological or technical replicate ID", suggestions = c("Rep1", "Rep2", "Rep3"))
        ),
        "Well Role & QC Flags" = list(
            list(name = "well_type", hint = "Role of well/cell for 1-click QC exclusion",
                 suggestions = c("Sample", "Empty", "Blank", "Negative control", "Positive control", "Multi-cell / Bulk", "Doublet")),
            list(name = "qc_exclude", hint = "TRUE to flag for exclusion in QC", suggestions = c("TRUE", "FALSE")),
            list(name = "exclusion_reason", hint = "Reason a well was flagged", suggestions = c("Empty well", "No cell sorted", "Doublet", "Low RNA"))
        ),
        "Technical & Batch" = list(
            list(name = "plate_id", hint = "Plate identifier if not already set", suggestions = character()),
            list(name = "batch", hint = "Processing batch or prep date", suggestions = character()),
            list(name = "operator", hint = "Person who sorted or prepped", suggestions = character()),
            list(name = "chemistry", hint = "Protocol (e.g. 10x v3, Smart-seq2)", suggestions = c("10x v3", "10x v4", "Smart-seq2", "SORT-seq")),
            list(name = "sequencing_lane", hint = "Sequencing run or lane ID", suggestions = character()),
            list(name = "viability_pct", hint = "Pre-load viability %", suggestions = character()),
            list(name = "notes", hint = "Free-text observation", suggestions = character())
        )
    )
}

plate_well_suggestions <- function(field) {
    for (group in recommended_metadata_fields()) {
        for (item in group) {
            if (identical(item$name, field)) return(item$suggestions)
        }
    }
    character()
}

plate_positions <- function(wells, row, column, plate = "") {
    if (!all(c(row, column) %in% names(wells)) || identical(row, column) ||
        (nzchar(plate) && !plate %in% names(wells))) return(NULL)
    grid <- data.frame(
        cell = wells$well, row = trimws(as.character(wells[[row]])),
        column = trimws(as.character(wells[[column]])),
        plate = if (nzchar(plate)) trimws(as.character(wells[[plate]])) else "All cells"
    )
    grid <- grid[stats::complete.cases(grid) & nzchar(grid$row) & nzchar(grid$column), , drop = FALSE]
    grid$plate[!nzchar(grid$plate)] <- "Unassigned"
    grid
}

resolve_well_token <- function(token, rows, columns) {
    token <- trimws(token)
    if (!nzchar(token)) return(NULL)
    m <- regexec("^([[:alpha:]]+)[-_: ]*([[:digit:]]+)$", token)
    parts <- regmatches(token, m)[[1L]]
    if (length(parts) != 3L) return(NULL)
    row_tok <- parts[[2L]]
    col_tok <- parts[[3L]]
    r_idx <- match(toupper(row_tok), toupper(rows))
    if (is.na(r_idx)) return(NULL)
    c_idx <- match(col_tok, columns)
    if (is.na(c_idx)) {
        num_tok <- suppressWarnings(as.integer(col_tok))
        num_cols <- suppressWarnings(as.integer(columns))
        if (is.finite(num_tok)) {
            hits <- which(!is.na(num_cols) & num_cols == num_tok)
            if (length(hits) == 1L) c_idx <- hits[[1L]]
        }
    }
    if (is.na(c_idx)) return(NULL)
    c(row = r_idx, col = c_idx)
}

parse_plate_selection <- function(text, rows, columns, cells_by_pos, mode = "linear", existing_values = NULL) {
    tokens <- unlist(strsplit(trimws(text %||% ""), "[,;[:space:]]+"), use.names = FALSE)
    tokens <- tokens[nzchar(tokens)]
    n_cols <- length(columns)
    pos_indices <- integer()
    invalid <- character()
    if (!length(tokens) || !length(rows) || !n_cols) {
        return(list(positions = character(), invalid = character(), empty_wells = 0L, already_assigned = 0L))
    }
    for (tok in tokens) {
        if (grepl("(:|\\.\\.)", tok)) {
            bounds <- strsplit(tok, "(:|\\.\\.)", perl = TRUE)[[1L]]
            if (length(bounds) != 2L) {
                invalid <- c(invalid, tok)
                next
            }
            start <- resolve_well_token(bounds[[1L]], rows, columns)
            end <- resolve_well_token(bounds[[2L]], rows, columns)
            if (is.null(start) || is.null(end)) {
                invalid <- c(invalid, tok)
                next
            }
            if (identical(mode, "rect")) {
                r_seq <- seq.int(min(start[["row"]], end[["row"]]), max(start[["row"]], end[["row"]]))
                c_seq <- seq.int(min(start[["col"]], end[["col"]]), max(start[["col"]], end[["col"]]))
                grid_idx <- as.integer(outer(r_seq, c_seq, function(r, c) (r - 1L) * n_cols + c))
                pos_indices <- c(pos_indices, grid_idx)
            } else {
                p1 <- (start[["row"]] - 1L) * n_cols + start[["col"]]
                p2 <- (end[["row"]] - 1L) * n_cols + end[["col"]]
                pos_indices <- c(pos_indices, seq.int(min(p1, p2), max(p1, p2)))
            }
        } else {
            pt <- resolve_well_token(tok, rows, columns)
            if (is.null(pt)) {
                invalid <- c(invalid, tok)
            } else {
                pos_indices <- c(pos_indices, (pt[["row"]] - 1L) * n_cols + pt[["col"]])
            }
        }
    }
    pos_indices <- unique(pos_indices)
    pos_keys <- as.character(pos_indices)
    valid_mask <- pos_keys %in% names(cells_by_pos)
    matched <- pos_keys[valid_mask]
    empty_count <- sum(!valid_mask)
    assigned_count <- if (!is.null(existing_values) && length(matched)) {
        sum(vapply(matched, function(k) isTRUE(existing_values[[k]]), logical(1L)))
    } else 0L
    list(positions = matched, invalid = invalid, empty_wells = empty_count, already_assigned = assigned_count)
}

matching_plate_positions <- function(values_by_pos, selected_positions) {
    selected <- as.character(selected_positions %||% character())
    selected <- selected[selected %in% names(values_by_pos)]
    if (!length(selected)) return(character())
    vals <- unname(as.character(values_by_pos[selected]))
    non_empty <- unique(vals[!is.na(vals) & nzchar(vals)])
    all_vals <- as.character(values_by_pos)
    if (!length(non_empty)) {
        names(values_by_pos)[is.na(all_vals) | !nzchar(all_vals)]
    } else {
        names(values_by_pos)[!is.na(all_vals) & all_vals %in% non_empty]
    }
}

summarize_selection_field_values <- function(wells, cells, fields) {
    fields <- as.character(fields %||% character())
    out <- stats::setNames(vector("list", length(fields)), fields)
    cells <- unique(as.character(cells %||% character()))
    if (!length(fields) || !length(cells) || is.null(wells) || !"well" %in% names(wells)) {
        return(out)
    }
    idx <- match(cells, wells$well)
    idx <- idx[!is.na(idx)]
    if (!length(idx)) return(out)
    for (col in fields) {
        if (!col %in% names(wells)) {
            out[[col]] <- list(state = "empty", value = "")
            next
        }
        raw <- trimws(as.character(wells[[col]][idx]))
        raw[is.na(raw)] <- ""
        uniq <- unique(raw)
        if (all(!nzchar(uniq))) {
            out[[col]] <- list(state = "empty", value = "")
        } else if (length(uniq) == 1L) {
            out[[col]] <- list(state = "uniform", value = uniq[[1L]])
        } else {
            out[[col]] <- list(state = "mixed", value = "")
        }
    }
    out
}

plate_palette_colors <- function(n) {
    base <- c("#4477AA", "#EE6677", "#228833", "#CCBB44", "#66CCEE", "#AA3377", "#BBBBBB",
              "#E69F00", "#56B4E9", "#009E73", "#0072B2", "#D55E00", "#CC79A7")
    if (n <= length(base)) return(base[seq_len(n)])
    grDevices::hcl.colors(n, "Dark 3")
}

plate_is_dark_hex <- function(hex) {
    rgb <- grDevices::col2rgb(hex)
    lum <- (0.299 * rgb[1L, ] + 0.587 * rgb[2L, ] + 0.114 * rgb[3L, ]) / 255
    lum < 0.54
}

plate_numeric_colors <- function(values) {
    finite <- values[is.finite(values)]
    if (!length(finite)) return(list(colors = rep(NA_character_, length(values)), min = NA, median = NA, max = NA))
    rng <- range(finite)
    ramp <- grDevices::colorRamp(grDevices::hcl.colors(64L, "Viridis"))
    scaled <- if (rng[2L] > rng[1L]) (values - rng[1L]) / (rng[2L] - rng[1L]) else rep(0.5, length(values))
    out <- rep(NA_character_, length(values))
    ok <- is.finite(scaled)
    if (any(ok)) {
        rgb_mat <- ramp(pmin(1, pmax(0, scaled[ok])))
        out[ok] <- grDevices::rgb(rgb_mat[, 1L], rgb_mat[, 2L], rgb_mat[, 3L], maxColorValue = 255)
    }
    list(colors = out, min = rng[1L], median = stats::median(finite), max = rng[2L])
}

plate_editor_ui <- function(ns, sample) {
    columns <- metadata_choices(sample)
    preferred <- function(options) {
        matches <- match(options, tolower(columns))
        matches <- matches[!is.na(matches)]
        if (length(matches)) unname(columns[matches[1L]]) else ""
    }
    row_sel <- preferred(c("well_row", "row"))
    col_sel <- preferred(c("well_column", "well_col", "column", "col"))
    plate_sel <- preferred(c("plate_id", "plate", "sample"))
    has_coords <- nzchar(row_sel) && nzchar(col_sel)

    tagList(
        tags$div(class = "studio-plate-designer",
            tags$div(class = "studio-plate-header",
                tags$div(
                    tags$h2(if (has_coords) "Plate & Well Assignment" else "Sample & Cell Metadata"),
                    tags$p(class = "studio-muted", if (has_coords) {
                        "Select wells on the plate, enter ranges (e.g. A1:A12, H13:P20), or upload a CSV to assign subject, tissue, condition, and well-role annotations together."
                    } else {
                        "Select entire samples (e.g. 10x libraries) or specific cells below, or upload a sample-sheet CSV to assign donor, condition, tissue, and batch metadata together."
                    })
                ),
                tags$div(class = "actions",
                    downloadButton(ns("plate_template_csv"),
                                   if (has_coords) "Download plate template CSV" else "Download sample-sheet CSV",
                                   class = "btn-sm"),
                    shinyFiles::shinyFilesButton(ns("plate_upload_csv"), "Upload metadata CSV/TSV",
                                                 "Select a metadata CSV or TSV", multiple = FALSE, class = "btn-sm")
                )
            ),
            tags$details(class = "studio-plate-coords",
                tags$summary(if (has_coords) "Plate coordinate columns" else "Plate coordinates (optional — for 96/384-well protocols)"),
                tags$p(class = "studio-muted",
                    "Labels like A1 from barcode-to-well mapping populate Well row and Well column automatically."),
                tags$div(class = "actions query-controls",
                    guided_select(ns("editor_row"), "Well row", columns, selected = row_sel, parameter = "plate_row"),
                    guided_select(ns("editor_column"), "Well column", columns, selected = col_sel, parameter = "plate_column"),
                    guided_select(ns("editor_plate"), "Plate identifier", columns, selected = plate_sel, parameter = "plate_group"),
                    uiOutput(ns("plate_picker"))
                )
            ),
            uiOutput(ns("plate_workspace"))
        )
    )
}

plate_editor_server <- function(input, output, session, project, update_metadata,
                                qc = reactiveVal(), roots = c(Workspace = getwd()),
                                plate_profiles = reactiveVal(list()),
                                load_seq = reactiveVal(0L)) {
    ns <- session$ns
    active_fields <- reactiveVal(c("subject_id", "condition", "well_type"))
    sample_profiles <- reactiveVal(list())
    redo_stack <- reactiveVal(list())
    pending_profile_values <- reactiveVal(NULL)
    renaming_profile <- reactiveVal(NULL)
    selection_prefill <- reactiveVal(list())
    last_range_selection <- reactiveVal(NULL)
    registered_pills <- character()
    registered_profiles <- character()
    last_dataset_key <- NULL
    last_load_seq <- NULL
    last_hist_sig <- NULL
    last_color_choices <- NULL
    last_autofilled <- character()
    had_range_text <- FALSE
    field_list_id <- "plate_field_names"

    set_profiles <- function(profiles) {
        sample_profiles(profiles)
        plate_profiles(profiles)
    }

    shinyFiles::shinyFileChoose(input, "plate_upload_csv", session = session, roots = roots,
                                filetypes = c("csv", "tsv", "txt"))
    observeEvent(input$plate_upload_csv, {
        path <- shinyFiles::parseFilePaths(roots, input$plate_upload_csv)$datapath
        req(length(path) == 1L)
        update_metadata(function(sample) scRNAStudio::attach_count_metadata(sample, path), "Metadata import")
    })

    observeEvent(project(), {
        loaded <- project()
        sample <- loaded$sample
        wells <- sample$wells
        reserved <- c("well", "barcode", "sample", "well_row", "well_column", "plate_well")
        existing <- setdiff(names(wells), reserved)
        dataset_key <- list(name = sample$name, n = nrow(wells))
        cur_seq <- load_seq()
        seq_changed <- !identical(cur_seq, last_load_seq)
        key_changed <- !identical(dataset_key, last_dataset_key)
        hist <- sample$metadata_history
        hist_sig <- list(
            n = if (is.null(hist)) 0L else nrow(hist),
            last_time = if (!is.null(hist) && nrow(hist)) utils::tail(hist$time, 1L) else "",
            last_source = if (!is.null(hist) && nrow(hist)) utils::tail(hist$source, 1L) else ""
        )
        if (!seq_changed && !key_changed) {
            plate_extra <- if (scRNAStudio::is_plate_dataset(sample)) "well_type" else character()
            defaults <- unique(c(existing, isolate(active_fields()), plate_extra))
            if (!identical(hist_sig, last_hist_sig)) {
                if (hist_sig$n > (last_hist_sig$n %||% 0L) && !identical(hist_sig$last_source, "Redo")) {
                    redo_stack(list())
                }
                last_hist_sig <<- hist_sig
            }
        } else {
            last_dataset_key <<- dataset_key
            last_load_seq <<- cur_seq
            last_hist_sig <<- hist_sig
            redo_stack(list())
            pending_profile_values(NULL)
            renaming_profile(NULL)
            selection_prefill(list())
            last_range_selection(NULL)
            last_autofilled <<- character()
            had_range_text <<- FALSE
            initial_profiles <- if (is.list(loaded$plate_profiles)) loaded$plate_profiles else list()
            set_profiles(initial_profiles)
            default_set <- if (scRNAStudio::is_plate_dataset(sample)) {
                c("subject_id", "condition", "well_type")
            } else {
                c("subject_id", "condition", "tissue")
            }
            defaults <- unique(c(existing, default_set))
        }
        active_fields(utils::head(defaults, 16L))
    }, priority = 80)

    positions <- reactive({
        req(project())
        row_col <- input$editor_row %||% ""
        col_col <- input$editor_column %||% ""
        if (!nzchar(row_col) || !nzchar(col_col)) return(NULL)
        if (identical(row_col, col_col)) return(NULL)
        plate_positions(project()$sample$wells, row_col, col_col, input$editor_plate %||% "")
    })

    output$plate_picker <- renderUI({
        grid <- positions()
        if (is.null(grid) || !nrow(grid)) return(NULL)
        plates <- sort(unique(grid$plate))
        current <- isolate(input$editor_visible_plate)
        selected <- if (!is.null(current) && current %in% plates) current else plates[[1L]]
        selectInput(ns("editor_visible_plate"), "Plate to display", plates, selected = selected)
    })

    visible <- reactive({
        grid <- positions()
        req(!is.null(grid), nrow(grid) > 0L)
        plates <- sort(unique(grid$plate))
        plate <- input$editor_visible_plate %||% plates[[1L]]
        if (!plate %in% plates) plate <- plates[[1L]]
        grid <- grid[grid$plate == plate, , drop = FALSE]
        req(nrow(grid))
        grid
    })

    map <- reactive({
        grid <- visible()
        rows <- sort(unique(grid$row))
        columns <- sort(unique(grid$column))
        numeric_columns <- suppressWarnings(as.numeric(columns))
        if (all(is.finite(numeric_columns))) columns <- columns[order(numeric_columns)]
        validate(need(length(rows) * length(columns) <= 4096,
                      "This grid has more than 4,096 positions. Choose plate and coordinate columns with fewer values."))
        index <- (match(grid$row, rows) - 1L) * length(columns) + match(grid$column, columns)
        list(rows = rows, columns = columns, cells = split(grid$cell, index),
             plate = grid$plate[[1L]], plates = sort(unique(positions()$plate)),
             key = basename(tempfile("plate-")))
    })

    plate_qc_metrics <- reactive({
        sample <- req(project())$sample
        col <- input$plate_color_by %||% "__completeness__"
        if (!startsWith(col, "__qc_")) return(NULL)
        q <- qc()
        if (identical(col, "__qc_retained__") && !is.null(q)) {
            scRNAStudio::evaluate_qc(sample, q)
        } else {
            scRNAStudio::qc_metrics(sample)
        }
    })

    plate_grid_signature <- reactive({
        grid <- positions()
        if (is.null(grid) || !nrow(grid)) return(list(has_grid = FALSE, plates = character()))
        list(has_grid = TRUE, plates = sort(unique(grid$plate)))
    })

    plate_color_choices <- reactive({
        sample <- req(project())$sample
        wells <- sample$wells
        reserved <- c("well", "barcode", "well_row", "well_column", "plate_well")
        user_cols <- setdiff(names(wells), reserved)
        c(
            "Assignment completeness" = "__completeness__",
            stats::setNames(user_cols, user_cols),
            "QC: Detected genes" = "__qc_genes__",
            "QC: Total counts" = "__qc_counts__",
            "QC: Mitochondrial %" = "__qc_mito__",
            if (!is.null(qc())) c("QC: Retained vs. Excluded" = "__qc_retained__")
        )
    })

    observe({
        sig <- plate_grid_signature()
        if (!isTRUE(sig$has_grid)) return()
        choices <- plate_color_choices()
        if (identical(choices, last_color_choices)) return()
        last_color_choices <<- choices
        user_cols <- setdiff(names(isolate(project())$sample$wells),
                             c("well", "barcode", "well_row", "well_column", "plate_well"))
        default_color <- if (length(setdiff(user_cols, "sample"))) setdiff(user_cols, "sample")[[1L]] else "__completeness__"
        cur <- isolate(input$plate_color_by)
        selected <- if (!is.null(cur) && cur %in% unname(choices)) cur else default_color
        updateSelectInput(session, "plate_color_by", choices = choices, selected = selected)
    })

    output$plate_pills_ui <- renderUI({
        sig <- plate_grid_signature()
        req(isTRUE(sig$has_grid), length(sig$plates) > 1L)
        current_plate <- input$editor_visible_plate %||% sig$plates[[1L]]
        if (!current_plate %in% sig$plates) current_plate <- sig$plates[[1L]]
        tags$div(class = "studio-plate-pills",
            tags$span(class = "studio-muted", "Plates:"),
            lapply(sig$plates, function(p_name) {
                actionButton(ns(paste0("plate_pill_", studio_dom_id(p_name))), p_name,
                             class = if (identical(p_name, current_plate)) "btn-sm btn-primary" else "btn-sm btn-outline-secondary",
                             `data-plate-pill` = p_name)
            })
        )
    })

    output$undo_ui <- renderUI({
        hist <- req(project())$sample$metadata_history
        stack <- redo_stack()
        has_undo <- !is.null(hist) && nrow(hist) > 0L
        has_redo <- length(stack) > 0L
        if (!has_undo && !has_redo) return(NULL)
        tagList(
            if (has_undo) actionButton(ns("undo_metadata"), "Undo last assignment",
                                       icon = studio_icon("rotate-left"),
                                       class = "btn-sm btn-outline-secondary"),
            if (has_redo) actionButton(ns("redo_metadata"), "Redo",
                                       icon = studio_icon("rotate-right"),
                                       class = "btn-sm btn-outline-secondary")
        )
    })

    output$plate_workspace <- renderUI({
        sig <- plate_grid_signature()
        if (!isTRUE(sig$has_grid)) {
            return(uiOutput(ns("non_plate_assign_panel")))
        }
        color_choices <- isolate(plate_color_choices())
        user_cols <- setdiff(names(isolate(project())$sample$wells),
                             c("well", "barcode", "well_row", "well_column", "plate_well"))
        default_color <- if (length(setdiff(user_cols, "sample"))) setdiff(user_cols, "sample")[[1L]] else "__completeness__"
        selected_color <- isolate(input$plate_color_by)
        if (is.null(selected_color) || !selected_color %in% unname(color_choices)) selected_color <- default_color
        last_color_choices <<- color_choices
        plates <- sig$plates

        tagList(
            uiOutput(ns("plate_pills_ui")),
            tags$div(class = "studio-plate-toolbar",
                tags$div(class = "studio-plate-toolbar-group",
                    guided_select(ns("plate_color_by"), "Color plate by", color_choices,
                                  selected = selected_color, parameter = "plate_color_by"),
                    checkboxInput(ns("plate_show_values"), "Show values inside wells",
                                  value = isTRUE(isolate(input$plate_show_values))),
                    if (length(plates) > 1L) guided_checkbox(ns("plate_apply_all"),
                        "Apply same coordinates to all plates",
                        value = isTRUE(isolate(input$plate_apply_all)))
                ),
                tags$div(class = "studio-plate-range-box",
                    guided_text(ns("plate_range"), "Select wells or ranges",
                                placeholder = "e.g. A1, B4, A1:A12, H13:P20", parameter = "plate_range"),
                    tags$div(class = "actions query-controls",
                        guided_select(ns("plate_range_mode"), "Range mode",
                            c("Linear plate order (row-by-row)" = "linear",
                              "Rectangular block" = "rect"),
                            selected = isolate(input$plate_range_mode) %||% "linear",
                            parameter = "plate_range_mode"),
                        actionButton(ns("preview_range"), "Select on plate", class = "btn-sm btn-outline-primary",
                                     title = "Re-apply range selection (the plate updates automatically as you type)")
                    ),
                    uiOutput(ns("range_feedback"))
                )
            ),
            tags$div(class = "studio-plate-quickbar",
                tags$span(class = "studio-selection-badge",
                    tags$strong(class = "studio-plate-sel-count", "0"), " wells selected"),
                actionButton(ns("sel_all"), "Select all", class = "btn-sm"),
                actionButton(ns("sel_unassigned"), "Select unassigned", class = "btn-sm"),
                actionButton(ns("sel_matching"), "Select matching current value", class = "btn-sm",
                             title = "Select all wells sharing the active value of the currently selected well(s)"),
                actionButton(ns("sel_invert"), "Invert", class = "btn-sm"),
                actionButton(ns("sel_clear"), "Clear selection", class = "btn-sm"),
                uiOutput(ns("undo_ui"), inline = TRUE)
            ),
            tags$div(class = "studio-plate-split",
                tags$div(class = "studio-plate-map-col",
                    uiOutput(ns("plate_legend")),
                    uiOutput(ns("plate_grid"))
                ),
                tags$div(class = "studio-plate-editor-col",
                    uiOutput(ns("multi_editor_ui"))
                )
            )
        )
    })

    # Plate pill clicks
    observe({
        grid <- positions()
        req(!is.null(grid), nrow(grid) > 0L)
        plates <- sort(unique(grid$plate))
        fresh <- setdiff(plates, registered_pills)
        if (!length(fresh)) return()
        registered_pills <<- c(registered_pills, fresh)
        lapply(fresh, function(p_name) {
            btn_id <- paste0("plate_pill_", studio_dom_id(p_name))
            observeEvent(input[[btn_id]], {
                updateSelectInput(session, "editor_visible_plate", selected = p_name)
            }, ignoreInit = TRUE)
        })
    })

    # Non-plate fallback assignment UI
    non_plate_sample_summary <- reactive({
        wells <- req(project())$sample$wells
        samples <- sort(unique(as.character(wells$sample %||% "Sample")))
        user_cols <- setdiff(names(wells), c("well", "barcode", "sample", "well_row", "well_column", "plate_well"))
        rows <- lapply(samples, function(s) {
            sub <- wells[as.character(wells$sample) == s, , drop = FALSE]
            n_cells <- nrow(sub)
            filled <- if (length(user_cols)) {
                mean(vapply(user_cols, function(col) {
                    vals <- trimws(as.character(sub[[col]]))
                    mean(!is.na(vals) & nzchar(vals))
                }, numeric(1L)))
            } else 0
            summary_vals <- if (length(user_cols)) {
                parts <- vapply(utils::head(user_cols, 4L), function(col) {
                    u <- unique(trimws(as.character(sub[[col]])))
                    u <- u[!is.na(u) & nzchar(u)]
                    if (!length(u)) "" else if (length(u) == 1L) paste0(col, "=", u) else paste0(col, "=", length(u), " values")
                }, character(1L))
                paste(parts[nzchar(parts)], collapse = " · ")
            } else "No metadata assigned yet"
            if (!nzchar(summary_vals)) summary_vals <- "No metadata assigned yet"
            data.frame(
                Sample = s,
                Cells = n_cells,
                Metadata = summary_vals,
                Completeness = paste0(round(100 * filled), "%"),
                stringsAsFactors = FALSE
            )
        })
        do.call(rbind, rows)
    })
    output$non_plate_sample_table <- DT::renderDT({
        studio_table(non_plate_sample_summary())
    })
    observeEvent(input$non_plate_select_all, {
        wells <- req(project())$sample$wells
        samples <- sort(unique(as.character(wells$sample %||% "Sample")))
        updateSelectizeInput(session, "non_plate_samples", selected = samples)
    })
    observeEvent(input$non_plate_clear_sel, {
        updateSelectizeInput(session, "non_plate_samples", selected = character())
        updateSelectizeInput(session, "non_plate_cells", selected = character())
    })
    output$non_plate_assign_panel <- renderUI({
        loaded <- req(project())
        sample <- loaded$sample
        samples <- sort(unique(as.character(sample$wells$sample)))
        cell_widget <- guided_selectize(
            ns("non_plate_cells"), "Or select specific cells",
            choices = character(), multiple = TRUE, parameter = "metadata_wells",
            options = list(placeholder = "Search cell IDs")
        )
        cell_widget <- htmltools::tagQuery(cell_widget)$find(paste0("#", ns("non_plate_cells")))$addAttrs("data-studio-server-selectize" = "true")$allTags()
        tagList(
            tags$div(class = "studio-plate-split",
                tags$div(class = "studio-plate-map-col",
                    tags$h3(class = "h6 mb-2", "Loaded samples"),
                    tags$div(class = "studio-plate-quickbar mb-2",
                        tags$span(class = "studio-selection-badge",
                            tags$strong(class = "studio-plate-sel-count", "0"), " cells selected"),
                        actionButton(ns("non_plate_select_all"), "Select all samples", class = "btn-sm"),
                        actionButton(ns("non_plate_clear_sel"), "Clear selection", class = "btn-sm"),
                        uiOutput(ns("undo_ui"), inline = TRUE)
                    ),
                    tags$div(class = "actions query-controls mb-3",
                        guided_selectize(ns("non_plate_samples"), "Target samples (assign entire libraries at once)",
                                         choices = samples,
                                         selected = if (length(samples) == 1L) samples else character(),
                                         multiple = TRUE, parameter = "metadata_wells"),
                        cell_widget
                    ),
                    DT::DTOutput(ns("non_plate_sample_table")),
                    tags$p(class = "studio-muted small mt-3",
                        "Using a 96- or 384-well plate protocol? Apply a barcode-to-well mapping in Overview & Barcodes (or select row/column columns above) to open the visual Plate Designer.")
                ),
                tags$div(class = "studio-plate-editor-col",
                    uiOutput(ns("multi_editor_ui"))
                )
            )
        )
    })

    observeEvent(input$non_plate_cells_ready, {
        loaded <- req(project())
        selected <- intersect(isolate(input$non_plate_cells) %||% character(), loaded$sample$wells$well)
        updateSelectizeInput(session, "non_plate_cells",
                             choices = c("", loaded$sample$wells$well),
                             selected = selected, server = TRUE)
    })

    selected_editor_cells <- reactive({
        loaded <- project()
        if (is.null(loaded)) return(character())
        grid <- positions()
        if (!is.null(grid) && nrow(grid) > 0L) {
            data <- map()
            selection <- input$plate_selection
            indices <- as.character(unlist(selection$positions, use.names = FALSE))
            if (!identical(selection$key, data$key) || !length(indices) || !all(indices %in% names(data$cells))) {
                return(character())
            }
            if (isTRUE(input$plate_apply_all)) {
                pos_int <- as.integer(indices)
                n_cols <- length(data$columns)
                r_idx <- ((pos_int - 1L) %/% n_cols) + 1L
                c_idx <- ((pos_int - 1L) %% n_cols) + 1L
                coords <- paste(data$rows[r_idx], data$columns[c_idx], sep = "\r")
                all_coords <- paste(grid$row, grid$column, sep = "\r")
                return(unique(grid$cell[all_coords %in% coords]))
            }
            return(unique(unlist(data$cells[indices], use.names = FALSE)))
        }
        chosen_samples <- input$non_plate_samples %||% character()
        chosen_cells <- input$non_plate_cells %||% character()
        wells <- loaded$sample$wells
        cells <- character()
        if (length(chosen_samples)) cells <- c(cells, wells$well[wells$sample %in% chosen_samples])
        if (length(chosen_cells)) cells <- c(cells, chosen_cells[chosen_cells %in% wells$well])
        unique(cells)
    })

    selected_target_count <- reactive({
        loaded <- project()
        if (is.null(loaded)) return(0L)
        grid <- positions()
        if (!is.null(grid) && nrow(grid) > 0L) {
            data <- map()
            selection <- input$plate_selection
            indices <- as.character(unlist(selection$positions, use.names = FALSE))
            if (!identical(selection$key, data$key) || !length(indices) || !all(indices %in% names(data$cells))) {
                return(0L)
            }
            if (isTRUE(input$plate_apply_all)) {
                pos_int <- as.integer(indices)
                n_cols <- length(data$columns)
                r_idx <- ((pos_int - 1L) %/% n_cols) + 1L
                c_idx <- ((pos_int - 1L) %% n_cols) + 1L
                coords <- paste(data$rows[r_idx], data$columns[c_idx], sep = "\r")
                all_coords <- paste(grid$row, grid$column, sep = "\r")
                return(length(unique(grid$cell[all_coords %in% coords])))
            }
            return(length(indices))
        }
        chosen_samples <- input$non_plate_samples %||% character()
        chosen_cells <- input$non_plate_cells %||% character()
        wells <- loaded$sample$wells
        cells <- character()
        if (length(chosen_samples)) cells <- c(cells, wells$well[wells$sample %in% chosen_samples])
        if (length(chosen_cells)) cells <- c(cells, chosen_cells[chosen_cells %in% wells$well])
        length(unique(cells))
    })

    observe({
        req(project())
        session$sendCustomMessage("studio_plate_sel_count", list(
            input = ns("multi_editor_ui"),
            count = selected_target_count()
        ))
    })

    observeEvent(selected_editor_cells(), {
        cells <- selected_editor_cells()
        loaded <- project()
        if (is.null(loaded) || !length(cells)) {
            selection_prefill(list())
            return()
        }
        fields <- active_fields()
        summary <- summarize_selection_field_values(loaded$sample$wells, cells, fields)
        selection_prefill(summary)
        placeholders <- list()
        for (col in fields) {
            fid <- studio_dom_id(col)
            val_id <- paste0("mf_val_", fid)
            clr_id <- paste0("mf_clr_", fid)
            info <- summary[[col]] %||% list(state = "empty", value = "")
            cur_val <- trimws(as.character(isolate(input[[val_id]]) %||% ""))
            prev_auto <- if (col %in% names(last_autofilled)) last_autofilled[[col]] else ""
            if (identical(info$state, "uniform")) {
                if (!identical(cur_val, info$value)) {
                    updateTextInput(session, val_id, value = info$value)
                }
                if (isTRUE(isolate(input[[clr_id]]))) {
                    updateCheckboxInput(session, clr_id, value = FALSE)
                }
                last_autofilled[[col]] <<- info$value
                placeholders[[ns(val_id)]] <- "Leave empty to keep existing"
            } else if (identical(info$state, "mixed")) {
                if (nzchar(cur_val)) {
                    updateTextInput(session, val_id, value = "")
                }
                if (isTRUE(isolate(input[[clr_id]]))) {
                    updateCheckboxInput(session, clr_id, value = FALSE)
                }
                last_autofilled[[col]] <<- ""
                placeholders[[ns(val_id)]] <- "Mixed values \u2014 leave empty to keep"
            } else {
                if (identical(cur_val, prev_auto) && nzchar(cur_val)) {
                    updateTextInput(session, val_id, value = "")
                }
                last_autofilled[[col]] <<- ""
                placeholders[[ns(val_id)]] <- "Leave empty to keep existing"
            }
        }
        if (length(placeholders)) {
            session$sendCustomMessage("studio_plate_placeholders", placeholders)
        }
    }, ignoreInit = TRUE, priority = -10)

    plate_well_colors <- reactive({
        data <- map()
        sample <- req(project())$sample
        wells <- sample$wells
        color_by <- input$plate_color_by %||% "__completeness__"
        qc_df <- plate_qc_metrics()

        pos_keys <- names(data$cells)
        values <- character(length(pos_keys))
        names(values) <- pos_keys
        non_sample <- logical(length(pos_keys))
        names(non_sample) <- pos_keys
        tooltips <- character(length(pos_keys))
        names(tooltips) <- pos_keys

        # Identify non-sample / excluded wells for hatching
        wt_col <- if ("well_type" %in% names(wells)) tolower(trimws(as.character(wells$well_type))) else rep("", nrow(wells))
        qe_col <- if ("qc_exclude" %in% names(wells)) tolower(trimws(as.character(wells$qc_exclude))) else rep("", nrow(wells))
        is_excluded_row <- (!is.na(wt_col) & wt_col %in% c("empty", "blank", "negative control", "positive control", "control", "excluded", "exclude")) |
                           (!is.na(qe_col) & qe_col %in% c("true", "t", "yes", "y", "1", "exclude", "excluded"))

        reserved <- c("well", "barcode", "well_row", "well_column", "plate_well")
        inspect_cols <- setdiff(names(wells), reserved)

        well_index_map <- stats::setNames(seq_len(nrow(wells)), wells$well)

        for (k in pos_keys) {
            cids <- data$cells[[k]]
            w_idx <- well_index_map[cids]
            w_idx <- w_idx[!is.na(w_idx)]
            non_sample[[k]] <- length(w_idx) > 0L && all(is_excluded_row[w_idx])

            # Build rich tooltip
            attrs <- vapply(inspect_cols, function(col_name) {
                vals <- unique(as.character(wells[[col_name]][w_idx]))
                vals <- vals[!is.na(vals) & nzchar(vals)]
                if (!length(vals)) "" else paste0(col_name, ": ", paste(vals, collapse = "/"))
            }, character(1L))
            attrs <- attrs[nzchar(attrs)]
            tooltips[[k]] <- paste(c(
                sprintf("%s (%d %s)", paste(cids, collapse = ", "), length(cids), if (length(cids) == 1L) "cell" else "cells"),
                attrs
            ), collapse = "\n")

            if (identical(color_by, "__completeness__")) {
                user_only <- setdiff(inspect_cols, "sample")
                if (!length(user_only)) {
                    values[[k]] <- "Unassigned"
                } else {
                    filled <- vapply(user_only, function(cn) {
                        v <- as.character(wells[[cn]][w_idx])
                        any(!is.na(v) & nzchar(v))
                    }, logical(1L))
                    values[[k]] <- if (all(filled)) "Assigned" else if (any(filled)) "Partial" else "Unassigned"
                }
            } else if (identical(color_by, "__qc_retained__") && !is.null(qc_df)) {
                r <- qc_df$retained[match(cids, qc_df$well)]
                values[[k]] <- if (all(r %in% TRUE)) "Retained" else if (any(r %in% TRUE)) "Mixed" else "Excluded"
            } else if (startsWith(color_by, "__qc_") && !is.null(qc_df)) {
                metric_field <- switch(color_by,
                    "__qc_genes__" = "detected_genes",
                    "__qc_counts__" = "total_counts",
                    "__qc_mito__" = "percent_mito")
                nums <- qc_df[[metric_field]][match(cids, qc_df$well)]
                values[[k]] <- if (any(is.finite(nums))) as.character(round(mean(nums, na.rm = TRUE), 2L)) else NA_character_
            } else if (color_by %in% names(wells)) {
                v <- unique(trimws(as.character(wells[[color_by]][w_idx])))
                v <- v[!is.na(v) & nzchar(v)]
                values[[k]] <- if (!length(v)) NA_character_ else if (length(v) == 1L) v[[1L]] else "Mixed"
            } else {
                values[[k]] <- NA_character_
            }
        }

        # Determine categorical vs numeric
        is_qc_numeric <- color_by %in% c("__qc_genes__", "__qc_counts__", "__qc_mito__")
        non_empty <- values[!is.na(values) & nzchar(values)]
        parsed_num <- suppressWarnings(as.numeric(non_empty))
        is_numeric <- is_qc_numeric || (length(non_empty) >= 2L && all(is.finite(parsed_num)) && length(unique(parsed_num)) > 6L)

        bg_colors <- stats::setNames(rep(NA_character_, length(pos_keys)), pos_keys)
        text_dark <- stats::setNames(rep(TRUE, length(pos_keys)), pos_keys)
        legend <- list(type = "categorical", items = list())

        if (is_numeric) {
            all_nums <- suppressWarnings(as.numeric(values))
            ramp <- plate_numeric_colors(all_nums)
            bg_colors <- stats::setNames(ramp$colors, pos_keys)
            valid <- !is.na(bg_colors)
            if (any(valid)) text_dark[valid] <- !plate_is_dark_hex(bg_colors[valid])
            legend <- list(type = "numeric", min = ramp$min, median = ramp$median, max = ramp$max,
                           unassigned = pos_keys[is.na(bg_colors)])
        } else {
            assigned_vals <- values[!is.na(values) & nzchar(values) & values != "Unassigned"]
            cats <- sort(unique(assigned_vals))
            if (identical(color_by, "__completeness__")) {
                cat_cols <- c("Assigned" = "#339375", "Partial" = "#E69F00", "Unassigned" = "#e6e8f0")
                cats <- intersect(c("Assigned", "Partial", "Unassigned"), unique(values))
            } else if (identical(color_by, "__qc_retained__")) {
                cat_cols <- c("Retained" = "#339375", "Mixed" = "#E69F00", "Excluded" = "#EE6677")
                cats <- intersect(c("Retained", "Mixed", "Excluded"), unique(values))
            } else {
                cat_cols <- stats::setNames(plate_palette_colors(length(cats)), cats)
            }
            for (cat in cats) {
                idx <- which(!is.na(values) & values == cat)
                if (cat != "Unassigned" && cat %in% names(cat_cols)) {
                    bg_colors[idx] <- cat_cols[[cat]]
                    text_dark[idx] <- !plate_is_dark_hex(cat_cols[[cat]])
                }
            }
            legend_items <- lapply(cats, function(cat) {
                pos <- pos_keys[!is.na(values) & values == cat]
                list(label = cat, color = if (cat == "Unassigned") "#e6e8f0" else cat_cols[[cat]],
                     count = length(pos), positions = pos)
            })
            unassigned_pos <- pos_keys[is.na(values) | !nzchar(values)]
            if (length(unassigned_pos) && !"Unassigned" %in% cats) {
                legend_items <- c(legend_items, list(list(label = "Unassigned", color = "#e6e8f0",
                    count = length(unassigned_pos), positions = unassigned_pos)))
            }
            legend <- list(type = "categorical", items = legend_items)
        }

        list(values = values, bg = bg_colors, text_dark = text_dark,
             non_sample = non_sample, tooltips = tooltips, legend = legend,
             assigned_flag = stats::setNames(!is.na(values) & nzchar(values) & values != "Unassigned", pos_keys))
    })

    output$plate_legend <- renderUI({
        info <- plate_well_colors()$legend
        if (identical(info$type, "numeric")) {
            if (!is.finite(info$min)) return(tags$p(class = "studio-muted", "No finite numeric values to display."))
            return(tags$div(class = "studio-plate-legend",
                tags$div(class = "studio-plate-colorbar-wrap",
                    tags$span(format(round(info$min, 2L), big.mark = ",", trim = TRUE)),
                    tags$div(class = "studio-plate-colorbar"),
                    tags$span(format(round(info$max, 2L), big.mark = ",", trim = TRUE)),
                    tags$small(class = "studio-muted", sprintf("Median: %s", format(round(info$median, 2L), big.mark = ",", trim = TRUE)))
                )
            ))
        }
        if (!length(info$items)) return(NULL)
        tags$div(class = "studio-plate-legend",
            tags$small(class = "studio-muted", "Click legend to select wells (Shift+Click to add):"),
            tags$div(class = "studio-plate-legend-chips",
                lapply(info$items, function(item) {
                    tags$button(type = "button", class = "studio-legend-chip",
                        "data-plate-legend-positions" = paste(item$positions, collapse = ","),
                        tags$span(class = "studio-legend-swatch", style = paste0("background:", item$color)),
                        tags$span(sprintf("%s · %d", item$label, item$count))
                    )
                })
            )
        )
    })

    output$plate_grid <- renderUI({
        data <- map()
        colors <- plate_well_colors()
        show_vals <- isTRUE(input$plate_show_values)
        mode <- isolate(input$plate_range_mode %||% "linear")
        tags$div(class = "studio-plate-scroll",
            tags$table(class = "table studio-plate-grid",
                "aria-label" = paste("Wells on", data$plate),
                "data-studio-plate-input" = ns("plate_selection"),
                "data-studio-plate-key" = data$key,
                "data-studio-plate-cols" = length(data$columns),
                "data-studio-range-mode" = mode,
                tags$thead(tags$tr(
                    tags$th(scope = "col", class = "studio-plate-corner", "data-plate-all-header" = "true",
                            title = "Click to select/deselect all wells", "Row"),
                    lapply(seq_along(data$columns), function(col_i) {
                        tags$th(scope = "col", class = "studio-plate-col-hdr",
                                "data-plate-col-header" = col_i,
                                title = paste("Select column", data$columns[col_i]),
                                data$columns[col_i])
                    })
                )),
                tags$tbody(lapply(seq_along(data$rows), function(row) {
                    tags$tr(
                        tags$th(scope = "row", class = "studio-plate-row-hdr",
                                "data-plate-row-header" = row,
                                title = paste("Select row", data$rows[row]),
                                data$rows[row]),
                        lapply(seq_along(data$columns), function(column) {
                            index <- (row - 1L) * length(data$columns) + column
                            k <- as.character(index)
                            cells <- data$cells[[k]]
                            if (!length(cells)) {
                                return(tags$td("data-plate-col" = column,
                                    tags$span(class = "studio-plate-empty text-body-secondary",
                                              title = "No imported cells at this well", "·")))
                            }
                            bg <- colors$bg[[k]]
                            dark_text <- isTRUE(colors$text_dark[[k]])
                            val <- colors$values[[k]]
                            well_short <- paste0(data$rows[row], data$columns[column])
                            display_txt <- if (show_vals && !is.na(val) && nzchar(val)) {
                                if (nchar(val) > 6L) paste0(substr(val, 1L, 5L), "…") else val
                            } else if (length(cells) > 1L) {
                                paste0(well_short, " (", length(cells), ")")
                            } else {
                                as.character(length(cells))
                            }
                            style_str <- if (!is.na(bg) && nzchar(bg)) {
                                paste0("background-color:", bg, ";color:", if (dark_text) "#1a1c2e" else "#ffffff", ";")
                            } else ""
                            label_cls <- paste("studio-plate-well", if (isTRUE(colors$non_sample[[k]])) "is-non-sample")
                            tags$td("data-plate-col" = column,
                                tags$label(class = label_cls, title = colors$tooltips[[k]], style = style_str,
                                    tags$input(type = "checkbox", value = index, "aria-label" = colors$tooltips[[k]]),
                                    tags$span("aria-hidden" = "true", display_txt)))
                        })
                    )
                }))))
    })

    # Range parser preview & quick selection actions
    parsed_range <- reactive({
        data <- map()
        colors <- plate_well_colors()
        parse_plate_selection(
            input$plate_range %||% "", data$rows, data$columns, data$cells,
            mode = input$plate_range_mode %||% "linear",
            existing_values = colors$assigned_flag
        )
    })

    output$range_feedback <- renderUI({
        txt <- trimws(input$plate_range %||% "")
        if (!nzchar(txt)) return(NULL)
        res <- parsed_range()
        plate_name <- map()$plate
        msg <- sprintf("Matches %d %s on %s (%d invalid, %d already assigned%s)",
                       length(res$positions),
                       if (length(res$positions) == 1L) "well" else "wells",
                       plate_name, length(res$invalid), res$already_assigned,
                       if (res$empty_wells > 0L) sprintf(", %d empty coordinates", res$empty_wells) else "")
        cls <- if (length(res$invalid) > 0L) "text-warning" else "studio-muted"
        tagList(
            tags$small(class = cls, msg),
            if (length(res$invalid)) tags$small(class = "text-danger d-block",
                paste("Unrecognized tokens:", paste(res$invalid, collapse = ", ")))
        )
    })

    push_selection <- function(pos) {
        data <- map()
        pos_chr <- as.character(pos)
        last_range_selection(list(key = data$key, positions = pos_chr))
        session$sendCustomMessage("studio_plate_select", list(
            input = ns("plate_selection"),
            key = data$key,
            positions = as.list(pos_chr)
        ))
    }

    observeEvent(input$plate_range_mode, {
        req(positions())
        session$sendCustomMessage("studio_plate_range_mode", list(
            input = ns("plate_selection"),
            mode = input$plate_range_mode %||% "linear"
        ))
    }, ignoreInit = TRUE)

    observeEvent(list(input$plate_range, input$plate_range_mode), {
        req(positions())
        txt <- trimws(input$plate_range %||% "")
        if (!nzchar(txt)) {
            if (isTRUE(had_range_text)) {
                had_range_text <<- FALSE
                push_selection(character())
            }
            return()
        }
        had_range_text <<- TRUE
        res <- parsed_range()
        if (length(res$positions)) {
            push_selection(res$positions)
        } else if (!length(res$invalid)) {
            push_selection(character())
        }
    }, ignoreInit = TRUE)

    observeEvent(input$preview_range, {
        res <- parsed_range()
        if (!length(res$positions)) {
            showNotification("No populated wells matched that well or range expression.", type = "warning")
            return()
        }
        push_selection(res$positions)
    })

    observeEvent(input$sel_all, push_selection(names(map()$cells)))
    observeEvent(input$sel_clear, push_selection(character()))
    observeEvent(input$sel_unassigned, {
        assigned <- plate_well_colors()$assigned_flag
        push_selection(names(assigned)[!assigned])
    })
    observeEvent(input$sel_matching, {
        colors <- plate_well_colors()
        current <- as.character(unlist(input$plate_selection$positions, use.names = FALSE))
        matched <- matching_plate_positions(colors$values, current)
        if (!length(matched)) {
            showNotification("Select at least one well first (or click a legend chip) to match its current value.",
                             type = "warning")
            return()
        }
        push_selection(matched)
    })
    observeEvent(input$sel_invert, {
        all_pos <- names(map()$cells)
        current <- as.character(unlist(input$plate_selection$positions, use.names = FALSE))
        push_selection(setdiff(all_pos, current))
    })

    editor_dataset_key <- reactive({
        sample <- req(project())$sample
        list(name = sample$name, wells = sample$wells$well)
    })

    # Multi-field editor + recommended field chips + Sample Profiles
    output$multi_editor_ui <- renderUI({
        req(editor_dataset_key())
        wells_df <- isolate(project()$sample$wells)
        fields <- active_fields()
        rec <- recommended_metadata_fields()
        profiles <- sample_profiles()
        pending <- isolate(pending_profile_values())
        if (!is.null(pending)) pending_profile_values(NULL)
        sel_count <- isolate(selected_target_count())
        sel_summary <- summarize_selection_field_values(wells_df, isolate(selected_editor_cells()), fields)

        tagList(
            tags$div(class = "studio-multi-editor",
                tags$h3("Assign metadata fields"),
                tags$p(class = "studio-muted",
                    "Fill in one or more fields below. Empty fields are left unchanged; check Clear to erase a field on selected wells."),
                if (length(profiles)) tags$div(class = "studio-profiles-bar",
                    tags$small(class = "studio-muted d-block mb-1", "Saved sample profiles (click to load, or paint directly):"),
                    tags$div(class = "actions", lapply(names(profiles), function(p_name) {
                        pid <- studio_dom_id(p_name)
                        tags$div(class = "btn-group btn-group-sm",
                            actionButton(ns(paste0("load_profile_", pid)), p_name,
                                         class = "btn-outline-primary"),
                            actionButton(ns(paste0("paint_profile_", pid)), "Paint",
                                         class = "btn-primary", title = "Apply this profile directly to selected wells"),
                            actionButton(ns(paste0("rename_profile_", pid)), NULL,
                                         icon = studio_icon("pen"),
                                         class = "btn-outline-secondary",
                                         title = paste("Rename profile", p_name),
                                         "aria-label" = paste("Rename profile", p_name)),
                            actionButton(ns(paste0("delete_profile_", pid)), "×",
                                         class = "btn-outline-danger",
                                         title = paste("Delete profile", p_name),
                                         "aria-label" = paste("Delete profile", p_name))
                        )
                    }))
                ),
                tags$div(class = "studio-multi-fields",
                    lapply(fields, function(col) {
                        fid <- studio_dom_id(col)
                        list_id <- ns(paste0("dl_", fid))
                        existing_vals <- sort(unique(as.character(wells_df[[col]])))
                        existing_vals <- existing_vals[!is.na(existing_vals) & nzchar(existing_vals)]
                        sugg <- unique(c(plate_well_suggestions(col), existing_vals))
                        info <- sel_summary[[col]]
                        if (!is.null(pending) && col %in% names(pending)) {
                            p_val <- pending[[col]]
                            cur_val <- if (is.na(p_val)) "" else p_val
                            cur_clr <- is.na(p_val)
                            last_autofilled[[col]] <<- ""
                        } else {
                            raw_val <- isolate(input[[paste0("mf_val_", fid)]])
                            if (is.null(raw_val)) {
                                if (!is.null(info) && identical(info$state, "uniform")) {
                                    cur_val <- info$value
                                    last_autofilled[[col]] <<- info$value
                                } else {
                                    cur_val <- ""
                                    last_autofilled[[col]] <<- ""
                                }
                                cur_clr <- FALSE
                            } else {
                                cur_val <- raw_val
                                cur_clr <- isTRUE(isolate(input[[paste0("mf_clr_", fid)]]))
                            }
                        }
                        ph_txt <- if (!is.null(info) && identical(info$state, "mixed")) {
                            "Mixed values \u2014 leave empty to keep"
                        } else {
                            "Leave empty to keep existing"
                        }
                        tags$div(class = "studio-multi-row",
                            tags$label(`for` = ns(paste0("mf_val_", fid)), class = "studio-multi-label", col),
                            tags$input(id = ns(paste0("mf_val_", fid)), type = "text",
                                       class = "form-control form-control-sm shiny-input-text",
                                       value = cur_val, list = list_id,
                                       placeholder = ph_txt),
                            if (length(sugg)) tags$datalist(id = list_id, lapply(sugg, function(v) tags$option(value = v))),
                            tags$label(class = "studio-multi-clear",
                                tags$input(id = ns(paste0("mf_clr_", fid)), type = "checkbox",
                                           class = "shiny-input-checkbox",
                                           checked = if (cur_clr) "checked" else NULL),
                                "Clear")
                        )
                    })
                ),
                tags$div(class = "actions mt-2",
                    actionButton(ns("apply_multi_annotation"),
                                 tagList("Assign to selected wells (", tags$span(class = "studio-plate-sel-count", as.character(sel_count)), ")"),
                                 class = "btn-primary"),
                    actionButton(ns("save_profile"), "Save as sample profile", class = "btn-sm btn-outline-secondary")
                ),
                tags$details(class = "studio-field-catalog",
                    tags$summary("+ Add recommended or custom field"),
                    tags$div(class = "actions query-controls mb-2",
                        textInput(ns("custom_field_name"), "Custom field name", placeholder = "e.g. sort_gate or batch"),
                        actionButton(ns("add_custom_field"), "Add field", class = "btn-sm")
                    ),
                    lapply(names(rec), function(cat_name) {
                        tags$div(class = "studio-field-group",
                            tags$strong(class = "studio-field-cat", cat_name),
                            tags$div(class = "studio-field-chips",
                                lapply(rec[[cat_name]], function(item) {
                                    active <- item$name %in% fields
                                    actionButton(ns(paste0("add_rec_", studio_dom_id(item$name))),
                                        if (active) paste0("✓ ", item$name) else paste0("+ ", item$name),
                                        title = item$hint,
                                        class = if (active) "btn-sm btn-secondary" else "btn-sm btn-outline-secondary")
                                })
                            )
                        )
                    })
                ),
                tags$details(class = "mt-2",
                    tags$summary("Single-field quick editor"),
                    tags$div(class = "actions query-controls",
                        guided_text(ns("plate_annotation"), "Annotation column", parameter = "metadata_column"),
                        guided_text(ns("plate_value"), "New value", placeholder = "Leave empty to clear",
                                    parameter = "metadata_value"),
                        actionButton(ns("apply_plate_annotation"), "Update selected wells", class = "btn-sm")
                    )
                )
            )
        )
    })

    # Recommended field chip observers
    local({
        all_rec <- unlist(recommended_metadata_fields(), recursive = FALSE)
        for (item in all_rec) local({
            field_name <- item$name
            btn_id <- paste0("add_rec_", studio_dom_id(field_name))
            observeEvent(input[[btn_id]], {
                cur <- active_fields()
                if (!field_name %in% cur) active_fields(c(cur, field_name))
            }, ignoreInit = TRUE)
        })
    })

    observeEvent(input$add_custom_field, {
        nm <- trimws(input$custom_field_name %||% "")
        if (!nzchar(nm)) return()
        cur <- active_fields()
        if (!nm %in% cur) active_fields(c(cur, nm))
        updateTextInput(session, "custom_field_name", value = "")
    })

    target_wells_for_selection <- function() {
        grid <- positions()
        if (!is.null(grid) && nrow(grid) > 0L) {
            data <- map()
            selection <- input$plate_selection
            indices <- as.character(unlist(selection$positions, use.names = FALSE))
            if (!identical(selection$key, data$key) || !length(indices) || !all(indices %in% names(data$cells))) {
                showNotification("Select at least one well on the current plate.", type = "warning")
                return(NULL)
            }
            if (isTRUE(input$plate_apply_all)) {
                # Match (row, column) across ALL plates
                pos_int <- as.integer(indices)
                n_cols <- length(data$columns)
                r_idx <- ((pos_int - 1L) %/% n_cols) + 1L
                c_idx <- ((pos_int - 1L) %% n_cols) + 1L
                coords <- paste(data$rows[r_idx], data$columns[c_idx], sep = "\r")
                all_coords <- paste(grid$row, grid$column, sep = "\r")
                return(unique(grid$cell[all_coords %in% coords]))
            }
            return(unique(unlist(data$cells[indices], use.names = FALSE)))
        }
        # Non-plate mode
        chosen_samples <- input$non_plate_samples %||% character()
        chosen_cells <- input$non_plate_cells %||% character()
        wells <- project()$sample$wells
        cells <- character()
        if (length(chosen_samples)) cells <- c(cells, wells$well[wells$sample %in% chosen_samples])
        if (length(chosen_cells)) cells <- c(cells, chosen_cells)
        cells <- unique(cells)
        if (!length(cells)) {
            showNotification("Select at least one sample or cell to annotate.", type = "warning")
            return(NULL)
        }
        cells
    }

    collect_multi_values <- function() {
        fields <- active_fields()
        updates <- list()
        for (col in fields) {
            fid <- studio_dom_id(col)
            clr <- isTRUE(input[[paste0("mf_clr_", fid)]])
            val <- trimws(input[[paste0("mf_val_", fid)]] %||% "")
            if (clr) {
                updates[[col]] <- NA_character_
            } else if (nzchar(val)) {
                updates[[col]] <- val
            }
        }
        updates
    }

    apply_field_updates <- function(cells, updates, source = "Plate designer") {
        if (!length(cells) || !length(updates)) return()
        update_metadata(function(sample) {
            for (col in names(updates)) {
                sample <- scRNAStudio::set_count_metadata(sample, col, cells, updates[[col]])
            }
            sample
        }, source)
    }

    observeEvent(input$apply_multi_annotation, {
        cells <- target_wells_for_selection()
        req(!is.null(cells), length(cells) > 0L)
        updates <- collect_multi_values()
        if (!length(updates)) {
            showNotification("Enter at least one field value (or check Clear) before assigning.", type = "warning")
            return()
        }
        apply_field_updates(cells, updates, "Plate designer")
    })

    # Sample profiles save, load, paint, rename, and delete
    observeEvent(input$save_profile, {
        updates <- collect_multi_values()
        non_empty <- updates[!is.na(updates)]
        if (!length(non_empty)) {
            showNotification("Enter at least one field value to save a sample profile.", type = "warning")
            return()
        }
        label <- paste(unlist(non_empty, use.names = FALSE), collapse = " · ")
        profiles <- sample_profiles()
        if (label %in% names(profiles)) label <- utils::tail(make.unique(c(names(profiles), label)), 1L)
        profiles[[label]] <- updates
        set_profiles(profiles)
        showNotification(paste("Saved sample profile:", label))
    })

    observe({
        profiles <- sample_profiles()
        fresh <- setdiff(names(profiles), registered_profiles)
        if (!length(fresh)) return()
        registered_profiles <<- c(registered_profiles, fresh)
        lapply(fresh, function(p_name) {
            id_suffix <- studio_dom_id(p_name)
            observeEvent(input[[paste0("load_profile_", id_suffix)]], {
                prof <- sample_profiles()[[p_name]]
                req(!is.null(prof))
                cur <- active_fields()
                missing_cols <- setdiff(names(prof), cur)
                if (length(missing_cols)) {
                    pending_profile_values(prof)
                    active_fields(c(cur, missing_cols))
                } else {
                    for (col in names(prof)) {
                        fid <- studio_dom_id(col)
                        val <- prof[[col]]
                        last_autofilled[[col]] <<- ""
                        updateTextInput(session, paste0("mf_val_", fid), value = if (is.na(val)) "" else val)
                        updateCheckboxInput(session, paste0("mf_clr_", fid), value = is.na(val))
                    }
                }
            }, ignoreInit = TRUE)
            observeEvent(input[[paste0("paint_profile_", id_suffix)]], {
                prof <- sample_profiles()[[p_name]]
                req(!is.null(prof))
                cells <- target_wells_for_selection()
                req(!is.null(cells), length(cells) > 0L)
                apply_field_updates(cells, prof, paste("Sample profile:", p_name))
            }, ignoreInit = TRUE)
            observeEvent(input[[paste0("rename_profile_", id_suffix)]], {
                profs <- sample_profiles()
                if (!p_name %in% names(profs)) return()
                renaming_profile(p_name)
                showModal(modalDialog(
                    title = "Rename sample profile",
                    textInput(ns("rename_profile_input"), "Profile name", value = p_name),
                    footer = tagList(
                        modalButton("Cancel"),
                        actionButton(ns("confirm_rename_profile"), "Rename", class = "btn-primary")
                    ),
                    easyClose = TRUE
                ))
            }, ignoreInit = TRUE)
            observeEvent(input[[paste0("delete_profile_", id_suffix)]], {
                profs <- sample_profiles()
                if (!p_name %in% names(profs)) return()
                profs[[p_name]] <- NULL
                set_profiles(profs)
                showNotification(paste("Deleted sample profile:", p_name))
            }, ignoreInit = TRUE)
        })
    })

    observeEvent(input$confirm_rename_profile, {
        old_name <- renaming_profile()
        req(!is.null(old_name))
        new_name <- trimws(input$rename_profile_input %||% "")
        if (!nzchar(new_name)) {
            showNotification("Enter a non-empty profile name.", type = "warning")
            return()
        }
        profs <- sample_profiles()
        if (!old_name %in% names(profs)) {
            renaming_profile(NULL)
            removeModal()
            return()
        }
        if (!identical(new_name, old_name) && new_name %in% names(profs)) {
            showNotification(sprintf("A profile named '%s' already exists.", new_name), type = "warning")
            return()
        }
        idx <- match(old_name, names(profs))
        names(profs)[idx] <- new_name
        set_profiles(profs)
        renaming_profile(NULL)
        removeModal()
        showNotification(sprintf("Renamed profile to '%s'.", new_name))
    })

    # Undo & Redo metadata assignment
    observeEvent(input$undo_metadata, {
        current <- req(project())
        hist <- current$sample$metadata_history
        req(!is.null(hist), nrow(hist) > 0L)
        last_time <- utils::tail(hist$time, 1L)
        last_source <- utils::tail(hist$source, 1L)
        batch_idx <- which(hist$time == last_time & hist$source == last_source)
        batch <- hist[batch_idx, , drop = FALSE]
        remaining <- hist[-batch_idx, , drop = FALSE]
        update_metadata(function(sample) {
            for (i in rev(seq_len(nrow(batch)))) {
                row <- batch[i, , drop = FALSE]
                old_val <- if (is.na(row$old_value) || !nzchar(row$old_value)) NA_character_ else row$old_value
                sample <- scRNAStudio::set_count_metadata(sample, row$column, row$cell, old_val)
            }
            sample$metadata_history <- if (nrow(remaining)) remaining else NULL
            redo_stack(c(isolate(redo_stack()), list(batch)))
            sample
        }, "Undo", record_history = FALSE)
    })

    observeEvent(input$redo_metadata, {
        stack <- redo_stack()
        req(length(stack) > 0L)
        batch <- stack[[length(stack)]]
        remaining_stack <- if (length(stack) > 1L) stack[seq_len(length(stack) - 1L)] else list()
        update_metadata(function(sample) {
            for (i in seq_len(nrow(batch))) {
                row <- batch[i, , drop = FALSE]
                new_val <- if (is.na(row$new_value) || !nzchar(row$new_value)) NA_character_ else row$new_value
                sample <- scRNAStudio::set_count_metadata(sample, row$column, row$cell, new_val)
            }
            redo_stack(remaining_stack)
            sample
        }, "Redo", record_history = TRUE)
    })

    # Plate template CSV download
    output$plate_template_csv <- downloadHandler(
        filename = function() {
            if (scRNAStudio::is_plate_dataset(req(project())$sample)) "plate-metadata-template.csv"
            else "sample-sheet-template.csv"
        },
        content = function(file) {
            sample <- req(project())$sample
            if (scRNAStudio::is_plate_dataset(sample)) {
                utils::write.csv(sample$wells, file, row.names = FALSE, na = "")
            } else {
                samples <- sort(unique(as.character(sample$wells$sample %||% "Sample")))
                utils::write.csv(data.frame(
                    sample = samples, subject_id = "", condition = "", tissue = "", batch = "",
                    stringsAsFactors = FALSE
                ), file, row.names = FALSE)
            }
        }
    )

    # Backwards-compatible single-field plate annotation (used by existing tests & quick edit)
    observeEvent(input$apply_plate_annotation, {
        data <- map()
        selection <- input$plate_selection
        indices <- as.character(unlist(selection$positions, use.names = FALSE))
        if (!identical(selection$key, data$key) || !length(indices) || !all(indices %in% names(data$cells))) {
            showNotification("Select at least one well on the current plate.", type = "warning")
            return()
        }
        value <- input$plate_value %||% ""
        update_metadata(function(sample) scRNAStudio::set_count_metadata(
            sample, trimws(input$plate_annotation %||% ""), unique(unlist(data$cells[indices], use.names = FALSE)),
            if (nzchar(value)) value else NA_character_), "Plate editor")
    })

    attr(map, "studio_state") <- list(selection_prefill = selection_prefill, last_range_selection = last_range_selection)
    map
}
