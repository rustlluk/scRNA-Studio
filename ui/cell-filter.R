cell_filter_server <- function(id, project, qc_raw = reactiveVal(), edit_code = NULL, external_exclude = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        applied <- reactiveVal()
        error <- reactiveVal("")

        selected_filters <- metadata_filter_server(input, output, session, project, "cell_filter")
        exclusions <- metadata_exclusion_server(input, output, session, project, "cell_filter")

        initialize_gene_selector(
            project, input, session, "exclude_genes", NULL,
            selected_fn = function(loaded) loaded$cell_filter$gene_filter$exclude_genes
        )
        gene_selector_feedback(project, input, output, session, "exclude_genes",
                               "exclude_genes_feedback", "fix_exclude_genes_case")
        initialize_gene_selector(
            project, input, session, "require_genes", NULL,
            selected_fn = function(loaded) loaded$cell_filter$gene_filter$require_genes
        )
        gene_selector_feedback(project, input, output, session, "require_genes",
                               "require_genes_feedback", "fix_require_genes_case")

        observeEvent(project(), {
            applied(project()$cell_filter)
            error("")
        }, priority = 95)

        if (is.function(external_exclude)) {
            observeEvent(external_exclude(), {
                req(project())
                incoming <- external_exclude()$exclude
                req(is.list(incoming), length(incoming) > 0L)
                exclusions$set_rules(incoming)
                base <- applied() %||% list(use_qc = TRUE, filters = list(), exclude = list(), gene_filter = list())
                base$exclude <- merge_exclude_lists(base$exclude %||% list(), incoming)
                applied(base)
                error("")
                showNotification("Updated Well & Cell Filtering discard rules from Population Gating.", type = "message")
            }, ignoreInit = TRUE)
        }

        output$panel <- renderUI({
            loaded <- req(project())
            sample <- loaded$sample
            settings <- loaded$cell_filter
            gf <- settings$gene_filter %||% list()
            has_keep <- length(settings$filters) > 0L || length(gf$require_genes) > 0L
            cols <- names(sample$wells)
            pref_group <- intersect(c("subject_id", "sample", "condition", "well_type"), cols)
            default_group <- if (length(pref_group)) pref_group[[1L]] else ""

            detected <- detect_gene_species(rownames(sample$counts))
            default_species <- if (detected %in% c("Human", "Mouse")) detected else "Human"
            preset_defs <- scRNAStudio::cell_filter_presets(default_species)
            preset_choices <- c("Select a preset..." = "",
                                stats::setNames(names(preset_defs),
                                                vapply(preset_defs, `[[`, character(1L), "label")))

            studio_split(
                tagList(
                    uiOutput(ns("starting_pool_ui")),
                    guided_checkbox(ns("use_qc"), "Start from applied Step 2 QC filters",
                                    value = if (is.null(settings$use_qc)) TRUE else isTRUE(settings$use_qc),
                                    parameter = "filter_use_qc"),
                    metadata_exclusion_ui(ns, sample, settings),
                    tags$details(class = "count-preview", open = "open",
                        tags$summary("Discard cells expressing selected genes"),
                        tags$div(class = "actions query-controls",
                            guided_select(ns("gene_preset_species"), "Preset gene symbols",
                                          c("Human", "Mouse"), selected = default_species,
                                          parameter = "gene_preset_species"),
                            guided_select(ns("gene_preset"), "Gene presets", preset_choices,
                                          selected = "", parameter = "gene_preset"),
                            uiOutput(ns("gene_preset_preview")),
                            gene_selector(ns("exclude_genes"), "Discard cells expressing genes",
                                          gf$exclude_genes %||% character(), parameter = "gene_exclude"),
                            uiOutput(ns("exclude_genes_feedback")),
                            guided_select(ns("exclude_mode"), "Gene match rule",
                                          c("Any listed gene (remove if any expressed)" = "any",
                                            "All listed genes (remove only if all expressed)" = "all"),
                                          selected = gf$exclude_mode %||% "any", parameter = "gene_exclude_mode"),
                            guided_select(ns("exclude_layer"), "Expression layer",
                                          c("Raw counts" = "counts", "Log-normalized expression" = "data"),
                                          selected = gf$exclude_layer %||% "counts", parameter = "gene_exclude_layer"),
                            guided_numeric(ns("exclude_threshold"), "Remove if expression exceeds",
                                           gf$exclude_threshold %||% 0, min = 0, parameter = "gene_exclude_threshold")
                        )
                    ),
                    tags$details(class = "count-preview", open = if (has_keep) "open" else NULL,
                        tags$summary("Keep-only criteria (metadata or required genes)"),
                        tags$div(class = "actions query-controls",
                            metadata_filter_ui(ns, sample, settings),
                            gene_selector(ns("require_genes"), "Keep only cells expressing genes",
                                          gf$require_genes %||% character(), parameter = "gene_require"),
                            uiOutput(ns("require_genes_feedback")),
                            guided_select(ns("require_mode"), "Required gene rule",
                                          c("All listed genes" = "all", "Any listed gene" = "any"),
                                          selected = gf$require_mode %||% "all", parameter = "gene_require_mode"),
                            guided_select(ns("require_layer"), "Required gene layer",
                                          c("Raw counts" = "counts", "Log-normalized expression" = "data"),
                                          selected = gf$require_layer %||% "counts", parameter = "gene_require_layer"),
                            guided_numeric(ns("require_threshold"), "Keep if expression exceeds",
                                           gf$require_threshold %||% 0, min = 0, parameter = "gene_require_threshold")
                        )
                    ),
                    tags$div(class = "actions mt-2",
                        actionButton(ns("apply"), "Apply cell & metadata filter", class = "btn-primary"),
                        actionButton(ns("reset_filter"), "Clear filters", class = "btn-outline-secondary"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("error_alert")),
                    uiOutput(ns("status_alert")),
                    tags$span(class = "visually-hidden", textOutput(ns("status")))
                ),
                tagList(
                    uiOutput(ns("preview_banner")),
                    uiOutput(ns("next_step_ui")),
                    tags$div(class = "actions query-controls mt-2",
                        guided_select(ns("group_by"), "Summarize retention by",
                                      metadata_choices(sample, empty = "Pooled only"),
                                      selected = default_group, parameter = "filter_group_by"),
                        guided_select(ns("inspect_scope"), "Show wells / cells",
                                      c("Removed by this filter" = "removed",
                                        "Kept cells" = "kept",
                                        "All starting cells" = "starting"),
                                      selected = "removed", parameter = "inspect_filter_scope")
                    ),
                    tags$h3("Group retention breakdown"),
                    DT::DTOutput(ns("group_summary")),
                    tags$h3(class = "mt-3", "Inspect wells / cells"),
                    tags$div(class = "well-table", DT::DTOutput(ns("cell_table"))),
                    tags$div(class = "actions mt-2",
                        downloadButton(ns("download_csv"), "Download filtering preview CSV")
                    )
                )
            )
        })

        observeEvent(input$gene_preset_species, {
            sp <- input$gene_preset_species %||% "Human"
            preset_defs <- scRNAStudio::cell_filter_presets(sp)
            preset_choices <- c("Select a preset..." = "",
                                stats::setNames(names(preset_defs),
                                                vapply(preset_defs, `[[`, character(1L), "label")))
            updateSelectInput(session, "gene_preset", choices = preset_choices, selected = input$gene_preset %||% "")
        }, ignoreInit = TRUE)

        selected_preset <- reactive({
            loaded <- req(project())
            key <- input$gene_preset %||% ""
            req(nzchar(key))
            sp <- input$gene_preset_species %||% "Human"
            presets <- scRNAStudio::cell_filter_presets(sp, features = rownames(loaded$sample$counts))
            presets[[key]]
        })

        output$gene_preset_preview <- renderUI({
            preset <- selected_preset()
            req(preset)
            loaded <- req(project())
            matched <- preset$genes
            sp <- input$gene_preset_species %||% "Human"
            other_sp <- if (identical(sp, "Human")) "Mouse" else "Human"
            other_matched <- if (!length(matched)) {
                key <- input$gene_preset %||% ""
                scRNAStudio::cell_filter_presets(other_sp, features = rownames(loaded$sample$counts))[[key]]$genes
            } else character()
            preview_syms <- if (length(matched)) {
                shown <- utils::head(matched, 10L)
                extra <- length(matched) - length(shown)
                paste0(paste(shown, collapse = ", "),
                       if (extra > 0L) sprintf(" (+%d more)", extra) else "")
            } else NULL
            tags$div(class = "studio-ai-rec-box",
                tags$p(class = "small mb-1", preset$description),
                if (length(matched)) {
                    tagList(
                        tags$p(class = "small mb-2",
                            tags$strong(sprintf("Detected in matrix (%d):", length(matched))),
                            " ", tags$code(preview_syms)),
                        tags$div(class = "actions",
                            actionButton(ns("add_preset_exclude"), "Add to discard list",
                                         class = "btn-sm btn-outline-primary"),
                            actionButton(ns("add_preset_require"), "Add to keep-only list",
                                         class = "btn-sm btn-outline-secondary")
                        )
                    )
                } else {
                    tags$p(class = "studio-muted small mb-0",
                        sprintf("None of the %s symbols in this preset were found in this matrix%s.",
                                sp,
                                if (length(other_matched)) sprintf(" (%d %s symbols matched — switch Preset gene symbols above)", length(other_matched), other_sp) else ""))
                }
            )
        })

        observeEvent(input$add_preset_exclude, {
            loaded <- req(project())
            preset <- selected_preset()
            req(preset, length(preset$genes) > 0L)
            cur <- parse_gene_list(input$exclude_genes)
            merged <- unique(c(cur, preset$genes))
            updateSelectizeInput(session, "exclude_genes",
                                 choices = unique(c("", merged, rownames(loaded$sample$counts))),
                                 selected = merged, server = TRUE)
            if (!length(cur)) {
                updateSelectInput(session, "exclude_mode", selected = preset$mode %||% "any")
                updateSelectInput(session, "exclude_layer", selected = preset$layer %||% "counts")
                updateNumericInput(session, "exclude_threshold", value = preset$threshold %||% 0)
            }
        })

        observeEvent(input$add_preset_require, {
            loaded <- req(project())
            preset <- selected_preset()
            req(preset, length(preset$genes) > 0L)
            cur <- parse_gene_list(input$require_genes)
            merged <- unique(c(cur, preset$genes))
            updateSelectizeInput(session, "require_genes",
                                 choices = unique(c("", merged, rownames(loaded$sample$counts))),
                                 selected = merged, server = TRUE)
            if (!length(cur)) {
                updateSelectInput(session, "require_mode", selected = preset$mode %||% "any")
                updateSelectInput(session, "require_layer", selected = preset$layer %||% "counts")
                updateNumericInput(session, "require_threshold", value = preset$threshold %||% 0)
            }
            showNotification(sprintf("Added %d preset gene(s) to Keep-only criteria below.", length(preset$genes)),
                             type = "message")
        })

        output$starting_pool_ui <- renderUI({
            sample <- req(project())$sample
            raw_qc <- qc_raw()
            if (is.null(raw_qc)) {
                studio_alert("info", "No Step 2 QC applied yet",
                    tags$p(sprintf("Filtering across all %s imported wells/cells. You can still apply Step 2 QC anytime.",
                                   format(ncol(sample$counts), big.mark = ","))),
                    actions = studio_link("Go to 2. Quality Control", "qc", class = "btn btn-sm btn-outline-primary"))
            } else {
                kept_n <- sum(scRNAStudio::evaluate_qc(sample, raw_qc)$retained)
                studio_alert("info",
                    sprintf("Step 2 QC retained %s of %s cells",
                            format(kept_n, big.mark = ","), format(ncol(sample$counts), big.mark = ",")),
                    tags$p("Criteria below remove or restrict cells within your Step 2 QC selection."))
            }
        })

        draft_settings <- reactive({
            ex <- exclusions$values()
            flt <- tryCatch(selected_filters(), error = function(e) list())
            ex_genes <- parse_gene_list(input$exclude_genes)
            req_genes <- parse_gene_list(input$require_genes)
            gf <- list()
            if (length(ex_genes)) {
                gf$exclude_genes <- ex_genes
                gf$exclude_mode <- input$exclude_mode %||% "any"
                gf$exclude_layer <- input$exclude_layer %||% "counts"
                gf$exclude_threshold <- input$exclude_threshold %||% 0
            }
            if (length(req_genes)) {
                gf$require_genes <- req_genes
                gf$require_mode <- input$require_mode %||% "all"
                gf$require_layer <- input$require_layer %||% "counts"
                gf$require_threshold <- input$require_threshold %||% 0
            }
            list(
                use_qc = isTRUE(input$use_qc %||% TRUE),
                filters = flt,
                exclude = ex,
                gene_filter = gf
            )
        })

        has_active_criteria <- function(cf) {
            is.list(cf) && (
                length(cf$filters) > 0L ||
                length(cf$exclude) > 0L ||
                length(cf$gene_filter$exclude_genes) > 0L ||
                length(cf$gene_filter$require_genes) > 0L
            )
        }

        validate_settings <- function(sample, cf) {
            gf <- cf$gene_filter %||% list()
            genes <- unique(c(gf$exclude_genes, gf$require_genes))
            absent <- setdiff(genes, rownames(sample$counts))
            if (length(absent)) {
                stop("Genes absent from the count matrix: ", paste(absent, collapse = ", "), ".", call. = FALSE)
            }
            if (length(gf$exclude_genes)) {
                th <- gf$exclude_threshold
                if (!is.numeric(th) || length(th) != 1L || !is.finite(th) || th < 0) {
                    stop("Enter a nonnegative gene exclusion threshold.", call. = FALSE)
                }
            }
            if (length(gf$require_genes)) {
                th <- gf$require_threshold
                if (!is.numeric(th) || length(th) != 1L || !is.finite(th) || th < 0) {
                    stop("Enter a nonnegative required gene threshold.", call. = FALSE)
                }
            }
            if (nzchar(input$filter_column %||% "")) selected_filters()
            TRUE
        }

        preview <- reactive({
            sample <- req(project())$sample
            cf <- draft_settings()
            tryCatch(
                scRNAStudio::evaluate_cell_filter(sample, qc_raw(), cf),
                error = function(e) conditionMessage(e)
            )
        })

        output$preview_banner <- renderUI({
            res <- preview()
            if (is.character(res)) return(studio_alert("danger", "Invalid filter settings", tags$p(res)))
            c <- res$counts
            cf <- draft_settings()
            active <- has_active_criteria(cf)
            type <- if (c$retained == 0L) "danger" else if (!active) "info" else if (c$starting > 0L && c$removed_total / c$starting > 0.5) "warning" else "success"
            title <- if (c$retained == 0L) {
                "0 cells retained — relax criteria before applying"
            } else if (!active) {
                sprintf("All %s starting cells kept (no Step 3 criteria selected)", format(c$starting, big.mark = ","))
            } else {
                pct_rem <- if (c$starting > 0L) 100 * c$removed_total / c$starting else 0
                sprintf("Preview keeps %s of %s starting cells (%s removed · %.1f%%)",
                        format(c$retained, big.mark = ","), format(c$starting, big.mark = ","),
                        format(c$removed_total, big.mark = ","), pct_rem)
            }
            parts <- c(
                if (c$removed_metadata_or_well > 0L) sprintf("Metadata / well IDs: %s removed", format(c$removed_metadata_or_well, big.mark = ",")),
                if (c$removed_gene_exclude > 0L) sprintf("Gene exclusion: %s removed", format(c$removed_gene_exclude, big.mark = ",")),
                if (c$removed_gene_require > 0L) sprintf("Missing required gene(s): %s removed", format(c$removed_gene_require, big.mark = ","))
            )
            detail <- if (length(parts)) paste(parts, collapse = " · ") else if (!active) {
                "Select wells, assigned metadata values, or genes on the left to filter cells before clustering and downstream plots."
            } else NULL
            studio_alert(type, title, if (!is.null(detail)) tags$p(detail))
        })

        output$next_step_ui <- renderUI({
            cur <- applied()
            req(cur, identical(cur, draft_settings()))
            studio_next_step("Post-QC well & cell filtering is active downstream:",
                studio_link("4. Clustering & Markers →", "cluster", class = "btn btn-sm btn-primary"),
                studio_link("Reference Integration", "integration", class = "btn btn-sm btn-outline-secondary"),
                studio_link("Gene Counts", "counts", class = "btn btn-sm btn-outline-secondary"),
                studio_link("Population Gating", "population", class = "btn btn-sm btn-outline-secondary"),
                studio_link("Plots & Dot Plots", "plots", class = "btn btn-sm btn-outline-secondary"))
        })

        output$group_summary <- DT::renderDT({
            res <- preview()
            validate(need(is.list(res), if (is.character(res)) res else "Unavailable"))
            w <- res$wells
            w <- w[w$passed_qc, , drop = FALSE]
            validate(need(nrow(w) > 0L, "No starting cells pass Step 2 QC."))
            col <- input$group_by %||% ""
            groups <- if (nzchar(col) && col %in% names(w)) {
                vals <- as.character(w[[col]])
                vals[is.na(vals) | !nzchar(vals)] <- "Unassigned"
                split(seq_len(nrow(w)), vals)
            } else {
                list(All = seq_len(nrow(w)))
            }
            tbl <- do.call(rbind, lapply(names(groups), function(g) {
                idx <- groups[[g]]
                st <- length(idx)
                kept <- sum(w$retained[idx])
                rem_meta <- sum(w$excluded_metadata_or_well[idx] | w$failed_metadata_keep[idx])
                rem_gene <- sum(w$excluded_by_gene[idx] | w$failed_gene_require[idx])
                data.frame(
                    Group = g,
                    "Starting cells" = st,
                    "Removed (Metadata / Well)" = rem_meta,
                    "Removed (Genes)" = rem_gene,
                    "Kept" = kept,
                    "Kept (%)" = round(if (st > 0L) 100 * kept / st else 0, 1),
                    check.names = FALSE
                )
            }))
            tbl <- tbl[order(-tbl$Kept, tbl$Group), , drop = FALSE]
            studio_table(tbl)
        })

        output$cell_table <- DT::renderDT({
            res <- preview()
            validate(need(is.list(res), if (is.character(res)) res else "Unavailable"))
            w <- res$wells
            scope <- input$inspect_scope %||% "removed"
            rows <- switch(scope,
                removed = which(w$removed_by_filter),
                kept = which(w$retained),
                which(w$passed_qc)
            )
            shown <- w[rows, , drop = FALSE]
            status_lbl <- ifelse(
                shown$retained, "Kept",
                ifelse(shown$excluded_metadata_or_well, "Excluded (well / metadata)",
                ifelse(shown$failed_metadata_keep, "Excluded (metadata keep rule)",
                ifelse(shown$excluded_by_gene, "Excluded (gene expression)", "Excluded (missing required gene)")))
            )
            keep_cols <- setdiff(names(shown), c(
                "passed_qc", "failed_metadata_keep", "excluded_metadata_or_well",
                "excluded_by_gene", "failed_gene_require", "removed_by_filter", "retained"
            ))
            tbl <- cbind(data.frame(Status = status_lbl, stringsAsFactors = FALSE), shown[, keep_cols, drop = FALSE])
            cf <- draft_settings()
            sample <- project()$sample
            ex_genes <- intersect(cf$gene_filter$exclude_genes %||% character(), rownames(sample$counts))
            req_genes <- intersect(cf$gene_filter$require_genes %||% character(), rownames(sample$counts))
            if ((length(ex_genes) || length(req_genes)) && nrow(shown) > 0L) {
                ex_layer <- cf$gene_filter$exclude_layer %||% "counts"
                req_layer <- cf$gene_filter$require_layer %||% "counts"
                extract_gene_df <- function(genes, layer, suffix = NULL) {
                    if (!length(genes)) return(NULL)
                    mat <- as.matrix(sample$counts[genes, shown$well, drop = FALSE])
                    if (identical(layer, "data")) {
                        totals <- Matrix::colSums(sample$counts[, shown$well, drop = FALSE])
                        mat <- log1p(sweep(mat, 2L, 10000 / pmax(1, totals), `*`))
                    }
                    df <- as.data.frame(t(mat), check.names = FALSE)
                    if (!is.null(suffix)) names(df) <- paste0(names(df), " (", suffix, ")")
                    df
                }
                if (!length(ex_genes) || !length(req_genes) || identical(ex_layer, req_layer)) {
                    active_genes <- utils::head(unique(c(ex_genes, req_genes)), 6L)
                    layer <- if (length(ex_genes)) ex_layer else req_layer
                    g_df <- extract_gene_df(active_genes, layer)
                    if (!is.null(g_df)) tbl <- cbind(tbl, g_df)
                } else {
                    ex_keep <- utils::head(ex_genes, 3L)
                    req_keep <- utils::head(req_genes, max(1L, 6L - length(ex_keep)))
                    ex_keep <- utils::head(ex_genes, max(1L, 6L - length(req_keep)))
                    ex_df <- extract_gene_df(ex_keep, ex_layer, ex_layer)
                    req_df <- extract_gene_df(req_keep, req_layer, req_layer)
                    if (!is.null(ex_df)) tbl <- cbind(tbl, ex_df)
                    if (!is.null(req_df)) tbl <- cbind(tbl, req_df)
                }
            }
            studio_table(tbl)
        })

        observeEvent(input$apply, {
            sample <- req(project())$sample
            tryCatch({
                cf <- draft_settings()
                validate_settings(sample, cf)
                res <- scRNAStudio::evaluate_cell_filter(sample, qc_raw(), cf)
                if (!any(res$wells$retained)) {
                    stop("0 cells remain after applying these filters. Relax the criteria first.", call. = FALSE)
                }
                if (!has_active_criteria(cf) && isTRUE(cf$use_qc)) {
                    applied(NULL)
                } else {
                    applied(cf)
                }
                error("")
            }, error = function(e) error(conditionMessage(e)))
        })

        observeEvent(input$reset_filter, {
            updateCheckboxInput(session, "use_qc", value = TRUE)
            updateSelectInput(session, "filter_column", selected = "")
            updateSelectInput(session, "gene_preset", selected = "")
            exclusions$reset()
            all_genes <- if (!is.null(project())) rownames(project()$sample$counts) else character()
            updateSelectizeInput(session, "exclude_genes", choices = unique(c("", all_genes)),
                                 selected = character(), server = TRUE)
            updateSelectizeInput(session, "require_genes", choices = unique(c("", all_genes)),
                                 selected = character(), server = TRUE)
            updateSelectInput(session, "exclude_mode", selected = "any")
            updateSelectInput(session, "exclude_layer", selected = "counts")
            updateNumericInput(session, "exclude_threshold", value = 0)
            updateSelectInput(session, "require_mode", selected = "all")
            updateSelectInput(session, "require_layer", selected = "counts")
            updateNumericInput(session, "require_threshold", value = 0)
            applied(NULL)
            error("")
        })

        observeEvent(input$edit_r, {
            req(is.function(edit_code))
            sample <- req(project())$sample
            tryCatch({
                cf <- draft_settings()
                validate_settings(sample, cf)
                edit_code("cell_filter", list(qc = qc_raw(), cell_filter = cf))
                error("")
            }, error = function(e) error(conditionMessage(e)))
        })

        output$error_alert <- renderUI({
            if (nzchar(error())) studio_alert("danger", "Filter error", tags$p(error()))
        })
        output$status <- renderText({
            if (nzchar(error())) return(error())
            cur <- applied()
            if (is.null(cur)) return("No post-QC well or cell filter applied.")
            if (identical(cur, draft_settings())) return("Post-QC well & cell filter is applied.")
            "The filter preview has changed. Apply the filter to update downstream steps."
        })
        output$status_alert <- renderUI({
            if (nzchar(error())) return(NULL)
            cur <- applied()
            if (is.null(cur)) {
                return(studio_alert("info", NULL, tags$p("No post-QC well or cell filter applied yet.")))
            }
            if (identical(cur, draft_settings())) {
                return(studio_alert("success", NULL, tags$p("Post-QC well & cell filter is applied.")))
            }
            studio_alert("warning", NULL, tags$p("The filter preview has changed. Apply the filter to update downstream steps."))
        })

        output$download_csv <- downloadHandler("well-cell-filter-preview.csv", function(file) {
            res <- preview()
            req(is.list(res))
            utils::write.csv(res$wells, file, row.names = FALSE, na = "")
        })

        applied
    })
}
