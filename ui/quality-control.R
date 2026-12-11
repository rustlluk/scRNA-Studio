qc_data_driven_bounds <- function(metrics, method = c("mad", "pct")) {
    method <- match.arg(method)
    if (identical(method, "pct")) {
        pct_pair <- function(vals, min_floor = 1) {
            vals <- vals[is.finite(vals) & vals >= 0]
            if (!length(vals)) return(c(min_floor, NA_real_))
            q <- stats::quantile(vals, c(.05, .95), names = FALSE)
            lo <- max(min_floor, ceiling(q[1L]))
            hi <- floor(q[2L])
            if (hi < lo) hi <- max(vals)
            c(lo, hi)
        }
        gf <- pct_pair(metrics$detected_genes, 1)
        gc <- pct_pair(metrics$total_counts, 1)
        mito <- metrics$percent_mito[is.finite(metrics$percent_mito)]
        max_m <- if (length(mito)) round(min(100, stats::quantile(mito, 0.95, names = FALSE)), 2L) else 100
        return(list(min_features = gf[1L], max_features = gf[2L],
                    min_counts = gc[1L], max_counts = gc[2L], max_mito = max_m))
    }
    log_bounds <- function(vals, min_floor = 1) {
        vals <- vals[is.finite(vals) & vals >= 0]
        if (!length(vals)) return(c(min_floor, NA_real_))
        lv <- log10(1 + vals)
        med <- stats::median(lv)
        s <- stats::mad(lv)
        if (!is.finite(s) || s <= 0) {
            q <- stats::quantile(vals, c(.05, .95), names = FALSE)
            lo <- max(min_floor, ceiling(q[1L]))
            hi <- floor(q[2L])
            if (hi < lo) hi <- max(vals)
            return(c(lo, hi))
        }
        lo <- max(min_floor, ceiling(10^(med - 3 * s) - 1))
        hi <- floor(10^(med + 3 * s) - 1)
        if (hi <= lo) hi <- max(vals)
        c(lo, hi)
    }
    gf <- log_bounds(metrics$detected_genes, 1)
    gc <- log_bounds(metrics$total_counts, 1)
    mito <- metrics$percent_mito[is.finite(metrics$percent_mito)]
    max_m <- if (!length(mito)) 100 else {
        med_m <- stats::median(mito)
        s_m <- stats::mad(mito)
        if (!is.finite(s_m) || s_m <= 0) {
            round(min(100, stats::quantile(mito, 0.95, names = FALSE)), 2L)
        } else {
            round(min(100, max(0, med_m + 3 * s_m)), 2L)
        }
    }
    list(min_features = gf[1L], max_features = gf[2L],
         min_counts = gc[1L], max_counts = gc[2L], max_mito = max_m)
}

quality_control_server <- function(id, project, profiles = reactiveVal(), edit_code = NULL,
                                   external_exclude = NULL, ask_ai = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        applied <- reactiveVal()
        selected_filters <- metadata_filter_server(input, output, session, project, "qc")
        exclusions <- metadata_exclusion_server(input, output, session, project, "qc")
        initialize_gene_selector(project, input, session, "excluded_genes", "qc")
        gene_selector_feedback(project, input, output, session, "excluded_genes", "excluded_genes_feedback", "fix_excluded_genes_case")
        initialize_gene_selector(project, input, session, "matrix_genes", NULL)

        observeEvent(project(), applied(project()$qc), priority = 100)
        if (is.function(external_exclude)) {
            observeEvent(external_exclude(), {
                req(project())
                incoming <- external_exclude()$exclude
                req(is.list(incoming), length(incoming) > 0L)
                exclusions$set_rules(incoming)
                base <- applied() %||% list(stage = "All", organ = "All", filters = list(),
                                            min_features = 1, max_features = Inf,
                                            min_counts = 1, max_counts = Inf, max_mito = 100)
                base$exclude <- merge_exclude_lists(base$exclude %||% list(), incoming)
                applied(base)
                showNotification("Updated Quality Control discard rules from Population Gating.", type = "message")
            }, ignoreInit = TRUE)
        }

        output$panel <- renderUI({
            loaded <- req(project())
            sample <- loaded$sample
            settings <- loaded$qc
            has_well_flags <- any(c("well_type", "qc_exclude") %in% names(sample$wells))
            has_extra <- length(settings$exclude) > 0L || length(settings$filters) > 0L ||
                length(settings$excluded_genes) > 0L || isTRUE(settings$mito_strict)
            studio_split(
                tagList(
                    tags$div(class = "studio-qc-presets",
                        tags$small(class = "studio-muted d-block mb-1", "Starter presets (click to preview):"),
                        tags$div(class = "actions",
                            actionButton(ns("preset_10x"), "Standard 10x starter", class = "btn-sm btn-outline-primary"),
                            actionButton(ns("preset_plate"), "Plate / Full-length starter", class = "btn-sm btn-outline-primary"),
                            actionButton(ns("preset_pct"), "Data-driven (5th–95th)", class = "btn-sm btn-outline-secondary"),
                            actionButton(ns("preset_mad"), "Data-driven (±3 MAD)", class = "btn-sm btn-outline-secondary"),
                            actionButton(ns("preset_none"), "Keep all cells", class = "btn-sm btn-outline-secondary"),
                            if (!is.null(ask_ai)) actionButton(ns("ask_qc_cutoffs"), "Suggest QC cutoffs",
                                                               icon = studio_icon("circle-question"), class = "btn-sm btn-outline-primary")
                        )
                    ),
                    if (has_well_flags) {
                        guided_checkbox(ns("exclude_non_sample"),
                                        "Exclude wells marked Empty / Control / Exclude",
                                        value = isTRUE(settings$exclude_non_sample))
                    },
                    tags$div(class = "actions query-controls",
                        guided_numeric(ns("min_features"), "Minimum genes", settings$min_features %||% 1,
                                     min = 0),
                        guided_numeric(ns("max_features"), "Maximum genes",
                                     if (is.finite(settings$max_features %||% Inf)) settings$max_features else NA_real_,
                                     min = 0),
                        guided_numeric(ns("min_counts"), "Minimum counts", settings$min_counts %||% 1,
                                     min = 0),
                        guided_numeric(ns("max_counts"), "Maximum counts",
                                     if (is.finite(settings$max_counts %||% Inf)) settings$max_counts else NA_real_,
                                     min = 0),
                        guided_numeric(ns("max_mito"), "Maximum mitochondrial %", settings$max_mito %||% 100,
                                     min = 0, max = 100, step = 0.1)
                    ),
                    tags$p(class = "studio-muted", "Leave either maximum count or gene limit empty to allow any value."),
                    tags$details(class = "count-preview", open = if (has_extra) "open" else NULL,
                        tags$summary("Additional QC filters"),
                        metadata_filter_ui(ns, sample, settings),
                        metadata_exclusion_ui(ns, sample, settings),
                        guided_checkbox(ns("mito_strict"), "Require mitochondrial percentage below the maximum",
                                      value = isTRUE(settings$mito_strict)),
                        gene_selector(ns("excluded_genes"),
                                      "Exclude cells with counts above zero for any listed gene",
                                      settings$excluded_genes %||% character(),
                                      parameter = "excluded_genes"),
                        uiOutput(ns("excluded_genes_feedback")),
                        tags$p(class = "studio-muted small mb-0 mt-1",
                               "Tip: Step 3 (Well & Cell Filtering) provides full multi-criterion well, metadata, and gene-expression filtering with per-group previews.")
                    ),
                    uiOutput(ns("quantiles")),
                    tags$details(class = "count-preview",
                        tags$summary("Inspect raw count matrix"),
                        tags$div(class = "actions query-controls",
                            gene_selector(ns("matrix_genes"), "Up to eight genes",
                                          parameter = "matrix_genes", max_items = 8L,
                                          placeholder = "Leave blank to show the first eight genes"),
                            guided_numeric(ns("first_barcode"), "Starting barcode column", 1, min = 1,
                                         max = ncol(sample$counts), step = 1)
                        ),
                        tags$div(class = "well-table", DT::DTOutput(ns("matrix_slice")))
                    ),
                    tags$div(class = "actions mt-2",
                        actionButton(ns("apply"), "Apply QC filters", class = "btn-primary"),
                        actionButton(ns("reset_qc"), "Reset to defaults"),
                        if (!is.null(edit_code)) actionButton(ns("edit_r"), "Edit as R")
                    ),
                    uiOutput(ns("status_alert")),
                    tags$span(class = "visually-hidden", textOutput(ns("status")))
                ),
                tagList(
                    uiOutput(ns("preview_banner")),
                    tags$p(class = "studio-muted small mb-2", textOutput(ns("preview"), inline = TRUE)),
                    uiOutput(ns("next_step_ui")),
                    studio_figure(ns, "distributions", "QC distributions",
                        "Detected genes and counts are shown on a log10 scale with readable linear tick marks. Shaded tails fall outside your cutoffs. Mitochondrial percentages use the share of counts from MT-/mt- genes.",
                        height = 560, downloads = figure_exports(ns, c(PNG = "qc_png", PDF = "qc_pdf", SVG = "qc_svg")),
                        edit = !is.null(edit_code)),
                    tags$details(class = "studio-plot-settings", tags$summary("Figure appearance"),
                        guided_numeric(ns("qc_bins"), "Histogram bins", parameter_default("qc_bins"), min = 5, max = 100, step = 1),
                        guided_select(ns("qc_color"), "Color", c("Indigo", "Teal", "Gray"))),
                    tags$div(class = "actions",
                        downloadButton(ns("download"), "Download QC preview CSV")
                    ),
                    qc_comparison_ui(ns, sample)
                )
            )
        })

        excluded_genes <- reactive(parse_gene_list(input$excluded_genes))
        metrics <- reactive({
            scRNAStudio::qc_metrics(
                req(project())$sample,
                excluded_genes = excluded_genes(),
                filters = selected_filters(),
                exclude_non_sample = isTRUE(input$exclude_non_sample),
                exclude = exclusions$values()
            )
        })

        matrix_slice <- reactive({
            counts <- req(project())$sample$counts
            start <- input$first_barcode %||% 1
            validate(need(is.finite(start) && start == trunc(start) && start >= 1 && start <= ncol(counts),
                          "Enter a barcode column number within the count matrix."))
            genes <- parse_gene_list(input$matrix_genes)
            if (!length(genes)) genes <- utils::head(rownames(counts), 8)
            validate(need(length(genes) <= 8L, "Enter up to eight gene names."))
            absent <- setdiff(genes, rownames(counts))
            validate(need(!length(absent), paste("Genes absent from the raw matrix:", paste(absent, collapse = ", "))))
            columns <- seq.int(start, min(start + 7, ncol(counts)))
            as.matrix(counts[genes, columns, drop = FALSE])
        })
        output$matrix_slice <- DT::renderDT(studio_table(matrix_slice(), rownames = TRUE, filter = "none"))

        optional_maximum <- function(value) {
            if (is.null(value) || is.na(value)) Inf else value
        }
        settings <- reactive({
            ex <- exclusions$values()
            c(list(filters = selected_filters(),
                   min_features = req(input$min_features), max_features = optional_maximum(input$max_features),
                   min_counts = req(input$min_counts), max_counts = optional_maximum(input$max_counts),
                   max_mito = req(input$max_mito)),
              if (isTRUE(input$mito_strict)) list(mito_strict = TRUE),
              if (length(excluded_genes())) list(excluded_genes = excluded_genes()),
              if (isTRUE(input$exclude_non_sample)) list(exclude_non_sample = TRUE),
              if (length(ex)) list(exclude = ex))
        })
        observeEvent(input$edit_r, {
            if (!is.null(edit_code)) edit_code("qc", settings())
        })
        preview <- reactive({
            values <- settings()
            values$filters <- values$excluded_genes <- values$exclude_non_sample <- values$exclude <- NULL
            wells <- metrics()
            tryCatch(do.call(scRNAStudio::filter_qc, c(list(metrics = wells), values)),
                     error = function(e) conditionMessage(e))
        })

        output$preview <- renderText({
            wells <- preview()
            if (is.character(wells)) return(wells)
            retained <- sum(wells$retained)
            sprintf("Preview retains %s of %s wells or cells.%s%s", retained, nrow(wells),
                    if (!is.null(wells$marker_excluded)) {
                        sprintf(" Exclusion genes are detected in %s cells.", sum(wells$marker_excluded))
                    } else "",
                    if (retained) "" else " Adjust the filters before applying.")
        })

        output$preview_banner <- renderUI({
            wells <- preview()
            if (is.character(wells)) return(studio_alert("danger", "Invalid QC threshold", tags$p(wells)))
            n_total <- nrow(wells)
            retained <- sum(wells$retained)
            pct_keep <- if (n_total > 0L) 100 * retained / n_total else 0
            pct_drop <- 100 - pct_keep
            n_non_sample <- if (!is.null(wells$non_sample_excluded)) sum(wells$non_sample_excluded) else 0L

            type <- if (retained == 0L) "danger" else if (pct_drop > 40 || (retained == n_total && n_non_sample == 0L)) "warning" else "success"
            title <- if (retained == 0L) {
                "0 cells retained — relax thresholds before applying"
            } else if (pct_drop > 40) {
                sprintf("Retaining %s of %s cells (%.1f%% · %.1f%% dropped)",
                        format(retained, big.mark = ","), format(n_total, big.mark = ","), pct_keep, pct_drop)
            } else if (retained == n_total && n_non_sample == 0L) {
                sprintf("All %s cells retained (no filtering active)", format(n_total, big.mark = ","))
            } else {
                sprintf("Retaining %s of %s cells (%.1f%%)",
                        format(retained, big.mark = ","), format(n_total, big.mark = ","), pct_keep)
            }
            detail <- if (retained == n_total && n_non_sample == 0L) {
                "Choose a starter preset on the left or tighten minimum genes / maximum mitochondrial % to filter low-quality cells."
            } else if (pct_drop > 40) {
                "More than 40% of cells are dropped. Expand Compare QC filters below to verify retention across samples."
            } else if (n_non_sample > 0L) {
                sprintf("Includes %s wells excluded by Empty / Control / qc_exclude annotation.", format(n_non_sample, big.mark = ","))
            } else NULL
            studio_alert(type, title, if (!is.null(detail)) tags$p(detail))
        })

        output$next_step_ui <- renderUI({
            req(applied())
            if (!identical(applied(), settings())) return(NULL)
            studio_next_step("QC filters are applied. Continue to Well & Cell Filtering or jump directly to clustering:",
                studio_link("3. Well & Cell Filtering →", "cell_filter", class = "btn btn-sm btn-primary"),
                studio_link("4. Clustering & Markers", "cluster", class = "btn btn-sm btn-outline-secondary"),
                studio_link("Gene Counts", "counts", class = "btn btn-sm btn-outline-secondary"),
                studio_link("Population Gating", "population", class = "btn btn-sm btn-outline-secondary"))
        })

        qc_thresholds <- c(min_features = "min_features", max_features = "max_features",
                           min_counts = "min_counts", max_counts = "max_counts", max_mito = "max_mito")
        observeEvent(input$reset_qc, {
            cbs <- c(mito_strict = "mito_strict")
            if (any(c("well_type", "qc_exclude") %in% names(project()$sample$wells))) {
                cbs <- c(cbs, exclude_non_sample = "exclude_non_sample")
            }
            reset_parameter_defaults(session, qc_thresholds, checkboxes = cbs)
            updateSelectInput(session, "filter_column", selected = "")
            exclusions$reset()
            updateSelectizeInput(session, "excluded_genes",
                                 choices = c("", rownames(project()$sample$counts)),
                                 selected = character(), server = TRUE)
        })

        # QC Starter Presets
        apply_preset <- function(min_f, max_f, min_c, max_c, max_m) {
            updateNumericInput(session, "min_features", value = min_f)
            updateNumericInput(session, "max_features", value = if (is.finite(max_f)) max_f else "")
            updateNumericInput(session, "min_counts", value = min_c)
            updateNumericInput(session, "max_counts", value = if (is.finite(max_c)) max_c else "")
            updateNumericInput(session, "max_mito", value = max_m)
        }
        observeEvent(input$preset_10x, {
            m <- metrics()
            mito_ok <- any(is.finite(m$percent_mito))
            is_pbmc <- identical(project()$sample$name, "PBMC 3k")
            q99 <- ceiling(stats::quantile(m$detected_genes, 0.99, na.rm = TRUE))
            apply_preset(200, if (is_pbmc) 2500 else q99, 1, NA_real_, if (!mito_ok) 100 else if (is_pbmc) 5 else 10)
        })
        observeEvent(input$preset_plate, {
            m <- metrics()
            mito_ok <- any(is.finite(m$percent_mito))
            q99 <- ceiling(stats::quantile(m$detected_genes, 0.99, na.rm = TRUE))
            apply_preset(500, q99, 1, NA_real_, if (mito_ok) 10 else 100)
        })
        observeEvent(input$preset_pct, {
            b <- qc_data_driven_bounds(metrics(), "pct")
            apply_preset(b$min_features, b$max_features, b$min_counts, b$max_counts, b$max_mito)
        })
        observeEvent(input$preset_mad, {
            b <- qc_data_driven_bounds(metrics(), "mad")
            apply_preset(b$min_features, b$max_features, b$min_counts, b$max_counts, b$max_mito)
        })
        observeEvent(input$preset_none, apply_preset(1, NA_real_, 1, NA_real_, 100))
        observeEvent(input$ask_qc_cutoffs, {
            req(is.function(ask_ai))
            s <- settings()
            m <- metrics()
            mito_ok <- any(is.finite(m$percent_mito))
            ask_ai(
                parameter = "min_features",
                label = "Quality Control Cutoffs",
                question = sprintf(
                    "Based on this dataset's measured QC distributions (%d cells, %s, current cutoffs: min_features=%s, max_features=%s, min_counts=%s, max_counts=%s, max_mito=%s%%), suggest appropriate min/max gene, count, and mitochondrial cutoffs and explain the tradeoff.",
                    nrow(m),
                    if (mito_ok) "mitochondrial counts present" else "no mitochondrial genes detected",
                    s$min_features, if (is.finite(s$max_features)) s$max_features else "Inf",
                    s$min_counts, if (is.finite(s$max_counts)) s$max_counts else "Inf",
                    s$max_mito
                )
            )
        }, ignoreInit = TRUE)

        quantiles <- reactive({
            wells <- metrics()
            fields <- c("detected_genes", "total_counts", "percent_mito")
            stats::setNames(lapply(fields, function(field) {
                values <- wells[[field]][is.finite(wells[[field]])]
                if (length(values)) stats::quantile(values, c(.05, .5, .95), names = FALSE)
            }), fields)
        })
        cutoff_suggestions <- list(
            low_genes = list(metric = "detected_genes", percentile = 1L, field = "min_features", label = "Set minimum to 5th percentile", round = ceiling),
            high_genes = list(metric = "detected_genes", percentile = 3L, field = "max_features", label = "Set maximum to 95th percentile", round = floor),
            low_counts = list(metric = "total_counts", percentile = 1L, field = "min_counts", label = "Set minimum to 5th percentile", round = ceiling),
            high_counts = list(metric = "total_counts", percentile = 3L, field = "max_counts", label = "Set maximum to 95th percentile", round = floor),
            high_mito = list(metric = "percent_mito", percentile = 3L, field = "max_mito", label = "Set maximum to 95th percentile", round = function(x) round(x, 2L))
        )
        lapply(names(cutoff_suggestions), function(id) {
            suggestion <- cutoff_suggestions[[id]]
            observeEvent(input[[id]], {
                value <- req(quantiles()[[suggestion$metric]])[suggestion$percentile]
                updateNumericInput(session, suggestion$field, value = suggestion$round(value))
            })
        })
        output$quantiles <- renderUI({
            values <- quantiles()
            labels <- c(detected_genes = "Detected genes", total_counts = "Raw counts", percent_mito = "Mitochondrial %")
            tags$details(tags$summary("Dataset percentiles & quick-fill"),
                tags$p("5th · median · 95th"),
                tags$dl(lapply(names(labels), function(field) {
                    current <- values[[field]]
                    ids <- names(Filter(function(suggestion) identical(suggestion$metric, field), cutoff_suggestions))
                    tagList(tags$dt(labels[[field]]), tags$dd(
                        if (is.null(current)) "Unavailable" else paste(round(current, 2), collapse = " · "),
                        if (length(current)) tags$div(class = "qc-percentile-actions", lapply(ids, function(id) {
                            suggestion <- cutoff_suggestions[[id]]
                            actionButton(ns(id), suggestion$label, class = "btn-sm")
                        }))
                    ))
                }))
            )
        })

        draw_distributions <- function() {
            wells <- metrics()
            validate(need(nrow(wells) > 0L, "This selection has no wells or cells."))
            bins <- input$qc_bins %||% parameter_default("qc_bins")
            validate(need(is.finite(bins) && bins >= 5 && bins <= 100 && bins == trunc(bins),
                          "Choose a whole number of histogram bins from 5 to 100."))
            mito_available <- any(is.finite(wells$percent_mito))
            old <- graphics::par(mfrow = c(if (mito_available) 3L else 2L, 1L), mar = c(3.4, 4, 2.2, 1))
            on.exit(graphics::par(old))
            limits <- settings()
            colors <- switch(input$qc_color %||% "Indigo",
                             Teal = c("#66ad9e", "#065747"), Gray = c("#9b9b9b", "#363636"),
                             c("#a99ae8", "#4130a9"))
            shade_col <- grDevices::adjustcolor("#d9534f", alpha.f = 0.14)

            distribution <- function(raw_values, title, label, cutoffs, is_log10 = TRUE) {
                vals <- if (is_log10) log10(1 + raw_values) else raw_values
                vals <- vals[is.finite(vals)]
                h <- graphics::hist(vals, main = title, xlab = label, ylab = "Cells", breaks = bins,
                                    col = colors[[1L]], border = "white", xaxt = if (is_log10) "n" else "s")
                usr <- graphics::par("usr")
                min_cut <- if (length(cutoffs) == 2L) cutoffs[1L] else -Inf
                max_cut <- if (length(cutoffs) == 2L) cutoffs[2L] else cutoffs[1L]
                if (is.finite(min_cut) && min_cut > usr[1L]) {
                    graphics::rect(usr[1L], usr[3L], min(min_cut, usr[2L]), usr[4L], col = shade_col, border = NA)
                }
                if (is.finite(max_cut) && max_cut < usr[2L]) {
                    graphics::rect(max(max_cut, usr[1L]), usr[3L], usr[2L], usr[4L], col = shade_col, border = NA)
                }
                graphics::hist(vals, breaks = h$breaks, col = colors[[1L]], border = "white", add = TRUE)
                inside <- cutoffs[is.finite(cutoffs) & cutoffs >= usr[1L] & cutoffs <= usr[2L]]
                graphics::abline(v = inside, lty = 2L, lwd = 2L, col = colors[[2L]])
                if (is_log10) {
                    candidates <- c(0, 5, 10, 25, 50, 100, 200, 500, 1000, 2500, 5000, 10000, 25000, 50000, 100000, 250000, 1000000)
                    cand_x <- log10(1 + candidates)
                    keep <- cand_x >= usr[1L] & cand_x <= usr[2L]
                    if (sum(keep) >= 2L) {
                        fmt <- function(v) ifelse(v >= 1e6, paste0(v / 1e6, "M"),
                                                  ifelse(v >= 1000, paste0(v / 1000, "k"), as.character(v)))
                        graphics::axis(1L, at = cand_x[keep], labels = fmt(candidates[keep]))
                    } else {
                        ticks <- pretty(usr[1L:2L])
                        raw_lbl <- round(pmax(0, 10^ticks - 1))
                        graphics::axis(1L, at = ticks, labels = format(raw_lbl, big.mark = ",", trim = TRUE))
                    }
                }
            }
            distribution(wells$detected_genes, "Detected genes", "Detected genes (log10 scale)",
                         log10(1 + c(limits$min_features, limits$max_features)), is_log10 = TRUE)
            distribution(wells$total_counts, "Raw counts", "Raw counts (log10 scale)",
                         log10(1 + c(limits$min_counts, limits$max_counts)), is_log10 = TRUE)
            if (mito_available) distribution(wells$percent_mito, "Mitochondrial counts", "Percent (%)",
                                               limits$max_mito, is_log10 = FALSE)
        }
        output$distributions <- renderPlot(draw_distributions())
        qc_devices <- list(png = function(file, width, height) grDevices::png(file, width, height, units = "in", res = 300),
                           pdf = grDevices::pdf, svg = grDevices::svg)
        for (format in names(qc_devices)) local({
            extension <- format
            output[[paste0("qc_", extension)]] <- downloadHandler(paste0("qc-distributions.", extension), function(file) {
                size <- export_plot_size(input, "distributions", c(width = 9, height = 7))
                qc_devices[[extension]](file, width = size[["width"]], height = size[["height"]])
                on.exit(grDevices::dev.off())
                draw_distributions()
            })
        })

        observeEvent(input$apply, {
            wells <- preview()
            req(is.data.frame(wells), any(wells$retained))
            applied(settings())
        })
        output$status <- renderText({
            current <- applied()
            if (is.null(current)) return("No QC filters applied.")
            if (identical(current, settings())) return("The preview matches the applied filters.")
            "The preview has changed. Apply the filters to use it for downstream analysis."
        })
        output$status_alert <- renderUI({
            current <- applied()
            if (is.null(current)) {
                return(studio_alert("info", NULL, tags$p("No QC filters applied yet. Adjust thresholds or presets, then click Apply QC filters.")))
            }
            if (identical(current, settings())) {
                return(studio_alert("success", NULL, tags$p("The preview matches the applied QC filters.")))
            }
            studio_alert("warning", NULL, tags$p("The preview has changed. Apply QC filters to use it for downstream analysis."))
        })
        output$download <- downloadHandler("quality-control-preview.csv", function(file) {
            wells <- preview()
            req(is.data.frame(wells))
            utils::write.csv(wells, file, row.names = FALSE, na = "")
        })
        qc_comparison_server(input, output, session, project, settings, preview, profiles)
        applied
    })
}
