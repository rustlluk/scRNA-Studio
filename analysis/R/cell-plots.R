utils::globalVariables(c(".data", "cells", "pct", "x", "y"))

plot_population_cells <- function(sample, wells, population) {
    if (is.null(population)) return(wells)
    if (!is.list(population)) stop("Choose a completed population gate.", call. = FALSE)
    gate <- do.call(query_population, c(list(sample = sample), population))$wells
    intersect(wells, gate$well[gate$matched %in% TRUE])
}

plot_numeric_metadata <- function(metadata) {
    values <- lapply(metadata, function(column) {
        column <- trimws(as.character(column))
        use <- !is.na(column) & nzchar(column)
        numeric <- suppressWarnings(as.numeric(column))
        if (any(use) && all(is.finite(numeric[use]))) numeric
    })
    as.data.frame(Filter(Negate(is.null), values), check.names = FALSE)
}

plot_cell_source <- function(sample, source, object, include_values = TRUE) {
    cells <- sample$wells$well
    metadata <- sample$wells[, setdiff(names(sample$wells), c("well", "barcode")), drop = FALSE]
    values <- NULL
    axes <- character()
    if (source == "expression") {
        axes <- rownames(sample$counts)
    } else if (source == "qc") {
        axes <- c("detected_genes", "total_counts", "percent_mito")
        if (include_values) values <- qc_metrics(sample)[, axes, drop = FALSE]
    } else if (source == "metadata") {
        values <- plot_numeric_metadata(metadata)
        axes <- names(values)
    } else {
        if (!inherits(object, "Seurat")) {
            stop("Finish the selected analysis before plotting its coordinates.", call. = FALSE)
        }
        cells <- colnames(object)
        metadata <- object[[]][cells, , drop = FALSE]
        reductions <- intersect(c("umap", "pca"), SeuratObject::Reductions(object))
        values <- do.call(cbind, lapply(reductions, function(reduction) {
            coordinates <- SeuratObject::Embeddings(object, reduction)
            coordinates[match(cells, rownames(coordinates)), , drop = FALSE]
        }))
        axes <- colnames(values)
    }
    list(cells = cells, groups = names(metadata), axes = axes, metadata = metadata, values = values)
}

#' List fields available for a cell plot
#'
#' @param sample Imported count sample.
#' @param source One of `"qc"`, `"expression"`, `"metadata"`, `"clustering"`, or `"integration"`.
#' @param object Optional Seurat checkpoint for the clustering or integration source.
#' @return Available numeric axes and grouping fields.
#' @export
cell_plot_fields <- function(sample, source, object = NULL) {
    source <- match.arg(source, c("qc", "expression", "metadata", "clustering", "integration"))
    plot_cell_source(sample, source, object, include_values = FALSE)[c("axes", "groups")]
}

cell_plot_discrete_scale <- function(palette = "viridis_d", aesthetic = c("color", "fill"), n = 1L) {
    aesthetic <- match.arg(aesthetic)
    pal <- as.character(palette %||% "viridis_d")
    if (pal == "okabe_ito") {
        cols <- if (n <= 8L) unname(grDevices::palette.colors(n, "Okabe-Ito")) else grDevices::hcl.colors(n, "Dark 3")
        return(if (aesthetic == "fill") ggplot2::scale_fill_manual(values = cols) else ggplot2::scale_color_manual(values = cols))
    }
    if (pal == "dark2") {
        cols <- grDevices::hcl.colors(max(1L, n), "Dark 2")
        return(if (aesthetic == "fill") ggplot2::scale_fill_manual(values = cols) else ggplot2::scale_color_manual(values = cols))
    }
    opt <- switch(pal, cividis_d = "E", magma_d = "A", plasma_d = "C", "D")
    if (aesthetic == "fill") {
        ggplot2::scale_fill_viridis_d(option = opt, end = 0.88)
    } else {
        ggplot2::scale_color_viridis_d(option = opt, end = 0.88)
    }
}

#' Build a plot from project data
#'
#' @param sample Imported count sample.
#' @param settings Plot type, data source, axes, grouping field, optional QC/population settings,
#'   and optional appearance settings (title, subtitle, labels, theme, colors, bins, point size/alpha).
#' @param object Optional Seurat checkpoint for the clustering or integration source.
#' @return The plot, its input table, and the number of cells plotted.
#' @export
build_cell_plot <- function(sample, settings, object = NULL) {
    type <- match.arg(settings$type, c("histogram", "violin", "box", "scatter", "bar"))
    source <- match.arg(settings$source, c("qc", "expression", "metadata", "clustering", "integration"))
    data <- plot_cell_source(sample, source, object)
    ex <- if (is.null(settings$exclude)) list() else settings$exclude
    selected <- if (source == "integration") data$cells else
        plot_population_cells(sample, population_scope(sample, qc = settings$qc, exclude = ex)$well, settings$population)
    rows <- which(data$cells %in% selected)
    if (!length(rows)) stop("No cells match the selected data and filters.", call. = FALSE)
    group <- settings$group
    if (length(group) != 1L || is.na(group) || (nzchar(group) && !group %in% data$groups)) {
        stop("Choose a grouping field available in these data.", call. = FALSE)
    }
    by <- if (nzchar(group)) as.character(data$metadata[[group]][rows]) else rep("All cells", length(rows))
    missing <- is.na(by) | !nzchar(by)
    by[missing] <- utils::tail(make.unique(c(unique(by[!missing]), "Unassigned")), 1L)

    # Appearance settings with backward-compatible defaults
    theme_name <- settings$theme_name %||% "minimal"
    axis_size <- suppressWarnings(as.numeric(settings$axis_size %||% 10))
    if (!is.finite(axis_size) || axis_size < 6 || axis_size > 24) axis_size <- 10
    legend_pos <- as.character(settings$legend_position %||% "right")
    if (!legend_pos %in% c("right", "bottom", "top", "left", "none")) legend_pos <- "right"
    fill_color <- trimws(as.character(settings$fill_color %||% "#5946ce"))
    if (!nzchar(fill_color)) fill_color <- "#5946ce"
    palette <- as.character(settings$palette %||% "viridis_d")
    title_txt <- trimws(as.character(settings$title %||% ""))
    subtitle_txt <- trimws(as.character(settings$subtitle %||% ""))
    x_lab_custom <- trimws(as.character(settings$x_lab %||% ""))
    y_lab_custom <- trimws(as.character(settings$y_lab %||% ""))
    legend_lab_custom <- trimws(as.character(settings$legend_lab %||% ""))

    apply_common_theme <- function(p, default_x_angle = 0) {
        ang <- suppressWarnings(as.numeric(settings$x_angle %||% default_x_angle))
        if (!is.finite(ang)) ang <- default_x_angle
        p <- p + studio_ggplot_theme(theme_name) +
            ggplot2::theme(
                axis.text = ggplot2::element_text(size = axis_size),
                legend.position = legend_pos
            )
        if (ang != 0) {
            p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(
                angle = ang, hjust = 1, vjust = if (ang == 90) 0.5 else 1
            ))
        }
        extra_labs <- list()
        if (nzchar(title_txt)) extra_labs$title <- title_txt
        if (nzchar(subtitle_txt)) extra_labs$subtitle <- subtitle_txt
        if (length(extra_labs)) p <- p + do.call(ggplot2::labs, extra_labs)
        p
    }

    if (type == "bar") {
        counts <- sort(table(by), decreasing = TRUE)
        total_n <- sum(counts)
        values <- data.frame(
            group = names(counts),
            cells = as.integer(counts),
            pct = round(100 * as.numeric(counts) / max(1, total_n), 2L),
            stringsAsFactors = FALSE
        )
        show_pct <- isTRUE(settings$bar_percent)
        y_var <- if (show_pct) "pct" else "cells"
        x_t <- if (nzchar(x_lab_custom)) x_lab_custom else if (nzchar(group)) group else NULL
        y_t <- if (nzchar(y_lab_custom)) y_lab_custom else if (show_pct) "Cells (%)" else "Cells"
        plot <- ggplot2::ggplot(values, ggplot2::aes(x = stats::reorder(group, .data[[y_var]]), y = .data[[y_var]])) +
            ggplot2::geom_col(fill = fill_color) + ggplot2::coord_flip() +
            ggplot2::labs(x = x_t, y = y_t)
        return(list(plot = apply_common_theme(plot, default_x_angle = 0),
                    table = values, cells = length(rows), omitted = 0L))
    }

    axes_needed <- if (type == "scatter") 2L else 1L
    fields <- c(settings$x, if (type == "scatter") settings$y)
    if (length(fields) != axes_needed || anyNA(fields) || any(!nzchar(fields))) {
        stop("Select a value for each plot axis.", call. = FALSE)
    }
    if (!all(fields %in% data$axes)) {
        stop("Choose axis values present in these data.", call. = FALSE)
    }
    numeric <- if (source == "expression") {
        expression_matrix(sample, data$cells[rows], fields, settings$layer)
    } else data$values[rows, , drop = FALSE]
    value <- function(field) if (source == "expression") as.numeric(numeric[field, ]) else
        as.numeric(numeric[, field])
    values <- data.frame(cell = data$cells[rows], group = by, x = value(fields[[1L]]))
    if (type == "scatter") values$y <- value(fields[[2L]])
    usable <- is.finite(values$x)
    if (type == "scatter") usable <- usable & is.finite(values$y)
    values <- values[usable, , drop = FALSE]
    if (!nrow(values)) stop("The selected fields have no finite values for these cells.", call. = FALSE)
    label <- function(field) switch(source, qc = switch(field, detected_genes = "Detected genes",
        total_counts = "Raw counts", percent_mito = "Mitochondrial (%)"),
        expression = paste0(field, if (identical(settings$layer, "counts")) " (raw counts)" else " (log-normalized)"), field)

    hist_bins <- suppressWarnings(as.integer(settings$hist_bins %||% 30L))
    if (!is.finite(hist_bins) || hist_bins < 5L || hist_bins > 200L) hist_bins <- 30L
    pt_size <- suppressWarnings(as.numeric(settings$point_size %||% 0.9))
    if (!is.finite(pt_size) || pt_size < 0.1 || pt_size > 10) pt_size <- 0.9
    pt_alpha <- suppressWarnings(as.numeric(settings$point_alpha %||% 0.65))
    if (!is.finite(pt_alpha) || pt_alpha < 0.05 || pt_alpha > 1) pt_alpha <- 0.65
    show_points <- isTRUE(settings$show_points)
    show_box <- if (is.null(settings$show_box)) TRUE else isTRUE(settings$show_box)
    n_groups <- length(unique(values$group))

    x_t <- if (nzchar(x_lab_custom)) x_lab_custom else NULL
    y_t <- if (nzchar(y_lab_custom)) y_lab_custom else NULL
    leg_t <- if (nzchar(legend_lab_custom)) legend_lab_custom else group

    plot <- switch(type,
        histogram = ggplot2::ggplot(values, ggplot2::aes(x = x)) +
            ggplot2::geom_histogram(bins = hist_bins, fill = fill_color, color = "white", linewidth = 0.2) +
            ggplot2::labs(x = x_t %||% label(fields[[1L]]), y = y_t %||% "Cells"),
        violin = {
            p <- if (nzchar(group) && palette != "single") {
                ggplot2::ggplot(values, ggplot2::aes(x = group, y = x, fill = group)) +
                    ggplot2::geom_violin(color = "#1f2937", linewidth = 0.35, alpha = 0.85, na.rm = TRUE,
                                         show.legend = FALSE) +
                    cell_plot_discrete_scale(palette, "fill", n_groups)
            } else {
                ggplot2::ggplot(values, ggplot2::aes(x = group, y = x)) +
                    ggplot2::geom_violin(fill = fill_color, color = "#1f2937", linewidth = 0.35, alpha = 0.55, na.rm = TRUE)
            }
            if (show_points) {
                p <- p + ggplot2::geom_jitter(width = 0.15, size = pt_size, alpha = min(0.5, pt_alpha), color = "#1f2937")
            }
            if (show_box) {
                p <- p + ggplot2::geom_boxplot(width = 0.14, outlier.shape = NA, fill = "white", color = "#1f2937")
            }
            p + ggplot2::labs(x = x_t %||% if (nzchar(group)) group else NULL, y = y_t %||% label(fields[[1L]]))
        },
        box = {
            p <- if (nzchar(group) && palette != "single") {
                ggplot2::ggplot(values, ggplot2::aes(x = group, y = x, fill = group)) +
                    ggplot2::geom_boxplot(color = "#1f2937", alpha = 0.8, show.legend = FALSE,
                                          outlier.shape = if (show_points) NA else 19) +
                    cell_plot_discrete_scale(palette, "fill", n_groups)
            } else {
                ggplot2::ggplot(values, ggplot2::aes(x = group, y = x)) +
                    ggplot2::geom_boxplot(fill = fill_color, color = "#1f2937", alpha = 0.65,
                                          outlier.shape = if (show_points) NA else 19)
            }
            if (show_points) {
                p <- p + ggplot2::geom_jitter(width = 0.15, size = pt_size, alpha = min(0.5, pt_alpha), color = "#1f2937")
            }
            p + ggplot2::labs(x = x_t %||% if (nzchar(group)) group else NULL, y = y_t %||% label(fields[[1L]]))
        },
        scatter = {
            p <- if (nzchar(group)) {
                ggplot2::ggplot(values, ggplot2::aes(x = x, y = y, color = group)) +
                    ggplot2::geom_point(size = pt_size, alpha = pt_alpha) +
                    cell_plot_discrete_scale(palette, "color", n_groups) +
                    ggplot2::labs(x = x_t %||% label(fields[[1L]]), y = y_t %||% label(fields[[2L]]), color = leg_t)
            } else {
                ggplot2::ggplot(values, ggplot2::aes(x = x, y = y)) +
                    ggplot2::geom_point(size = pt_size, alpha = pt_alpha, color = fill_color) +
                    ggplot2::labs(x = x_t %||% label(fields[[1L]]), y = y_t %||% label(fields[[2L]]))
            }
            p
        }
    )

    if (type == "histogram" && nzchar(group)) plot <- plot + ggplot2::facet_wrap(~group)
    if (isTRUE(settings$log_x) && type %in% c("histogram", "scatter")) {
        plot <- plot + ggplot2::scale_x_continuous(trans = "log1p")
    }
    if (isTRUE(settings$log_y) && type %in% c("violin", "box", "scatter")) {
        plot <- plot + ggplot2::scale_y_continuous(trans = "log1p")
    }

    default_ang <- if (type %in% c("violin", "box")) 35 else 0
    plot <- apply_common_theme(plot, default_x_angle = default_ang)

    names(values)[names(values) == "x"] <- "x_value"
    if (type == "scatter") names(values)[names(values) == "y"] <- "y_value"
    values$x_field <- fields[[1L]]
    if (type == "scatter") values$y_field <- fields[[2L]]
    list(plot = plot, table = values, cells = nrow(values), omitted = sum(!usable))
}
