utils::globalVariables(c("bin", "color_value", "gene", "mean_expression", "percent", "population"))

studio_ggplot_theme <- function(theme_name = "minimal") {
    switch(as.character(theme_name %||% "minimal"),
        classic = ggplot2::theme_classic(),
        bw = ggplot2::theme_bw(),
        linedraw = ggplot2::theme_linedraw(),
        ggplot2::theme_minimal()
    )
}

#' Draw an scRNA Studio expression dot plot
#'
#' @param table Values returned in the table component of bubble_plot_data().
#' @param sizing Continuous dot areas or percentage bins.
#' @param bins Delimited upper limits for percentage bins ending at 100.
#' @param color_min,color_max Optional limits for expression colors.
#' @param flip Swap the population and gene axes.
#' @param cluster_order Order populations by similarity of mean expression.
#' @param cluster_genes Order genes by similarity across populations.
#' @param palette Color palette key ("D", "E", "A", "C", "G", "F", "grey_blue",
#'   "grey_red", "white_purple", "blue_white_red", "purple_white_teal", or "custom").
#' @param scale_mode "raw" for mean expression or "zscore" for per-gene Z-scores across groups.
#' @param dot_size Maximum dot size in millimeters.
#' @param axis_size Label size in points.
#' @param dot_stroke Logical; draw a crisp dark outline around each dot.
#' @param theme_name Base ggplot2 theme ("minimal", "classic", "bw", or "linedraw").
#' @param x_angle Rotation angle in degrees for x-axis tick labels (0, 45, or 90).
#' @param legend_position Legend placement ("right", "bottom", "top", or "none").
#' @param color_low,color_mid,color_high Custom hex colors used when `palette == "custom"`.
#' @param color_midpoint Optional numeric midpoint for diverging / 3-color scales.
#' @param title,subtitle,x_lab,y_lab,color_lab,size_lab Optional custom plot and legend labels.
#' @return A ggplot object.
#' @export
plot_expression_bubbles <- function(table, sizing = "Continuous", bins = "25, 50, 75, 100",
                                    color_min = NA_real_, color_max = NA_real_, flip = FALSE,
                                    cluster_order = FALSE, cluster_genes = FALSE,
                                    palette = "D", scale_mode = "raw",
                                    dot_size = 8, axis_size = 10, dot_stroke = FALSE,
                                    theme_name = "minimal", x_angle = 45, legend_position = "right",
                                    color_low = "#e5e7eb", color_mid = "", color_high = "#5946ce",
                                    color_midpoint = NA_real_,
                                    title = "", subtitle = "", x_lab = "", y_lab = "",
                                    color_lab = "", size_lab = "") {
    data <- table
    genes <- unique(data$gene)
    groups <- unique(data$population)

    # Optional per-gene Z-score scaling across groups
    use_zscore <- identical(scale_mode, "zscore")
    if (use_zscore) {
        data$color_value <- data$mean_expression
        for (g in genes) {
            idx <- which(data$gene == g)
            vals <- data$mean_expression[idx]
            fin <- is.finite(vals)
            if (sum(fin) >= 2L) {
                sd_v <- stats::sd(vals[fin])
                mu_v <- mean(vals[fin])
                data$color_value[idx[fin]] <- if (is.finite(sd_v) && sd_v > 0) (vals[fin] - mu_v) / sd_v else 0
            } else if (sum(fin) == 1L) {
                data$color_value[idx[fin]] <- 0
            }
        }
    } else {
        data$color_value <- data$mean_expression
    }

    # Build group x gene matrix aligned reliably by name for optional clustering
    if ((isTRUE(cluster_order) && length(groups) > 1L) || (isTRUE(cluster_genes) && length(genes) > 1L)) {
        mat <- matrix(NA_real_, nrow = length(groups), ncol = length(genes), dimnames = list(groups, genes))
        r_idx <- match(data$population, groups)
        c_idx <- match(data$gene, genes)
        ok_rc <- !is.na(r_idx) & !is.na(c_idx)
        mat[cbind(r_idx[ok_rc], c_idx[ok_rc])] <- data$color_value[ok_rc]
        if (isTRUE(cluster_order) && length(groups) > 1L) {
            cols_ok <- colSums(is.finite(mat)) == nrow(mat)
            if (any(cols_ok)) {
                groups <- groups[stats::hclust(stats::dist(mat[, cols_ok, drop = FALSE]))$order]
            }
        }
        if (isTRUE(cluster_genes) && length(genes) > 1L) {
            rows_ok <- rowSums(is.finite(mat)) == ncol(mat)
            if (any(rows_ok)) {
                genes <- genes[stats::hclust(stats::dist(t(mat[rows_ok, , drop = FALSE])))$order]
            }
        }
    }

    data$gene <- factor(data$gene, levels = genes)
    data$population <- factor(data$population, levels = rev(groups))
    plotted <- data[is.finite(data$percent) & data$percent > 0, , drop = FALSE]

    use_stroke <- isTRUE(dot_stroke)
    aes_base <- if (use_stroke) {
        ggplot2::aes(x = gene, y = population, fill = color_value)
    } else {
        ggplot2::aes(x = gene, y = population, color = color_value)
    }

    lim_vec <- c(color_min, color_max)
    mid_val <- if (is.finite(color_midpoint)) color_midpoint else if (use_zscore) 0 else {
        fin_vals <- plotted$color_value[is.finite(plotted$color_value)]
        if (length(fin_vals)) stats::median(fin_vals) else 0
    }
    build_color_scale <- function(aesthetic) {
        viridis_opts <- c("A", "B", "C", "D", "E", "F", "G", "H")
        pal <- as.character(palette %||% "D")
        if (pal %in% viridis_opts) {
            if (aesthetic == "fill") {
                return(ggplot2::scale_fill_viridis_c(option = pal, limits = lim_vec, oob = scales::squish))
            }
            return(ggplot2::scale_color_viridis_c(option = pal, limits = lim_vec, oob = scales::squish))
        }
        if (pal %in% c("grey_blue", "grey_red", "white_purple")) {
            cols <- switch(pal,
                grey_blue = c("#e5e7eb", "#1d4ed8"),
                grey_red = c("#e5e7eb", "#b91c1c"),
                white_purple = c("#f3f4f6", "#5946ce")
            )
            if (aesthetic == "fill") {
                return(ggplot2::scale_fill_gradient(low = cols[[1L]], high = cols[[2L]], limits = lim_vec, oob = scales::squish))
            }
            return(ggplot2::scale_color_gradient(low = cols[[1L]], high = cols[[2L]], limits = lim_vec, oob = scales::squish))
        }
        if (pal %in% c("blue_white_red", "purple_white_teal")) {
            cols <- switch(pal,
                blue_white_red = c("#2563eb", "#f8fafc", "#dc2626"),
                purple_white_teal = c("#6d28d9", "#f8fafc", "#0d9488")
            )
            if (aesthetic == "fill") {
                return(ggplot2::scale_fill_gradient2(low = cols[[1L]], mid = cols[[2L]], high = cols[[3L]],
                                                     midpoint = mid_val, limits = lim_vec, oob = scales::squish))
            }
            return(ggplot2::scale_color_gradient2(low = cols[[1L]], mid = cols[[2L]], high = cols[[3L]],
                                                  midpoint = mid_val, limits = lim_vec, oob = scales::squish))
        }
        # Custom 2- or 3-color gradient
        lo <- if (nzchar(trimws(color_low %||% ""))) trimws(color_low) else "#e5e7eb"
        hi <- if (nzchar(trimws(color_high %||% ""))) trimws(color_high) else "#5946ce"
        md <- trimws(color_mid %||% "")
        if (nzchar(md)) {
            if (aesthetic == "fill") {
                return(ggplot2::scale_fill_gradient2(low = lo, mid = md, high = hi,
                                                     midpoint = mid_val, limits = lim_vec, oob = scales::squish))
            }
            return(ggplot2::scale_color_gradient2(low = lo, mid = md, high = hi,
                                                  midpoint = mid_val, limits = lim_vec, oob = scales::squish))
        }
        if (aesthetic == "fill") {
            ggplot2::scale_fill_gradient(low = lo, high = hi, limits = lim_vec, oob = scales::squish)
        } else {
            ggplot2::scale_color_gradient(low = lo, high = hi, limits = lim_vec, oob = scales::squish)
        }
    }

    ang <- suppressWarnings(as.numeric(x_angle %||% 45))
    if (!is.finite(ang)) ang <- 45
    if (isTRUE(flip) && identical(ang, 45)) ang <- 0
    x_hjust <- if (ang == 0) 0.5 else 1
    x_vjust <- if (ang == 90) 0.5 else 1

    color_title <- if (nzchar(trimws(color_lab %||% ""))) color_lab else if (use_zscore) "Scaled expression (Z)" else "Mean expression"
    size_title <- if (nzchar(trimws(size_lab %||% ""))) size_lab else "Positive cells (%)"
    x_title <- if (nzchar(trimws(x_lab %||% ""))) x_lab else NULL
    y_title <- if (nzchar(trimws(y_lab %||% ""))) y_lab else NULL
    leg_pos <- as.character(legend_position %||% "right")
    if (!leg_pos %in% c("right", "bottom", "top", "left", "none")) leg_pos <- "right"

    labs_args <- list(x = x_title, y = y_title, size = size_title)
    if (use_stroke) labs_args$fill <- color_title else labs_args$color <- color_title
    if (nzchar(trimws(title %||% ""))) labs_args$title <- title
    if (nzchar(trimws(subtitle %||% ""))) labs_args$subtitle <- subtitle

    figure <- ggplot2::ggplot(plotted, aes_base) +
        ggplot2::scale_x_discrete(limits = genes) +
        ggplot2::scale_y_discrete(limits = rev(groups)) +
        build_color_scale(if (use_stroke) "fill" else "color") +
        studio_ggplot_theme(theme_name) +
        ggplot2::theme(
            axis.text = ggplot2::element_text(size = axis_size),
            axis.text.x = ggplot2::element_text(angle = ang, hjust = x_hjust, vjust = x_vjust),
            legend.position = leg_pos
        ) +
        do.call(ggplot2::labs, labs_args)

    if (identical(sizing, "Percentage bins")) {
        limits <- as.numeric(unlist(strsplit(trimws(bins), "[,;[:space:]]+"), use.names = FALSE))
        plotted$bin <- cut(plotted$percent, c(0, limits), labels = paste0("Up to ", limits, "%"))
        pt_layer <- if (use_stroke) {
            ggplot2::geom_point(data = plotted, ggplot2::aes(size = bin), shape = 21, color = "#1f2937", stroke = 0.45)
        } else {
            ggplot2::geom_point(data = plotted, ggplot2::aes(size = bin))
        }
        figure <- figure + pt_layer +
            ggplot2::scale_size_manual(values = seq(dot_size / 4, dot_size, length.out = length(limits)))
    } else {
        pt_layer <- if (use_stroke) {
            ggplot2::geom_point(ggplot2::aes(size = percent), shape = 21, color = "#1f2937", stroke = 0.45)
        } else {
            ggplot2::geom_point(ggplot2::aes(size = percent))
        }
        figure <- figure + pt_layer +
            ggplot2::scale_size_area(max_size = dot_size, limits = c(0, 100))
    }
    if (isTRUE(flip)) figure <- figure + ggplot2::coord_flip()
    figure
}
