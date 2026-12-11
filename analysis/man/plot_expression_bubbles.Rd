\name{plot_expression_bubbles}
\alias{plot_expression_bubbles}
\title{Draw an scRNA Studio expression dot plot}
\usage{
plot_expression_bubbles(table, sizing = "Continuous", bins = "25, 50, 75, 100",
    color_min = NA_real_, color_max = NA_real_, flip = FALSE, cluster_order = FALSE,
    cluster_genes = FALSE, palette = "D", scale_mode = "raw", dot_size = 8,
    axis_size = 10, dot_stroke = FALSE, theme_name = "minimal", x_angle = 45,
    legend_position = "right", color_low = "#e5e7eb", color_mid = "",
    color_high = "#5946ce", color_midpoint = NA_real_, title = "", subtitle = "",
    x_lab = "", y_lab = "", color_lab = "", size_lab = "")
}
\arguments{
\item{table}{Values returned in the table component of bubble_plot_data().}
\item{sizing}{Continuous dot areas or percentage bins.}
\item{bins}{Delimited upper limits for percentage bins ending at 100.}
\item{color_min, color_max}{Optional limits for expression colors.}
\item{flip}{Swap the population and gene axes.}
\item{cluster_order}{Order populations by similarity of expression.}
\item{cluster_genes}{Order genes by similarity across populations.}
\item{palette}{Color palette key (Viridis options, sequential, diverging, or \code{"custom"}).}
\item{scale_mode}{\code{"raw"} for mean expression or \code{"zscore"} for per-gene Z-scores.}
\item{dot_size}{Maximum dot size in millimeters.}
\item{axis_size}{Label size in points.}
\item{dot_stroke}{Logical; draw a dark outline around each dot.}
\item{theme_name}{Base ggplot2 theme (\code{"minimal"}, \code{"classic"}, \code{"bw"}, or \code{"linedraw"}).}
\item{x_angle}{Rotation angle in degrees for x-axis labels.}
\item{legend_position}{Legend placement (\code{"right"}, \code{"bottom"}, \code{"top"}, or \code{"none"}).}
\item{color_low, color_mid, color_high}{Custom hex colors when \code{palette == "custom"}.}
\item{color_midpoint}{Optional numeric midpoint for diverging or 3-color scales.}
\item{title, subtitle, x_lab, y_lab, color_lab, size_lab}{Optional custom plot, axis, and legend labels.}
}
\value{A ggplot object.}
\description{Draw a customizable scRNA Studio expression dot plot.}
