\name{build_cell_plot}
\alias{build_cell_plot}
\title{Build a plot from project data}
\usage{build_cell_plot(sample, settings, object = NULL)}
\arguments{
  \item{sample}{Imported count sample.}
  \item{settings}{Plot type, data source, axes, grouping field, and optional QC and population settings.}
  \item{object}{Optional Seurat checkpoint for clustering or integration.}
}
\value{The plot, its input table, the number of cells plotted, and the number omitted for unavailable values.}
\description{Draw a histogram, violin, box plot, scatter plot, or cell-count bar chart from project data.}
