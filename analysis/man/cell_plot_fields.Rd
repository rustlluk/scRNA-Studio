\name{cell_plot_fields}
\alias{cell_plot_fields}
\title{List fields available for a cell plot}
\usage{cell_plot_fields(sample, source, object = NULL)}
\arguments{
  \item{sample}{Imported count sample.}
  \item{source}{One of \code{"qc"}, \code{"expression"}, \code{"metadata"},
  \code{"clustering"}, or \code{"integration"}.}
  \item{object}{Optional Seurat checkpoint for clustering or integration.}
}
\value{A list of numeric axes and grouping field names.}
\description{Describe the columns available for a plot from the selected source.}
