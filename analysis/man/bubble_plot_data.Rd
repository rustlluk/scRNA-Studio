% Generated from roxygen2 comments in R/
\name{bubble_plot_data}
\alias{bubble_plot_data}
\title{Summarize gene detection and mean expression for a dot plot}
\usage{
bubble_plot_data(sample, genes, group_by = "", gates = NULL, filters = list(), qc = NULL,
    layer = "data", threshold = 0, overlap = "Unique cells",
    missing = "Unresolved", population = NULL, exclude = list())
}
\arguments{
\item{sample}{Imported count sample.}
\item{genes}{Features to plot.}
\item{group_by}{Metadata column name, or an empty string for pooled cells.}
\item{gates}{Named list of populations, each containing one or more boolean gate components.}
\item{filters}{Named list of allowed metadata values.}
\item{qc}{Optional applied QC settings.}
\item{layer}{Counts or log-normalized data.}
\item{threshold}{Expression must exceed this nonnegative value.}
\item{overlap}{Count cells once per population or once per matching component.}
\item{missing}{How to handle unavailable genes in gate rules.}
\item{population}{Optional completed Population Gating settings used to restrict the plotted cells.}
\item{exclude}{Named list of excluded metadata values (including \code{well} for specific cells/wells).}
}
\value{Plot values, including denominators and missing genes.}
\description{Summarize gene detection and mean expression for a dot plot.}
