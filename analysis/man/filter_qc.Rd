% Generated from roxygen2 comments in R/
\name{filter_qc}
\alias{filter_qc}
\title{Flag cells that pass QC thresholds}
\usage{
filter_qc(metrics, min_features = 1, max_features = Inf,
    min_counts = 1, max_counts = Inf, max_mito = 100, mito_strict = FALSE)
}
\arguments{
\item{metrics}{A cell metrics data frame from qc_metrics().}
\item{min_features, max_features}{Minimum and maximum genes detected per cell.}
\item{min_counts, max_counts}{Minimum and maximum total raw counts per cell.}
\item{max_mito}{Maximum mitochondrial percentage. A value of 100 disables this filter unless mito_strict is enabled.}
\item{mito_strict}{Use an exclusive mitochondrial upper bound.}
}
\value{The metrics with a logical retained column.}
\description{Flag cells that pass QC thresholds.}
