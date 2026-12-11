% Generated from roxygen2 comments in R/
\name{evaluate_qc}
\alias{evaluate_qc}
\title{Evaluate a saved QC configuration}
\usage{
evaluate_qc(sample, settings)
}
\arguments{
\item{sample}{Imported count sample.}
\item{settings}{QC arguments including thresholds, metadata filters, exclusion genes, and optional skipping of unavailable mitochondrial metrics.}
}
\value{Cell metrics and retention flags, with a mito_filter_skipped attribute when applicable.}
\description{Evaluate a saved QC configuration.}
