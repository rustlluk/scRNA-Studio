% Generated from roxygen2 comments in R/
\name{integration_qc}
\alias{integration_qc}
\title{Preview QC for an integration dataset}
\usage{
integration_qc(sample, settings = NULL, min_cells = 0L)
}
\arguments{
\item{sample}{Imported count sample.}
\item{settings}{Optional QC configuration.}
\item{min_cells}{Minimum cells expressing a gene before evaluating cell metrics.}
}
\value{Cell metrics and retention flags.}
\description{Preview QC for an integration dataset.}
