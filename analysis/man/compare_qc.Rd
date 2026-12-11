% Generated from roxygen2 comments in R/
\name{compare_qc}
\alias{compare_qc}
\title{Compare cell retention under two QC configurations}
\usage{
compare_qc(sample, filter_a, filter_b, group_by = "", genes = character(), gate = NULL)
}
\arguments{
\item{sample}{Imported count sample.}
\item{filter_a, filter_b}{QC settings as accepted by evaluate_qc().}
\item{group_by}{Optional metadata column for retention summaries.}
\item{genes}{Optional genes for detection summaries among retained cells.}
\item{gate}{Optional list of required, any_of, and forbidden genes.}
}
\value{Group retention, per-cell transitions, and optional detection results.}
\description{Compare cell retention under two QC configurations.}
