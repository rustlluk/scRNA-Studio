\name{evaluate_cell_filter}
\alias{evaluate_cell_filter}
\title{Evaluate post-QC well and cell filter criteria with per-step reasons}
\usage{
evaluate_cell_filter(sample, qc = NULL, cell_filter = NULL)
}
\arguments{
\item{sample}{Imported count sample.}
\item{qc}{Optional applied QC settings.}
\item{cell_filter}{Optional post-QC well, metadata, and gene-expression filter settings.}
}
\value{
A list with per-cell retention flags, reason breakdowns, and counts.
}
\description{
Evaluate post-QC well and cell filter criteria with per-step reasons
}
