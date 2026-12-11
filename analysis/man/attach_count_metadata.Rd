% Generated from roxygen2 comments in R/
\name{attach_count_metadata}
\alias{attach_count_metadata}
\title{Attach cell metadata from a delimited table}
\usage{
attach_count_metadata(sample, path)
}
\arguments{
\item{sample}{Imported count sample.}
\item{path}{CSV or tab-delimited file keyed by well, cell_id, barcode, or sample.}
}
\value{The sample with metadata aligned to the count matrix columns.}
\description{Attach cell metadata from a delimited table.}
