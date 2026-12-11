% Generated from roxygen2 comments in R/
\name{read_integration_reference}
\alias{read_integration_reference}
\title{Read a reference count dataset}
\usage{
read_integration_reference(path)
}
\arguments{
\item{path}{A 10x folder, H5 file, CSV/TSV count table, or RDS containing a count matrix or a Seurat object with raw RNA counts.}
}
\value{A count sample. Split RNA count layers in a Seurat object are joined before reading.}
\description{Read a reference count dataset.}
