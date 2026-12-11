% Generated from roxygen2 comments in R/
\name{read_count_sample}
\alias{read_count_sample}
\title{Read a count sample}
\usage{
read_count_sample(path)
}
\arguments{
\item{path}{A 10x matrix folder, H5 file, CSV/TSV count table, or RDS containing a count matrix or a Seurat object with raw RNA counts.}
}
\value{A count sample containing sparse raw counts, feature and cell metadata, and source paths.}
\description{Read a count sample.}
