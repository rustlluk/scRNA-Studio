% Generated from roxygen2 comments in R/
\name{query_gene_counts}
\alias{query_gene_counts}
\title{Summarize gene detection across selected cells}
\usage{
query_gene_counts(sample, genes, threshold = 0, stage = "All", organ = "All",
    group_by = "", filters = list(), layer = "counts", qc = NULL,
    exclude = list())
}
\arguments{
\item{sample}{Imported count sample.}
\item{genes}{Gene names.}
\item{threshold}{Expression must exceed this nonnegative value.}
\item{stage, organ}{Optional filters for metadata in older checkpoints.}
\item{group_by}{Metadata column name, or an empty string for pooled counts.}
\item{filters}{Named list of allowed metadata values.}
\item{layer}{Counts or log-normalized data.}
\item{qc}{Optional QC settings to apply before counting.}
\item{exclude}{Named list of excluded metadata values (including \code{well} for specific cells/wells).}
}
\value{Summary and per-cell expression tables.}
\description{Summarize gene detection across selected cells.}
