\name{qc_metrics}
\alias{qc_metrics}
\title{Calculate cell quality-control metrics}
\usage{
qc_metrics(
  sample,
  stage = "All",
  organ = "All",
  excluded_genes = character(),
  filters = list(),
  exclude_non_sample = FALSE,
  exclude = list(),
  gene_filter = NULL
)
}
\arguments{
\item{sample}{Imported count sample.}
\item{stage, organ}{Optional filters for metadata in older checkpoints.}
\item{excluded_genes}{Genes whose detection flags a cell for exclusion.}
\item{filters}{Named list of allowed metadata values.}
\item{exclude_non_sample}{Flag cells marked Empty, Blank, Control, or qc_exclude for exclusion.}
\item{exclude}{Named list of excluded metadata values (including \code{well} for specific cells/wells).}
\item{gene_filter}{Optional post-QC gene expression filter settings.}
}
\value{
A data frame of selected cells and their detected genes, raw counts, and mitochondrial percentage.
}
\description{
Calculate cell quality-control metrics
}
