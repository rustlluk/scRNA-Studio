% Generated from roxygen2 comments in R/
\name{query_population}
\alias{query_population}
\title{Evaluate a boolean gene gate and summarize targets}
\usage{
query_population(sample, required = character(), any_of = character(),
    forbidden = character(), threshold = 0, stage = "All", organ = "All",
    expression_gene = "", receptors = character(), qc = NULL,
    missing = "Unresolved", label = "Population",
    group_by = "", filters = list(), layer = "counts",
    exclude = list())
}
\arguments{
\item{sample}{Imported count sample.}
\item{required, any_of, forbidden}{Genes for AND, OR, and NOT clauses.}
\item{threshold}{Expression must exceed this nonnegative value.}
\item{stage, organ}{Optional filters for metadata in older checkpoints.}
\item{expression_gene}{Optional gene to report with each cell.}
\item{receptors}{Optional target panel to quantify within the gate.}
\item{qc}{Optional applied QC settings.}
\item{missing}{How to handle unavailable genes in the rules.}
\item{label}{Population name.}
\item{group_by}{Metadata column name, or an empty string for pooled counts.}
\item{filters}{Named list of allowed metadata values.}
\item{layer}{Counts or log-normalized data.}
\item{exclude}{Named list of excluded metadata values (including \code{well} for specific cells/wells).}
}
\value{Summary and per-cell results with missing genes and group row indices.}
\description{Evaluate a boolean gene gate and summarize targets.}
