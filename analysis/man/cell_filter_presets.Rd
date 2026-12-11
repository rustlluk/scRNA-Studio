\name{cell_filter_presets}
\alias{cell_filter_presets}
\title{Gene presets for post-QC well and cell filtering}
\usage{
cell_filter_presets(species = "Human", features = NULL)
}
\arguments{
\item{species}{Human or Mouse gene-symbol casing.}
\item{features}{Optional character vector of feature names from a count matrix to match against.}
}
\value{
A named list of filtering preset definitions (\code{label}, \code{description}, \code{genes}, \code{canonical_genes}, \code{mode}, \code{layer}, \code{threshold}).
}
\description{
Returns curated biological and technical gene sets (such as Y RNAs, Y-chromosome genes, hemoglobin, mitochondrial, ribosomal, stress, proliferation, and nuclear ambient transcripts) for post-QC filtering, optionally filtered to symbols present in a count matrix.
}
