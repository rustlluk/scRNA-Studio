% Generated for scRNAStudio offline gene alias resolver
\name{gene_alias_hints}
\alias{gene_alias_hints}
\title{Build searchable alias hint strings for matrix features}
\usage{
gene_alias_hints(features, species = NULL)
}
\arguments{
\item{features}{Character vector of gene symbols present in the count matrix.}
\item{species}{Optional species casing ("Human", "Mouse", or "Unknown"). When NULL, species casing is inferred from \code{features}.}
}
\value{Named character vector of concise alias hints aligned with \code{features}.}
\description{Build concise, searchable CD-marker and protein-alias hint strings aligned with the features in a count matrix.}
