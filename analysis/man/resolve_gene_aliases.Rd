% Generated for scRNAStudio offline gene alias resolver
\name{resolve_gene_aliases}
\alias{resolve_gene_aliases}
\title{Resolve case mismatches, CD nomenclature, and protein aliases against matrix features}
\usage{
resolve_gene_aliases(genes, features, species = NULL)
}
\arguments{
\item{genes}{Character vector of queried gene symbols, CD markers, or protein names.}
\item{features}{Character vector of canonical gene symbols present in the count matrix.}
\item{species}{Optional species casing ("Human", "Mouse", or "Unknown"). When NULL, species casing is inferred from \code{features}.}
}
\value{Data frame with columns \code{query}, \code{match}, \code{kind}, and list-column \code{candidates}.}
\description{Resolve case mismatches, CD nomenclature, and protein aliases against matrix features using the bundled offline HGNC and MGI alias mapping.}
