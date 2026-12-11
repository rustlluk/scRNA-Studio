% Generated for scRNAStudio offline gene description lookup
\name{describe_gene_symbols}
\alias{describe_gene_symbols}
\title{Look up official HGNC/MGI gene names, orthologs, and aliases offline}
\usage{
describe_gene_symbols(genes, species = NULL)
}
\arguments{
\item{genes}{Character vector of gene symbols, CD designations, or protein aliases.}
\item{species}{Optional species hint ("Human", "Mouse", or "Unknown").}
}
\value{Data frame with columns \code{query}, \code{human_symbol}, \code{mouse_symbol}, \code{name}, \code{cd}, and \code{aliases}.}
\description{Look up concise offline HGNC and MGI metadata (official gene name, Human/Mouse ortholog symbols, CD designation, and top aliases) for queried genes without network access.}
