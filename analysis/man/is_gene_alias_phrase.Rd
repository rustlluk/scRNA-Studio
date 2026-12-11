% Generated for scRNAStudio offline gene alias resolver
\name{is_gene_alias_phrase}
\alias{is_gene_alias_phrase}
\title{Check whether strings match known multi-word gene or protein aliases}
\usage{
is_gene_alias_phrase(text)
}
\arguments{
\item{text}{Character vector of candidate phrases.}
}
\value{Logical vector indicating whether each phrase is a known multi-word alias.}
\description{Check whether candidate multi-word strings match known protein or receptor aliases in the offline HGNC and MGI table.}
