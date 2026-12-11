% Generated from roxygen2 comments in R/
\name{plot_pseudobulk_volcano}
\alias{plot_pseudobulk_volcano}
\title{Plot a volcano plot for pseudobulk differential expression results}
\usage{
plot_pseudobulk_volcano(result, fdr_cutoff = 0.05, lfc_cutoff = 0.5,
    top_n = 12L, title = "")
}
\arguments{
\item{result}{Output list returned by \code{pseudobulk_de()}.}
\item{fdr_cutoff}{Adjusted p-value threshold for highlighting significant genes.}
\item{lfc_cutoff}{Absolute log2 fold-change threshold for highlighting genes.}
\item{top_n}{Number of top significant genes to label on the plot.}
\item{title}{Optional custom plot title.}
}
\value{A ggplot object.}
\description{Plot a volcano plot for pseudobulk differential expression results.}
