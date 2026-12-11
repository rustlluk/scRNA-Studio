% Generated from roxygen2 comments in R/
\name{pseudobulk_de}
\alias{pseudobulk_de}
\title{Pseudobulk differential expression across biological replicates}
\usage{
pseudobulk_de(object, condition_col, group_a, group_b, replicate_col,
    cluster_col = NULL, cluster_value = NULL, min_cells_per_rep = 3L,
    test = c("t", "wilcox"), min_replicates = 2L, min_total_counts = 10L)
}
\arguments{
\item{object}{A clustered or annotated Seurat object with an RNA counts layer.}
\item{condition_col}{Metadata column containing the experimental condition.}
\item{group_a}{Name of the target / numerator condition in \code{condition_col}.}
\item{group_b}{Name of the reference / baseline condition in \code{condition_col}.}
\item{replicate_col}{Metadata column identifying biological replicates (e.g., \code{subject_id} or \code{sample}).}
\item{cluster_col}{Optional metadata column for subsetting to one cell type or cluster.}
\item{cluster_value}{Optional value in \code{cluster_col} to restrict the comparison to.}
\item{min_cells_per_rep}{Minimum cells required for a replicate to be included.}
\item{test}{Statistical test across replicate log2-CPM profiles: \code{"t"} (Welch t-test) or \code{"wilcox"}.}
\item{min_replicates}{Minimum qualifying replicates required in each condition (default \code{2L}).}
\item{min_total_counts}{Minimum summed raw counts across included replicates for a gene to be tested.}
}
\value{A list with \code{table} (ranked DE results), \code{replicates} (per-replicate cell and UMI summary), and \code{settings}.}
\description{Aggregates raw RNA counts per biological replicate using \code{Seurat::AggregateExpression()}, transforms replicate libraries to log2-CPM, and compares two conditions across replicate profiles.}
