% Generated from roxygen2 comments in R/
\name{cluster_sample}
\alias{cluster_sample}
\title{Cluster an imported sample after applying QC}
\usage{
cluster_sample(sample, qc, dimensions = 10L, variable_features = 2000L,
    resolution = 0.5, seed = 42L, progress = function(step) NULL,
    neighbors = 30L, min_dist = 0.3, pca_components = 30L, min_cells = 1L,
    cell_cycle = NULL, population = NULL, exclude = list(),
    normalization = "LogNormalize", batch_column = "",
    integration_method = "None")
}
\arguments{
\item{sample}{Imported count sample.}
\item{qc}{Applied QC settings.}
\item{dimensions}{Number of principal components to use in the graph and UMAP.}
\item{variable_features}{Number of genes to retain during variable feature selection.}
\item{resolution}{Cluster granularity passed to FindClusters().}
\item{seed}{Positive random seed.}
\item{progress}{Callback receiving the current analysis step.}
\item{neighbors}{Number of neighbors requested for UMAP.}
\item{min_dist}{UMAP minimum distance.}
\item{pca_components}{Number of principal components to compute.}
\item{min_cells}{Minimum retained cells expressing a gene.}
\item{cell_cycle}{Optional S and G2M gene lists, regression, PCA basis, scoring seed, and G0 percentile.}
\item{population}{Optional completed Population Gating settings used to restrict clustered cells.}
\item{exclude}{Named list of excluded metadata values (including \code{well} for specific cells/wells).}
\item{normalization}{Normalization workflow: \code{"LogNormalize"} (default) or \code{"SCTransform"}.}
\item{batch_column}{Optional metadata column identifying batches/samples for multi-batch \code{IntegrateLayers()}.}
\item{integration_method}{Multi-batch integration method when \code{batch_column} is set: \code{"None"}, \code{"CCA"}, or \code{"RPCA"}.}
}
\value{The normalized and clustered Seurat object with PCA and UMAP reductions.}
\description{Cluster an imported sample after applying QC.}
