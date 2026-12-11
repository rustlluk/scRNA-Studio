% Generated from roxygen2 comments in R/
\name{integrate_reference}
\alias{integrate_reference}
\title{Integrate a sample and reference with CCA or RPCA anchors}
\usage{
integrate_reference(sample, reference, project_qc = NULL, reference_qc = NULL,
    reference_min_cells = 0L, features = 2000L, anchor_dimensions = 30L,
    dimensions = 15L, k_anchor = 10L, k_weight = 75L, resolution = 1,
    neighbors = 50L, min_dist = 0.5, seed = 42L, cycle_regression = "None",
    progress = function(step) NULL, population = NULL, exclude = list(),
    method = "cca")
}
\arguments{
\item{sample, reference}{Imported count samples.}
\item{project_qc, reference_qc}{Optional separate QC settings for each dataset.}
\item{reference_min_cells}{Minimum reference cells expressing a gene before cell QC.}
\item{features}{Number of shared features used for anchors.}
\item{anchor_dimensions}{Number of dimensions used for anchor finding.}
\item{dimensions}{Number of principal components used for joint clustering.}
\item{k_anchor, k_weight}{Anchor and weighting neighbor counts.}
\item{resolution}{Cluster granularity passed to FindClusters().}
\item{neighbors}{Number of neighbors requested for UMAP.}
\item{min_dist}{UMAP minimum distance.}
\item{seed}{Positive random seed, default 42. The query is mapped sequentially. The caller's random state and future plan are restored after integration.}
\item{cycle_regression}{Use Human or Mouse cell cycle scores for regression, or None.}
\item{progress}{Callback receiving the current analysis step.}
\item{population}{Optional completed Population Gating settings used to restrict project cells.}
\item{exclude}{Named list of excluded metadata values for project cells (including \code{well}).}
\item{method}{Anchor reduction method: \code{"cca"} (default) or \code{"rpca"} (faster reciprocal PCA).}
}
\value{Integrated Seurat object with joint UMAP, clusters, and RNA expression.}
\description{Integrate a sample and reference with CCA or RPCA anchors.}
