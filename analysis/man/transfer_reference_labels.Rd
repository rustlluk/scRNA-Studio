% Generated from roxygen2 comments in R/
\name{transfer_reference_labels}
\alias{transfer_reference_labels}
\title{Transfer cell-type labels and project query cells onto a labeled reference}
\usage{
transfer_reference_labels(sample, reference, ref_label_col,
    project_qc = NULL, reference_qc = NULL, reference_min_cells = 0L,
    features = 2000L, dims = 20L, k_anchor = 5L, k_weight = 50L, seed = 42L,
    progress = function(step) NULL, population = NULL, exclude = list())
}
\arguments{
\item{sample}{Imported project count sample (query).}
\item{reference}{Imported reference count sample containing label metadata.}
\item{ref_label_col}{Column name in \code{reference$wells} holding reference cell-type labels.}
\item{project_qc, reference_qc}{Optional separate QC settings for project and reference.}
\item{reference_min_cells}{Minimum reference cells expressing a gene.}
\item{features}{Number of variable genes selected on the reference.}
\item{dims}{Number of PCA dimensions used for transfer anchors and reference UMAP.}
\item{k_anchor, k_weight}{Anchor and weighting neighbor counts.}
\item{seed}{Positive random seed.}
\item{progress}{Callback receiving the current step.}
\item{population}{Optional completed Population Gating rule for project cells.}
\item{exclude}{Named list of excluded metadata values for project cells.}
}
\value{A list with \code{query}, \code{reference}, \code{predictions}, \code{summary}, and \code{settings}.}
\description{Runs \code{Seurat::FindTransferAnchors()} and \code{Seurat::MapQuery()} (with automatic fallback to \code{TransferData()}) to predict cell-type labels and projection coordinates for project cells.}
