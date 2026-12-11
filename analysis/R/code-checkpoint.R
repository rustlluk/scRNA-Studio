#' Extract raw RNA counts from a Seurat object
#'
#' @param object A Seurat object with raw counts in its RNA assay.
#' @return The RNA count matrix. Split count layers are joined when needed.
#' @export
seurat_rna_counts <- function(object) {
    if (!inherits(object, "Seurat") || !"RNA" %in% SeuratObject::Assays(object)) {
        stop("The Seurat object needs an RNA assay with raw counts.", call. = FALSE)
    }
    layers <- SeuratObject::Layers(object[["RNA"]], search = "^counts($|\\.)")
    if (!length(layers)) stop("The RNA assay needs a raw counts layer.", call. = FALSE)
    if (length(layers) > 1L) {
        object <- SeuratObject::JoinLayers(object, assay = "RNA", layers = "counts", new = "counts")
        layers <- "counts"
    }
    SeuratObject::LayerData(object, assay = "RNA", layer = layers[[1L]])
}

#' Prepare a saved Seurat object for guided analysis
#'
#' @param object A Seurat object with raw RNA counts.
#' @param name Display name for the checkpoint.
#' @return A count sample containing the object's RNA counts and cell annotations.
#' @export
count_sample_from_seurat <- function(object, name) {
    input <- seurat_rna_counts(object)
    counts <- methods::as(methods::as(input, "dMatrix"), "CsparseMatrix")
    if (!inherits(counts, "generalMatrix")) counts <- methods::as(counts, "generalMatrix")
    sample <- count_sample(counts, name)
    sample$name <- name
    metadata <- object[[]][colnames(counts), , drop = FALSE]
    computed <- c("well", "detected_genes", "total_counts", "percent_mito", "marker_excluded",
                  "retained", "nCount_RNA", "nFeature_RNA", "orig.ident")
    metadata <- metadata[setdiff(names(metadata), computed)]
    for (column in names(metadata)) sample$wells[[column]] <- metadata[[column]]
    sample
}
