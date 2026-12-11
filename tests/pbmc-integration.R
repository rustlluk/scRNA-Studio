library(scRNAStudio)

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, file.exists(args[[1L]]))
demo_path <- file.path("demo", "pbmc3k")
project <- read_count_folder(demo_path)
reference <- read_integration_reference(args[[1L]])
stopifnot(ncol(project$counts) == 2700L, ncol(reference$counts) == 1222L)

project_qc <- list(min_features = 201, max_features = 2499, min_counts = 1,
                   max_counts = Inf, max_mito = 5, mito_strict = TRUE)
reference_qc <- list(min_features = 201, max_features = 5000, min_counts = 1,
                     max_counts = Inf, max_mito = 10)
seed <- 42L
features <- 1000L
anchor_pcs <- 1:15
pcs <- 1:10

options(future.rng.onMisuse = "error")
run_integration <- function() integrate_reference(project, reference, project_qc, reference_qc,
    features = features, anchor_dimensions = length(anchor_pcs), dimensions = length(pcs),
    k_anchor = 5L, k_weight = 50L, neighbors = 30L, min_dist = .3, resolution = .5, seed = seed,
    progress = message)

set.seed(1001L)
before <- .Random.seed
actual <- run_integration()
stopifnot(identical(before, .Random.seed))
set.seed(2002L)
before <- .Random.seed
replay <- run_integration()
stopifnot(identical(before, .Random.seed),
          identical(colnames(actual), colnames(replay)),
          identical(SeuratObject::Idents(actual), SeuratObject::Idents(replay)))
for (reduction in c("pca", "umap")) {
    stopifnot(isTRUE(all.equal(SeuratObject::Embeddings(actual, reduction),
                               SeuratObject::Embeddings(replay, reduction))))
}
rm(replay)
cat("Passed fixed-seed replay and caller RNG restoration.\n")

# Repeat the published anchor workflow directly from the two 10x count matrices.
direct_batch <- function(counts, prefix, qc) {
    detected <- Matrix::colSums(counts > 0)
    raw <- Seurat::CreateSeuratObject(counts, min.cells = 0)
    mito <- Seurat::PercentageFeatureSet(raw, pattern = "^MT-")
    pass_mito <- if (isTRUE(qc$mito_strict)) mito < qc$max_mito else mito <= qc$max_mito
    kept <- detected >= qc$min_features & detected <= qc$max_features & pass_mito
    batch <- Seurat::CreateSeuratObject(counts[, kept, drop = FALSE], min.cells = 0)
    batch <- SeuratObject::RenameCells(batch, add.cell.id = prefix)
    batch <- Seurat::NormalizeData(batch, verbose = FALSE)
    Seurat::FindVariableFeatures(batch, nfeatures = features, verbose = FALSE)
}

set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
demo_counts <- local({
    matrix_file <- gzfile(file.path(demo_path, "matrix.mtx.gz"))
    counts <- methods::as(Matrix::readMM(matrix_file), "CsparseMatrix")
    genes <- utils::read.delim(file.path(demo_path, "genes.tsv.gz"), header = FALSE)
    barcodes <- readLines(gzfile(file.path(demo_path, "barcodes.tsv.gz")))
    dimnames(counts) <- list(make.unique(genes[[2L]]), barcodes)
    counts
})
batches <- list(direct_batch(demo_counts, "project", project_qc),
                direct_batch(Seurat::Read10X_h5(args[[1L]]), "reference", reference_qc))
selected <- Seurat::SelectIntegrationFeatures(batches, nfeatures = features, verbose = FALSE)
anchors <- Seurat::FindIntegrationAnchors(batches, reference = 2L, anchor.features = selected,
    dims = anchor_pcs, k.anchor = 5L, verbose = FALSE)
expected <- suppressMessages(Seurat::IntegrateData(anchors, dims = anchor_pcs, k.weight = 50L, verbose = TRUE))
if (inherits(expected[["RNA"]], "Assay5")) expected <- SeuratObject::JoinLayers(expected, assay = "RNA")
SeuratObject::DefaultAssay(expected) <- "integrated"
expected <- Seurat::ScaleData(expected, features = selected, verbose = FALSE)
expected <- Seurat::RunPCA(expected, features = selected, npcs = 50, seed.use = seed, verbose = FALSE)
expected <- Seurat::FindNeighbors(expected, dims = pcs, k.param = 20, verbose = FALSE)
expected <- Seurat::FindClusters(expected, resolution = .5, random.seed = seed, verbose = FALSE)
expected <- Seurat::RunUMAP(expected, dims = pcs, n.neighbors = 30, min.dist = .3, seed.use = seed, verbose = FALSE)

stopifnot(identical(colnames(actual), colnames(expected)),
          identical(SeuratObject::Idents(actual), SeuratObject::Idents(expected)),
          isTRUE(all.equal(SeuratObject::Embeddings(actual, "pca"), SeuratObject::Embeddings(expected, "pca"))),
          isTRUE(all.equal(SeuratObject::Embeddings(actual, "umap"), SeuratObject::Embeddings(expected, "umap"))))
cluster <- names(sort(table(SeuratObject::Idents(expected)), decreasing = TRUE))[1L]
markers <- function(object) Seurat::FindMarkers(object, ident.1 = cluster, assay = "RNA", verbose = FALSE)
stopifnot(isTRUE(all.equal(markers(actual), markers(expected))))
cat(sprintf("Passed two-sample PBMC integration benchmark (%d cells, %d clusters).\n",
            ncol(actual), nlevels(SeuratObject::Idents(actual))))
