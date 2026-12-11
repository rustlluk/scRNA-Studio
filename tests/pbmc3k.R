library(scRNAStudio)

sample <- read_count_folder(file.path("demo", "pbmc3k"))
stopifnot(identical(dim(sample$counts), c(32738L, 2700L)))

# Seurat's tutorial uses exclusive limits, translated to integer bounds for features.
settings <- list(min_features = 201, max_features = 2499, min_counts = 1, max_counts = Inf,
                 max_mito = 5, mito_strict = TRUE)
preview <- evaluate_qc(sample, settings)
seed <- 42L
app_cluster <- cluster_sample(sample, settings, dimensions = 10L, variable_features = 2000L, min_cells = 3L,
                              pca_components = 30L, resolution = 0.5, seed = seed)

# Direct Seurat pipeline with the same version, assay feature threshold, and analysis settings.
reference <- Seurat::CreateSeuratObject(sample$counts, min.cells = 3, min.features = 0)
mito <- Seurat::PercentageFeatureSet(
    Seurat::CreateSeuratObject(sample$counts, min.cells = 0), pattern = "^MT-"
)
detected <- Matrix::colSums(sample$counts > 0)
kept <- names(detected)[detected > 200 & detected < 2500 & mito < 5]
stopifnot(length(kept) == 2638L, identical(preview$well[preview$retained], kept))
reference <- reference[, kept]
reference <- Seurat::NormalizeData(reference, normalization.method = "LogNormalize", scale.factor = 10000,
                                    verbose = FALSE)
reference <- Seurat::FindVariableFeatures(reference, selection.method = "vst", nfeatures = 2000, verbose = FALSE)
reference <- Seurat::ScaleData(reference, features = SeuratObject::VariableFeatures(reference), verbose = FALSE)
reference <- Seurat::RunPCA(reference, npcs = 30, seed.use = seed, verbose = FALSE)
reference <- Seurat::FindNeighbors(reference, dims = 1:10, k.param = 20, verbose = FALSE)
reference <- Seurat::FindClusters(reference, resolution = 0.5, random.seed = seed, verbose = FALSE)
reference <- Seurat::RunUMAP(reference, dims = 1:10, n.neighbors = 30, min.dist = 0.3,
                             seed.use = seed, verbose = FALSE)

stopifnot(identical(SeuratObject::Idents(app_cluster), SeuratObject::Idents(reference)),
          isTRUE(all.equal(SeuratObject::Embeddings(app_cluster, "pca"), SeuratObject::Embeddings(reference, "pca"))),
          isTRUE(all.equal(SeuratObject::Embeddings(app_cluster, "umap"), SeuratObject::Embeddings(reference, "umap"))))
cluster <- names(sort(table(SeuratObject::Idents(reference)), decreasing = TRUE))[1L]
markers <- function(object) Seurat::FindMarkers(object, ident.1 = cluster, test.use = "wilcox",
                                                  min.pct = 0.1, logfc.threshold = 0.25, verbose = FALSE)
stopifnot(isTRUE(all.equal(markers(app_cluster), markers(reference))))

raw <- sample$counts[, kept]
counts <- query_gene_counts(sample, "CD3D", qc = settings)
expected <- as.numeric(raw["CD3D", ])
stopifnot(counts$summary$total_count == sum(expected), counts$summary$positive_wells == sum(expected > 0))
gate <- query_population(sample, required = "CD3D", forbidden = "MS4A1", receptors = "NKG7", qc = settings)
matched <- raw["CD3D", ] > 0 & raw["MS4A1", ] == 0
stopifnot(gate$summary$matched[1L] == sum(matched),
          gate$summary$matched[2L] == sum(raw["NKG7", matched] > 0),
          gate$summary$denominator[2L] == sum(matched))

sample <- set_count_metadata(sample, "cluster", kept, as.character(SeuratObject::Idents(reference)))
genes <- c("CD3D", "MS4A1", "NKG7")
dots <- bubble_plot_data(sample, genes, group_by = "cluster", qc = settings)$table
# Normalize with the full raw RNA layer, matching the dot plot's library-size denominator.
normalized <- Seurat::NormalizeData(Seurat::CreateSeuratObject(raw), verbose = FALSE)
layer <- SeuratObject::LayerData(normalized, layer = "data")
for (i in seq_len(nrow(dots))) {
    row <- dots[i, ]
    cells <- kept[as.character(SeuratObject::Idents(reference)) == row$population]
    values <- as.numeric(layer[row$gene, cells])
    stopifnot(row$numerator == sum(values > 0), row$denominator == length(cells),
              isTRUE(all.equal(row$mean_expression, mean(values))))
}
cat("Passed PBMC 3k benchmark for cell retention, clustering, PCA, UMAP, markers, and exploratory queries.\n")
