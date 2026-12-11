#' Cluster an imported sample after applying QC
#'
#' @param sample Imported count sample.
#' @param qc Applied QC settings.
#' @param dimensions Number of principal components to use in the graph and UMAP.
#' @param variable_features Number of genes to retain during variable feature selection.
#' @param resolution Cluster granularity passed to FindClusters().
#' @param seed Positive random seed.
#' @param progress Callback receiving the current analysis step.
#' @param neighbors Number of neighbors requested for UMAP.
#' @param min_dist UMAP minimum distance.
#' @param pca_components Number of principal components to compute.
#' @param min_cells Minimum retained cells expressing a gene.
#' @param cell_cycle Optional S and G2M gene lists, regression, PCA basis, scoring seed, and G0 percentile.
#' @param population Optional completed Population Gating settings used to restrict clustered cells.
#' @param exclude Named list of excluded metadata values (including `well` for specific cells/wells).
#' @param normalization Normalization workflow: `"LogNormalize"` (default) or `"SCTransform"`.
#' @param batch_column Optional metadata column identifying batches/samples for multi-batch `IntegrateLayers()`.
#' @param integration_method Multi-batch integration method when `batch_column` is set: `"None"`, `"CCA"`, or `"RPCA"`.
#' @return The normalized and clustered Seurat object with PCA and UMAP reductions.
#' @export
cluster_sample <- function(sample, qc, dimensions = 10L, variable_features = 2000L,
                           resolution = 0.5, seed = 42L, progress = function(step) NULL,
                           neighbors = 30L, min_dist = 0.3, pca_components = 30L, min_cells = 1L,
                           cell_cycle = NULL, population = NULL, exclude = list(),
                           normalization = "LogNormalize", batch_column = "",
                           integration_method = "None") {
    positive_integer <- function(value) {
        is.numeric(value) && length(value) == 1L && is.finite(value) &&
            value > 0 && value <= .Machine$integer.max && value == trunc(value)
    }
    if (!positive_integer(dimensions) || !positive_integer(variable_features) ||
        !positive_integer(seed) || !positive_integer(pca_components) ||
        !is.numeric(resolution) || length(resolution) != 1L ||
        !is.finite(resolution) || resolution <= 0) {
        stop("Enter positive integers for PCs, variable genes and seed, and a positive resolution.",
             call. = FALSE)
    }
    if (!positive_integer(neighbors) || neighbors < 2L || !is.numeric(min_dist) ||
        length(min_dist) != 1L || !is.finite(min_dist) || min_dist < 0 || min_dist > 1) {
        stop("Enter at least two UMAP neighbors and a minimum distance between zero and one.", call. = FALSE)
    }
    if (!is.numeric(min_cells) || length(min_cells) != 1L || !is.finite(min_cells) ||
        min_cells < 0 || min_cells != trunc(min_cells)) {
        stop("Enter a nonnegative integer for the minimum wells per gene.", call. = FALSE)
    }
    normalization <- match.arg(normalization %||% "LogNormalize", c("LogNormalize", "SCTransform"))
    integration_method <- match.arg(integration_method %||% "None", c("None", "CCA", "RPCA"))
    batch_column <- trimws(as.character(batch_column %||% ""))
    use_batch_int <- nzchar(batch_column) && integration_method != "None"
    withr::local_seed(seed, .rng_kind = "Mersenne-Twister",
                     .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")

    progress("Preparing filtered counts")
    effective_qc <- qc
    merged_ex <- merge_exclusions(if (is.list(qc$exclude)) qc$exclude else list(), exclude)
    if (length(merged_ex)) effective_qc$exclude <- merged_ex
    wells <- evaluate_qc(sample, effective_qc)
    retained <- wells$well[wells$retained]
    if (!is.null(population)) retained <- plot_population_cells(sample, retained, population)
    cells <- length(retained)
    if (cells < 5L || dimensions >= cells) {
        stop("Clustering needs at least five retained wells and more wells than PCs.", call. = FALSE)
    }
    if (any(wells$total_counts[wells$retained] == 0)) {
        stop("Set the QC minimum counts to at least 1 before clustering.", call. = FALSE)
    }
    counts <- qc_counts(sample, wells$well)
    rownames(wells) <- wells$well
    # Keep the assay's gene universe stable when applying cell filters.
    object <- Seurat::CreateSeuratObject(counts, project = sample$name, min.cells = min_cells, meta.data = wells)
    if (cells < nrow(wells)) object <- object[, retained]

    if (use_batch_int) {
        if (!batch_column %in% colnames(object[[]])) {
            stop(sprintf("Batch column '%s' is not present in cell metadata.", batch_column), call. = FALSE)
        }
        b_vals <- as.character(object[[]][[batch_column]])
        b_vals[is.na(b_vals) | !nzchar(trimws(b_vals))] <- "Unassigned"
        object[[batch_column]] <- b_vals
        b_counts <- table(b_vals)
        if (length(b_counts) < 2L) {
            stop(sprintf("Multi-batch integration requires at least two batches in '%s' after filtering.", batch_column),
                 call. = FALSE)
        }
        if (min(b_counts) < 5L) {
            stop(sprintf("Every batch in '%s' needs at least 5 retained cells for layer integration (smallest batch has %d).",
                         batch_column, min(b_counts)), call. = FALSE)
        }
    }

    use_cycle_pca <- identical(cell_cycle$basis, "Cell-cycle genes")
    cycle_reduction <- NULL
    regression <- NULL
    use_sct <- identical(normalization, "SCTransform")

    # Keep LogNormalized RNA layer populated for cell-cycle scoring and RNA visualizations
    progress(if (use_sct) "Normalizing RNA and running SCTransform" else "Normalizing counts and selecting variable genes")
    object <- Seurat::NormalizeData(object, verbose = FALSE)

    if (!is.null(cell_cycle)) {
        progress("Scoring cell-cycle phases")
        object <- score_cell_cycle(object, cell_cycle, seed)
        cycle <- SeuratObject::Misc(object, slot = "studio_cell_cycle")
        cycle_features <- union(cycle$s_genes, cycle$g2m_genes)
        scaled <- Seurat::ScaleData(object, features = cycle_features, verbose = FALSE)
        cycle_rank <- min(cells, length(cycle_features))
        cycle_components <- min(max(pca_components, dimensions), cycle_rank - 1L)
        scaled <- Seurat::RunPCA(scaled, features = cycle_features, npcs = cycle_components,
                                 reduction.name = "cyclepca", reduction.key = "CYCLEPC_", seed.use = seed,
                                 approx = cycle_components < cycle_rank - 1L, verbose = FALSE)
        cycle_reduction <- scaled[["cyclepca"]]
        mode <- cell_cycle$regression
        if (is.null(mode)) mode <- if (isTRUE(cell_cycle$regress)) "full" else "None"
        mode <- match.arg(mode, c("None", "full", "difference"))
        if (mode == "full") regression <- c("S.Score", "G2M.Score")
        if (mode == "difference") {
            object$CC.Difference <- object$S.Score - object$G2M.Score
            regression <- "CC.Difference"
        }
    }

    if (use_batch_int) {
        object[["RNA"]] <- split(object[["RNA"]], f = object[[batch_column, drop = TRUE]])
    }

    if (use_sct) {
        progress("Running SCTransform normalization")
        object <- withr::with_options(
            list(future.rng.onMisuse = "ignore"),
            suppressWarnings(Seurat::SCTransform(
                object,
                variable.features.n = variable_features,
                vars.to.regress = regression,
                seed.use = seed,
                verbose = FALSE
            ))
        )
        features <- SeuratObject::VariableFeatures(object)
        if (!use_cycle_pca && dimensions >= length(features)) {
            stop("Select fewer PCs or more variable genes.", call. = FALSE)
        }
        progress("Running PCA on SCTransform residuals")
        rank <- min(cells, length(features))
        components <- min(max(pca_components, dimensions), rank - 1L)
        object <- Seurat::RunPCA(object, assay = "SCT", features = features, npcs = components,
                                 seed.use = seed, approx = 2 * components < rank, verbose = FALSE)
    } else {
        if (use_batch_int) object <- Seurat::NormalizeData(object, verbose = FALSE)
        object <- Seurat::FindVariableFeatures(object, nfeatures = variable_features, verbose = FALSE)
        features <- SeuratObject::VariableFeatures(object)
        if (!use_cycle_pca && dimensions >= length(features)) {
            stop("Select fewer PCs or more variable genes.", call. = FALSE)
        }
        progress("Scaling variable genes and running PCA")
        object <- Seurat::ScaleData(object, features = features, vars.to.regress = regression, verbose = FALSE)
        rank <- min(cells, length(features))
        components <- min(max(pca_components, dimensions), rank - 1L)
        object <- Seurat::RunPCA(object, npcs = components, seed.use = seed,
                                 approx = 2 * components < rank, verbose = FALSE)
    }
    if (!is.null(cycle_reduction)) object[["cyclepca"]] <- cycle_reduction

    reduction <- if (use_cycle_pca) "cyclepca" else "pca"
    if (use_batch_int && !use_cycle_pca) {
        progress(sprintf("Integrating batches (%s) via IntegrateLayers", integration_method))
        min_batch <- min(as.integer(table(object[[]][[batch_column]])))
        int_dims <- min(dimensions, ncol(SeuratObject::Embeddings(object, "pca")), min_batch - 1L)
        if (int_dims < 2L) {
            stop("Too few dimensions available for multi-batch layer integration. Lower PCs or check batch sizes.",
                 call. = FALSE)
        }
        method_fn <- if (integration_method == "RPCA") Seurat::RPCAIntegration else Seurat::CCAIntegration
        run_integrate <- function(kw) {
            suppressWarnings(Seurat::IntegrateLayers(
                object = object,
                method = method_fn,
                orig.reduction = "pca",
                new.reduction = "integrated.dr",
                normalization.method = if (use_sct) "SCT" else "LogNormalize",
                dims = seq_len(int_dims),
                k.anchor = min(5L, min_batch - 1L),
                k.filter = min(200L, max(2L, as.integer(floor(min_batch * 0.75)))),
                k.score = min(30L, max(2L, as.integer(floor(min_batch * 0.5)))),
                k.weight = kw,
                verbose = FALSE
            ))
        }
        init_kw <- min(100L, max(2L, as.integer(floor(min_batch * 0.5))))
        object <- tryCatch(run_integrate(init_kw), error = function(e) {
            msg <- conditionMessage(e)
            m <- regmatches(msg, regexpr("less than [0-9]+", msg))
            if (length(m) == 1L && nzchar(m)) {
                suggested <- suppressWarnings(as.integer(sub("less than ", "", m))) - 1L
                if (is.finite(suggested) && suggested >= 2L && suggested < init_kw) {
                    return(run_integrate(suggested))
                }
            }
            stop(e)
        })
        if (any(!is.finite(SeuratObject::Embeddings(object, "integrated.dr")))) {
            stop("Multi-batch integration produced non-finite coordinates. Verify that batches share cell types or try CCA / fewer PCs.",
                 call. = FALSE)
        }
        if (inherits(object[["RNA"]], "Assay5")) {
            object <- SeuratObject::JoinLayers(object, assay = "RNA")
        }
        if (use_sct) {
            object <- tryCatch(Seurat::PrepSCTFindMarkers(object, verbose = FALSE), error = function(e) object)
        }
        reduction <- "integrated.dr"
    }

    if (ncol(SeuratObject::Embeddings(object, reduction)) < dimensions) {
        dimensions <- ncol(SeuratObject::Embeddings(object, reduction))
    }
    if (dimensions < 1L) {
        stop("Too few PCs were available. Reduce the number of PCs and rerun.", call. = FALSE)
    }

    progress("Finding neighbors and clusters")
    pcs <- seq_len(dimensions)
    object <- Seurat::FindNeighbors(object, reduction = reduction, dims = pcs, k.param = min(20L, cells - 1L),
                                    verbose = FALSE)
    object <- Seurat::FindClusters(object, resolution = resolution, random.seed = seed, verbose = FALSE)
    progress("Running UMAP")
    object <- Seurat::RunUMAP(object, reduction = reduction, dims = pcs, n.neighbors = min(neighbors, cells - 1L),
                              min.dist = min_dist, seed.use = seed, verbose = FALSE)
    SeuratObject::Misc(object, slot = "studio_clustering_meta") <- list(
        normalization = normalization,
        batch_column = if (use_batch_int) batch_column else "",
        integration_method = if (use_batch_int) integration_method else "None"
    )
    object
}
