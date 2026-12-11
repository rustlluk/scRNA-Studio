#' Read a reference count dataset
#'
#' @param path A 10x folder, H5 file, CSV/TSV count table, or RDS containing a
#'   count matrix or a Seurat object with RNA counts.
#' @return A count sample. Split RNA count layers in a Seurat object are joined before reading.
#' @export
read_integration_reference <- function(path) {
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (dir.exists(path)) return(read_count_folder(path))
    read_count_sample(path)
}

integration_qc_settings <- function(settings) {
    if (!is.null(settings)) return(settings)
    list(stage = "All", organ = "All", min_features = 1, max_features = Inf,
         min_counts = 1, max_counts = Inf, max_mito = 100)
}

integration_features <- function(sample, settings, min_cells) {
    if (!is.numeric(min_cells) || length(min_cells) != 1L || !is.finite(min_cells) ||
        min_cells < 0 || min_cells != trunc(min_cells)) {
        stop("Enter a nonnegative minimum number of wells per reference gene.", call. = FALSE)
    }
    if (min_cells > 0) {
        wells <- select_count_wells(sample$wells, settings$stage, settings$organ, settings$filters, settings$exclude)$well
        measured <- Matrix::rowSums(sample$counts[, wells, drop = FALSE] > 0) >= min_cells
        if (!any(measured)) stop("No reference genes pass the minimum wells per gene.", call. = FALSE)
        sample$counts <- sample$counts[measured, , drop = FALSE]
    }
    sample
}

#' Preview QC for an integration dataset
#'
#' @param sample Imported count sample.
#' @param settings Optional QC configuration.
#' @param min_cells Minimum cells expressing a gene before evaluating cell metrics.
#' @return Cell metrics and retention flags.
#' @export
integration_qc <- function(sample, settings = NULL, min_cells = 0L) {
    settings <- integration_qc_settings(settings)
    evaluate_qc(integration_features(sample, settings, min_cells), settings)
}

integration_batch <- function(sample, qc, source, min_cells, population = NULL, exclude = list()) {
    qc <- integration_qc_settings(qc)
    merged_ex <- merge_exclusions(if (is.list(qc$exclude)) qc$exclude else list(), exclude)
    if (length(merged_ex)) qc$exclude <- merged_ex
    sample <- integration_features(sample, qc, min_cells)
    wells <- evaluate_qc(sample, qc)
    skipped_mito <- isTRUE(attr(wells, "mito_filter_skipped"))
    wells <- wells[wells$retained, , drop = FALSE]
    if (!is.null(population)) {
        keep <- plot_population_cells(sample, wells$well, population)
        wells <- wells[wells$well %in% keep, , drop = FALSE]
    }
    if (nrow(wells) < 5L) {
        stop(source, " needs at least five wells after QC for anchor integration.", call. = FALSE)
    }
    counts <- qc_counts(sample, wells$well)
    metadata <- wells
    metadata$integration_source <- source
    metadata$source_dataset <- sample$name
    colnames(counts) <- paste0(tolower(source), "_", wells$well)
    rownames(metadata) <- colnames(counts)
    list(object = Seurat::CreateSeuratObject(counts, project = source, min.cells = 0L, meta.data = metadata),
         skipped_mito = skipped_mito)
}

#' Integrate a sample and reference with CCA anchors
#'
#' @param sample,reference Imported count samples.
#' @param project_qc,reference_qc Optional separate QC settings for each dataset.
#' @param reference_min_cells Minimum reference cells expressing a gene before cell QC.
#' @param features Number of shared features used for anchors.
#' @param anchor_dimensions Number of dimensions used for anchor finding.
#' @param dimensions Number of principal components used for joint clustering.
#' @param k_anchor,k_weight Anchor and weighting neighbor counts.
#' @param resolution Cluster granularity passed to FindClusters().
#' @param neighbors Number of neighbors requested for UMAP.
#' @param min_dist UMAP minimum distance.
#' @param seed Positive random seed, default 42. The query is mapped sequentially.
#'   The caller's random state and future plan are restored after integration.
#' @param cycle_regression Use Human or Mouse cell cycle scores for regression, or None.
#' @param progress Callback receiving the current analysis step.
#' @param population Optional completed Population Gating settings used to restrict project cells.
#' @param exclude Named list of excluded metadata values for project cells (including `well`).
#' @param method Anchor reduction method: `"cca"` (default) or `"rpca"` (faster reciprocal PCA).
#' @return Integrated Seurat object with joint UMAP, clusters, and RNA expression.
#' @export
integrate_reference <- function(sample, reference, project_qc = NULL, reference_qc = NULL,
                                reference_min_cells = 0L, features = 2000L, anchor_dimensions = 30L,
                                dimensions = 15L, k_anchor = 10L, k_weight = 75L, resolution = 1,
                                neighbors = 50L, min_dist = 0.5, seed = 42L, cycle_regression = "None",
                                progress = function(step) NULL, population = NULL, exclude = list(),
                                method = "cca") {
    integer_settings <- list(features, anchor_dimensions, dimensions, k_anchor, k_weight, neighbors)
    whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) &&
        x >= 2 && x <= .Machine$integer.max && x == trunc(x)
    if (!all(vapply(integer_settings, whole, logical(1)))) {
        stop("Enter whole numbers of at least two for integration features, dimensions, neighbors and weights.",
             call. = FALSE)
    }
    if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
        seed < 1 || seed > .Machine$integer.max || seed != trunc(seed)) {
        stop("Enter a positive integer seed.", call. = FALSE)
    }
    if (!is.numeric(resolution) || length(resolution) != 1L || !is.finite(resolution) || resolution <= 0 ||
        !is.numeric(min_dist) || length(min_dist) != 1L || !is.finite(min_dist) || min_dist < 0 || min_dist > 1) {
        stop("Enter a positive resolution and a UMAP minimum distance between zero and one.", call. = FALSE)
    }
    cycle_regression <- match.arg(cycle_regression, c("None", "Human", "Mouse"))
    method <- match.arg(tolower(method %||% "cca"), c("cca", "rpca"))
    withr::local_seed(seed, .rng_kind = "Mersenne-Twister",
                     .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")

    progress("Applying separate QC filters")
    prepared <- list(integration_batch(sample, project_qc, "Project", 0L, population = population, exclude = exclude),
                     integration_batch(reference, reference_qc, "Reference", reference_min_cells))
    batches <- lapply(prepared, `[[`, "object")
    cells <- vapply(batches, ncol, numeric(1))
    shared <- intersect(rownames(batches[[1L]]), rownames(batches[[2L]]))
    if (length(shared) < dimensions + 1L) {
        stop("The datasets share too few gene names for the requested PCs. Check the gene identifiers or lower the PC count.",
             call. = FALSE)
    }

    progress("Normalizing datasets and selecting shared features")
    batches <- lapply(batches, function(batch) {
        batch <- Seurat::NormalizeData(batch, verbose = FALSE)
        Seurat::FindVariableFeatures(batch, nfeatures = features, verbose = FALSE)
    })
    selected <- Seurat::SelectIntegrationFeatures(batches, nfeatures = features, verbose = FALSE)
    anchor_dims <- min(anchor_dimensions, min(cells) - 1L, length(selected) - 1L)
    if (length(selected) <= dimensions || anchor_dims < 2L) {
        stop("Too few shared variable genes are available. Increase the feature count or lower the number of PCs.",
             call. = FALSE)
    }

    if (method == "rpca") {
        progress("Scaling and running PCA per dataset for RPCA anchors")
        batches <- lapply(batches, function(batch) {
            batch <- Seurat::ScaleData(batch, features = selected, verbose = FALSE)
            Seurat::RunPCA(batch, features = selected, npcs = anchor_dims, seed.use = seed, verbose = FALSE)
        })
    }
    progress(sprintf("Finding %s integration anchors", toupper(method)))
    anchors <- Seurat::FindIntegrationAnchors(batches, reference = 2L, anchor.features = selected,
        reduction = method,
        dims = seq_len(anchor_dims), k.anchor = min(k_anchor, min(cells) - 1L),
        k.filter = min(200L, max(2L, as.integer(floor(min(cells) * 0.75)))),
        k.score = min(30L, max(2L, as.integer(floor(min(cells) * 0.5)))), verbose = FALSE)
    pairs <- methods::slot(anchors, "anchors")
    available <- min(length(unique(pairs[, "cell1"])), length(unique(pairs[, "cell2"])))
    if (available < 2L) {
        stop("Too few anchor wells were found. Check the overlap between datasets or lower the number of anchor dimensions.",
             call. = FALSE)
    }
    weights <- min(k_weight, available)
    progress("Integrating project and reference")
    # Seurat 6.0.1 MapQueryData uses an unseeded future_mapply for quiet runs,
    # even with one worker. Map the single query in this seeded process via
    # its serial progress path. Restore the caller's future plan on exit.
    object <- with(future::plan(future::sequential), suppressMessages(
        Seurat::IntegrateData(anchors, dims = seq_len(anchor_dims), k.weight = weights, verbose = TRUE)
    ))
    if (inherits(object[["RNA"]], "Assay5")) object <- SeuratObject::JoinLayers(object, assay = "RNA")
    SeuratObject::DefaultAssay(object) <- "integrated"
    regression <- NULL
    if (cycle_regression != "None") {
        progress("Scoring and regressing cell-cycle expression")
        object <- score_cell_cycle(object, c(cell_cycle_gene_sets(cycle_regression), list(score_seed = 1L)), seed)
        regression <- c("S.Score", "G2M.Score")
    }

    progress("Clustering and running joint UMAP")
    object <- Seurat::ScaleData(object, features = selected, vars.to.regress = regression, verbose = FALSE)
    rank <- min(sum(cells), length(selected))
    pcs <- seq_len(dimensions)
    components <- min(max(50L, dimensions), rank - 1L)
    if (components < dimensions) stop("Reduce the number of clustering PCs.", call. = FALSE)
    object <- Seurat::RunPCA(object, features = selected, npcs = components, seed.use = seed,
                            approx = 2 * components < rank, verbose = FALSE)
    if (ncol(SeuratObject::Embeddings(object, "pca")) < dimensions) {
        stop("Too few integrated PCs were available. Lower the PC count and rerun.", call. = FALSE)
    }
    object <- Seurat::FindNeighbors(object, dims = pcs, k.param = min(20L, sum(cells) - 1L), verbose = FALSE)
    object <- Seurat::FindClusters(object, resolution = resolution, random.seed = seed, verbose = FALSE)
    object <- Seurat::RunUMAP(object, dims = pcs, n.neighbors = min(neighbors, sum(cells) - 1L),
                             min.dist = min_dist, seed.use = seed, verbose = FALSE)
    SeuratObject::Misc(object, slot = "studio_integration") <- list(project_wells = cells[[1L]],
        reference_wells = cells[[2L]], shared_genes = length(shared), integration_features = length(selected),
        anchor_dimensions = anchor_dims, anchor_weights = weights,
        reference_mito_filter_skipped = prepared[[2L]]$skipped_mito,
        method = toupper(method))
    object
}

#' Transfer cell-type labels and project query cells onto a labeled reference
#'
#' Runs \code{Seurat::FindTransferAnchors()} and \code{Seurat::MapQuery()} (with
#' automatic fallback to \code{TransferData()} on small synthetic references) to
#' predict cell-type labels and projection coordinates for project cells using a
#' labeled reference dataset.
#'
#' @param sample Imported project count sample (query).
#' @param reference Imported reference count sample containing label metadata.
#' @param ref_label_col Column name in \code{reference$wells} holding reference cell-type labels.
#' @param project_qc,reference_qc Optional separate QC settings for project and reference.
#' @param reference_min_cells Minimum reference cells expressing a gene.
#' @param features Number of variable genes selected on the reference.
#' @param dims Number of PCA dimensions used for transfer anchors and reference UMAP.
#' @param k_anchor,k_weight Anchor and weighting neighbor counts.
#' @param seed Positive random seed.
#' @param progress Callback receiving the current step.
#' @param population Optional completed Population Gating rule for project cells.
#' @param exclude Named list of excluded metadata values for project cells.
#' @return A list with \code{query} (projected Seurat object), \code{reference} (reference Seurat object with UMAP),
#'   \code{predictions} (per-cell data frame of \code{well}, \code{predicted_label}, \code{prediction_score}),
#'   \code{summary} (per-label cell count and median confidence), and \code{settings}.
#' @export
transfer_reference_labels <- function(sample, reference, ref_label_col,
                                      project_qc = NULL, reference_qc = NULL,
                                      reference_min_cells = 0L, features = 2000L, dims = 20L,
                                      k_anchor = 5L, k_weight = 50L, seed = 42L,
                                      progress = function(step) NULL,
                                      population = NULL, exclude = list()) {
    if (!is.character(ref_label_col) || length(ref_label_col) != 1L || !nzchar(ref_label_col) ||
        !ref_label_col %in% names(reference$wells)) {
        stop("Choose a metadata column present in the reference dataset to transfer.", call. = FALSE)
    }
    withr::local_seed(seed, .rng_kind = "Mersenne-Twister",
                     .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")

    progress("Applying separate QC filters")
    proj_prep <- integration_batch(sample, project_qc, "Project", 0L, population = population, exclude = exclude)
    ref_prep <- integration_batch(reference, reference_qc, "Reference", reference_min_cells)
    query_obj <- proj_prep$object
    ref_obj <- ref_prep$object
    ref_labels <- as.character(ref_obj[[]][[ref_label_col]])
    valid_ref <- !is.na(ref_labels) & nzchar(trimws(ref_labels))
    if (sum(valid_ref) < 5L || length(unique(ref_labels[valid_ref])) < 2L) {
        stop(sprintf("Reference column '%s' needs at least two non-empty label categories across >= 5 retained cells.",
                     ref_label_col), call. = FALSE)
    }
    ref_obj <- ref_obj[, colnames(ref_obj)[valid_ref]]
    ref_obj[[ref_label_col]] <- as.character(ref_obj[[]][[ref_label_col]])

    shared <- intersect(rownames(query_obj), rownames(ref_obj))
    if (length(shared) < 10L) {
        stop("Too few shared genes between project and reference for label transfer.", call. = FALSE)
    }

    progress("Normalizing reference and building PCA + UMAP model")
    ref_obj <- Seurat::NormalizeData(ref_obj, verbose = FALSE)
    ref_obj <- Seurat::FindVariableFeatures(ref_obj, nfeatures = min(as.integer(features), length(shared)), verbose = FALSE)
    vfeats <- intersect(SeuratObject::VariableFeatures(ref_obj), shared)
    if (length(vfeats) < 5L) vfeats <- utils::head(shared, min(as.integer(features), length(shared)))
    ref_obj <- Seurat::ScaleData(ref_obj, features = vfeats, verbose = FALSE)
    use_dims <- min(as.integer(dims), ncol(ref_obj) - 1L, ncol(query_obj) - 1L, length(vfeats) - 1L)
    if (use_dims < 2L) stop("Too few cells or shared features to run label transfer.", call. = FALSE)
    ref_obj <- Seurat::RunPCA(ref_obj, features = vfeats, npcs = use_dims, seed.use = seed,
                              approx = 2L * use_dims < min(ncol(ref_obj), length(vfeats)), verbose = FALSE)
    ref_obj <- Seurat::RunUMAP(ref_obj, dims = seq_len(use_dims),
                               n.neighbors = min(30L, ncol(ref_obj) - 1L),
                               return.model = TRUE, seed.use = seed, verbose = FALSE)

    progress("Normalizing query and finding transfer anchors")
    query_obj <- Seurat::NormalizeData(query_obj, verbose = FALSE)
    min_cells_pair <- min(ncol(ref_obj), ncol(query_obj))
    anchors <- suppressWarnings(Seurat::FindTransferAnchors(
        reference = ref_obj,
        query = query_obj,
        features = vfeats,
        dims = seq_len(use_dims),
        reference.reduction = "pca",
        k.anchor = min(as.integer(k_anchor), min_cells_pair - 1L),
        k.filter = min(200L, max(2L, as.integer(floor(min_cells_pair * 0.75)))),
        k.score = min(30L, max(2L, as.integer(floor(min_cells_pair * 0.5)))),
        verbose = FALSE
    ))
    pairs <- methods::slot(anchors, "anchors")
    avail_anchors <- min(length(unique(pairs[, "cell1"])), length(unique(pairs[, "cell2"])))
    if (avail_anchors < 2L) {
        stop("Too few transfer anchors were found between project and reference.", call. = FALSE)
    }
    use_kw <- min(as.integer(k_weight), avail_anchors)

    progress("Mapping query cells and transferring labels")
    mapped <- tryCatch(
        suppressWarnings(Seurat::MapQuery(
            anchorset = anchors,
            reference = ref_obj,
            query = query_obj,
            refdata = list(celltype = ref_label_col),
            reference.reduction = "pca",
            reduction.model = "umap",
            transferdata.args = list(k.weight = use_kw),
            integrateembeddings.args = list(k.weight = use_kw),
            verbose = FALSE
        )),
        error = function(e) {
            preds <- suppressWarnings(Seurat::TransferData(
                anchorset = anchors,
                refdata = ref_obj[[]][[ref_label_col]],
                dims = seq_len(use_dims),
                k.weight = use_kw,
                verbose = FALSE
            ))
            query_obj$predicted.celltype <- preds$predicted.id
            query_obj$predicted.celltype.score <- preds$prediction.score.max
            query_obj
        }
    )

    pred_df <- data.frame(
        well = as.character(mapped$well),
        predicted_label = as.character(mapped$predicted.celltype),
        prediction_score = round(as.numeric(mapped$predicted.celltype.score), 4L),
        stringsAsFactors = FALSE
    )
    lbls <- unique(pred_df$predicted_label)
    summary_df <- do.call(rbind, lapply(lbls, function(lbl) {
        sub_s <- pred_df$prediction_score[pred_df$predicted_label == lbl]
        data.frame(
            predicted_label = lbl,
            cells = length(sub_s),
            percent = round(100 * length(sub_s) / nrow(pred_df), 2L),
            median_score = round(stats::median(sub_s, na.rm = TRUE), 3L),
            stringsAsFactors = FALSE
        )
    }))
    summary_df <- summary_df[order(-summary_df$cells), , drop = FALSE]
    rownames(summary_df) <- NULL

    list(
        query = mapped,
        reference = ref_obj,
        predictions = pred_df,
        summary = summary_df,
        settings = list(
            ref_label_col = ref_label_col,
            dims = use_dims,
            k_weight = use_kw,
            shared_genes = length(shared),
            projected_umap = "ref.umap" %in% SeuratObject::Reductions(mapped)
        )
    )
}
