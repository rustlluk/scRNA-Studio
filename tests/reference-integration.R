synthetic_counts <- function(seed, prefix) {
    set.seed(seed)
    counts <- matrix(stats::rpois(180L * 90L, lambda = rep(seq(0.5, 6, length.out = 180L), 90L)), 180L, 90L)
    counts[1:35, 1:45] <- counts[1:35, 1:45] + 8
    counts[36:70, 46:90] <- counts[36:70, 46:90] + 8
    dimnames(counts) <- list(paste0("Gene", seq_len(nrow(counts))), paste0(prefix, seq_len(ncol(counts))))
    counts
}
first_counts <- synthetic_counts(79L, "Cell")
second_counts <- synthetic_counts(80L, "Cell")
first_counts[, 1L] <- 0L
second_counts[-1L, 2L] <- 0L
second_counts[1L, 2L] <- 1L
matrix_path <- tempfile(fileext = ".rds")
object_path <- tempfile(fileext = ".rds")
saveRDS(first_counts, matrix_path)
input_object <- Seurat::CreateSeuratObject(second_counts)
input_object[["RNA"]] <- split(input_object[["RNA"]], f = rep(c("one", "two"), length.out = ncol(input_object)))
saveRDS(input_object, object_path)
first_sample <- read_integration_reference(matrix_path)
second_sample <- read_integration_reference(object_path)
stopifnot(isTRUE(all.equal(as.matrix(first_sample$counts), first_counts)),
          isTRUE(all.equal(as.matrix(second_sample$counts[rownames(second_counts), colnames(second_counts)]),
                           second_counts)))
bad_sample <- second_sample
rownames(bad_sample$counts) <- paste0("Other", seq_len(nrow(bad_sample$counts)))
error <- tryCatch(integrate_reference(first_sample, bad_sample), error = conditionMessage)
stopifnot(grepl("share too few gene names", error, fixed = TRUE))

source("ui/reference-integration.R")
integration_project <- reactiveVal(list(sample = first_sample))
integration_busy <- reactiveVal()
integration_filters <- list(stage = "All", organ = "All", min_features = 1, max_features = Inf,
                            min_counts = 1, max_counts = Inf, max_mito = 100)
integration_checkpoint <- tempfile(fileext = ".rds")
testServer(reference_integration_server,
           args = list(project = integration_project, qc = reactiveVal(integration_filters),
                       analysis_busy = integration_busy), {
    session$flushReact()
    reference(second_sample)
    integration_busy("Another analysis")
    session$setInputs(use_qc = TRUE, ref_min_features = 60, ref_max_features = Inf,
                      ref_max_mito = 10, skip_missing_mito = TRUE, ref_min_cells = 3,
                      features = 100, anchor_dimensions = 8,
                      dimensions = 6, k_anchor = 5, k_weight = 15, neighbors = 20, run = 1)
    stopifnot(is.null(running()), grepl("running analysis", output$status, fixed = TRUE),
              grepl("Reference retains 89 of 90", output$qc_preview, fixed = TRUE),
              grepl("cutoff is skipped", output$qc_preview, fixed = TRUE))
    integration_busy(NULL)
    session$setInputs(run = 2)
    if (is.null(running())) stop(output$status)
    future::value(running()$task)
    session$elapse(300)
    session$flushReact()
    saved <- checkpoint()
    object <- saved$object
    metadata <- object[[]]
    stopifnot(is.null(integration_busy()),
              ncol(object) == 178L,
              !anyDuplicated(colnames(object)),
              setequal(metadata$well[metadata$integration_source == "Project"],
                       colnames(first_counts)[-1L]),
              setequal(metadata$well[metadata$integration_source == "Reference"],
                       colnames(second_counts)[-2L]),
              isTRUE(all.equal(unname(as.matrix(SeuratObject::LayerData(object, assay = "RNA",
                  layer = "counts")[, "project_Cell3"])), unname(first_counts[, "Cell3", drop = FALSE]))),
              isTRUE(SeuratObject::Misc(object, slot = "studio_integration")$reference_mito_filter_skipped),
              grepl("Joint analysis", output$result$html, fixed = TRUE))
    for (view in c("Project and reference", "Clusters", "RNA expression", "Stacked RNA violins")) {
        session$setInputs(view = view, genes = "Gene1, Gene2")
        stopifnot(file.info(output$pdf)$size > 0L)
    }
    coordinates <- read.csv(output$embeddings)
    stopifnot(nrow(coordinates) == 178L, setequal(coordinates$integration_source, c("Project", "Reference")))
    clusters <- sort(table(SeuratObject::Idents(object)), decreasing = TRUE)
    stopifnot(length(clusters) > 1L)
    session$setInputs(cluster = names(clusters)[1L], find_markers = 1)
    if (is.null(running())) stop(output$status)
    future::value(running()$task)
    session$elapse(300)
    session$flushReact()
    rna <- read.csv(output$marker_csv)
    stopifnot(nrow(rna) > 0L, all(rna$assay == "RNA"))

    saved$markers <- markers()
    save_count_project(integration_checkpoint, first_sample, integration = saved)
    reopened <- open_count_project(integration_checkpoint)
    stopifnot(identical(reopened$integration$reference$counts, second_sample$counts),
              identical(reopened$integration$markers, saved$markers))
    script <- output$script
    replay <- local({
        previous <- getwd()
        on.exit(setwd(previous))
        setwd(tempdir())
        logs <- system2(file.path(R.home("bin"), "Rscript"),
                        c("--vanilla", shQuote(script), shQuote(integration_checkpoint)),
                        stdout = TRUE, stderr = TRUE)
        if (!is.null(attr(logs, "status"))) stop(paste(logs, collapse = "\n"))
        readRDS("reference-integration.rds")
    })
    stopifnot(identical(SeuratObject::Idents(replay), SeuratObject::Idents(object)),
              isTRUE(all.equal(SeuratObject::Embeddings(replay, "umap"),
                               SeuratObject::Embeddings(object, "umap"))))
    session$setInputs(run = 3)
    stopifnot(!is.null(running()))
    session$setInputs(cancel = 1)
    stopifnot(is.null(running()), is.null(integration_busy()),
              identical(checkpoint()$object, object))
    integration_project(reopened)
    session$flushReact()
    stopifnot(identical(checkpoint()$settings, saved$settings))
})
integrated_excluded <- integrate_reference(first_sample, second_sample, project_qc = integration_filters,
                                             reference_qc = list(min_features = 60, max_features = Inf,
                                                                 min_counts = 1, max_counts = Inf, max_mito = 100),
                                             features = 100, anchor_dimensions = 8, dimensions = 6,
                                             k_anchor = 5, k_weight = 15, neighbors = 20, exclude = list(well = "Cell3"))
stopifnot(!"project_Cell3" %in% colnames(integrated_excluded))
