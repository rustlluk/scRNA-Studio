#' Save an scRNA Studio project checkpoint
#'
#' @param path Destination RDS file.
#' @param sample Imported count sample with its cell annotations.
#' @param query,population,bubble_plot Optional exploratory query settings.
#' @param qc Optional applied QC settings.
#' @param clustering,integration Optional completed Seurat checkpoints and their settings.
#' @param qc_profiles Optional saved QC comparison profiles A and B.
#' @param code Optional R Code execution history and named Seurat checkpoints.
#' @param plot Optional general plot settings.
#' @param cell_filter Optional post-QC well/metadata/gene filter settings.
#' @param plate_profiles Optional saved Plate Designer sample profiles.
#' @return The destination path, invisibly.
#' @export
save_count_project <- function(path, sample, query = NULL, qc = NULL, clustering = NULL,
                               population = NULL, bubble_plot = NULL, integration = NULL, qc_profiles = NULL,
                               code = NULL, plot = NULL, cell_filter = NULL, plate_profiles = NULL) {
    temp <- tempfile(pattern = ".checkpoint-", tmpdir = dirname(path))
    on.exit(unlink(temp))
    saveRDS(list(format = 1L, sample = sample, query = query, versions = c(
        R = as.character(getRversion()),
        Seurat = as.character(utils::packageVersion("Seurat")),
        scRNAStudio = as.character(utils::packageVersion("scRNAStudio"))
    ), qc = qc, cell_filter = cell_filter, clustering = clustering, population = population,
        bubble_plot = bubble_plot, integration = integration, qc_profiles = qc_profiles,
        plate_profiles = plate_profiles, code = code, plot = plot), temp)
    if (!file.rename(temp, path)) stop("Could not save the project to ", path, ".", call. = FALSE)
    invisible(path)
}

valid_count_sample <- function(sample) {
    is.list(sample) && inherits(sample$counts, "dgCMatrix") &&
        is.data.frame(sample$wells) && identical(sample$wells$well, colnames(sample$counts))
}

#' Open an scRNA Studio project checkpoint
#'
#' @param path An RDS checkpoint saved with save_count_project().
#' @return A validated project list with sample, settings, and saved results.
#' @export
open_count_project <- function(path) {
    project <- readRDS(path)
    if (!is.list(project) || !identical(project$format, 1L) || !valid_count_sample(project$sample)) {
        stop("Select an scRNA Studio count project.", call. = FALSE)
    }
    if (!is.null(project$query)) do.call(query_gene_counts, c(list(sample = project$sample), project$query))
    if (!is.null(project$qc)) evaluate_qc(project$sample, project$qc)
    if (!is.null(project$cell_filter)) evaluate_cell_filter(project$sample, project$qc, project$cell_filter)
    for (profile in project$qc_profiles) {
        if (!is.null(profile)) evaluate_qc(project$sample, profile)
    }
    if (!is.null(project$plate_profiles) && !is.list(project$plate_profiles)) {
        stop("The project contains invalid sample profiles.", call. = FALSE)
    }
    if (!is.null(project$population)) {
        do.call(query_population, c(list(sample = project$sample), project$population))
    }
    if (!is.null(project$bubble_plot$layout)) {
        project$legacy_bubble_plot <- project$bubble_plot
        project$bubble_plot <- NULL
    }
    if (!is.null(project$bubble_plot)) {
        params <- intersect(names(project$bubble_plot), names(formals(bubble_plot_data)))
        do.call(bubble_plot_data, c(list(sample = project$sample), project$bubble_plot[params]))
    }
    if (!is.null(project$clustering) &&
        (!is.list(project$clustering) || !inherits(project$clustering$object, "Seurat") ||
         !all(colnames(project$clustering$object) %in% project$sample$wells$well))) {
        stop("The project contains an invalid clustering checkpoint.", call. = FALSE)
    }
    code <- project$code
    if (!is.null(code) && (!is.list(code) ||
        (!is.null(code$history) && !is.list(code$history)) ||
        (!is.null(code$checkpoints) && !is.list(code$checkpoints)) ||
        any(!vapply(code$checkpoints, function(item) is.list(item) && inherits(item$object, "Seurat"), logical(1L))))) {
        stop("The project contains invalid R Code checkpoints.", call. = FALSE)
    }
    if (!is.null(project$integration)) {
        integration <- project$integration
        has_joint <- is.list(integration) && !is.null(integration$object)
        has_transfer <- is.list(integration) && !is.null(integration$label_transfer)
        valid_joint <- !has_joint || (
            inherits(integration$object, "Seurat") &&
                is.list(integration$settings) &&
                !is.null(SeuratObject::Misc(integration$object, slot = "studio_integration"))
        )
        valid_transfer <- !has_transfer || (
            is.list(integration$label_transfer) &&
                is.data.frame(integration$label_transfer$predictions) &&
                inherits(integration$label_transfer$query, "Seurat")
        )
        if (!is.list(integration) || !valid_count_sample(integration$reference) ||
            (!has_joint && !has_transfer) || !valid_joint || !valid_transfer) {
            stop("The project contains an invalid reference integration checkpoint.", call. = FALSE)
        }
    }
    project
}
