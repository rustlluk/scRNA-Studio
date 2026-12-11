start_r_code_worker <- function() {
    options <- callr::r_session_options(
        libpath = .libPaths(),
        system_profile = FALSE,
        user_profile = FALSE,
        cmdargs = c("--slave", "--no-save", "--no-restore", "--no-environ"),
        supervise = TRUE
    )
    callr::r_session$new(options = options, wait = FALSE)
}

run_studio_code <- function(code, initial, directory) {
    if (!is.null(initial)) {
        suppressPackageStartupMessages(library(Seurat))
        workspace <- new.env(parent = globalenv())
        workspace$studio_sample <- initial$sample
        workspace$reference_sample <- initial$reference
        workspace$counts <- initial$sample$counts
        workspace$metadata <- initial$sample$wells
        if (!is.null(initial$object)) {
            workspace$obj <- initial$object
            workspace$counts <- tryCatch(scRNAStudio::seurat_rna_counts(workspace$obj), error = function(e) NULL)
            workspace$metadata <- workspace$obj[[]]
        } else {
            metadata <- workspace$metadata
            rownames(metadata) <- metadata$well
            workspace$obj <- Seurat::CreateSeuratObject(workspace$counts, project = initial$sample$name,
                                                       meta.data = metadata, min.cells = 0, min.features = 0)
        }
        assign(".studio_r_workspace", workspace, envir = globalenv())
    } else {
        workspace <- get(".studio_r_workspace", envir = globalenv(), inherits = FALSE)
    }

    tables <- list()
    handler <- evaluate::new_output_handler(value = function(value, visible) {
        if (!visible) return(invisible(NULL))
        if (is.data.frame(value) || is.matrix(value) || inherits(value, "Matrix")) {
            preview <- value[seq_len(min(nrow(value), 10000L)), seq_len(min(ncol(value), 200L)), drop = FALSE]
            if (inherits(preview, "Matrix")) preview <- as.matrix(preview)
            if (!identical(dim(preview), dim(value))) {
                cat(sprintf("Table preview shows %s of %s rows and %s of %s columns.\n",
                            nrow(preview), nrow(value), ncol(preview), ncol(value)))
            }
            tables[[length(tables) + 1L]] <<- as.data.frame(preview, optional = TRUE)
        } else {
            print(value)
        }
        invisible(NULL)
    })
    events <- tryCatch(evaluate::evaluate(code, envir = workspace, stop_on_error = 1L, output_handler = handler),
                       error = function(e) list(e))
    plots <- character()
    console <- character()
    errors <- FALSE
    for (event in events) {
        if (inherits(event, "recordedplot")) {
            file <- file.path(directory, paste0("plot-", length(plots) + 1L, ".png"))
            tryCatch({
                grDevices::png(file, width = 1050, height = 720, res = 120)
                tryCatch(grDevices::replayPlot(event), finally = grDevices::dev.off())
                plots <- c(plots, file)
            }, error = function(e) {
                console <<- c(console, paste0("Plot error: ", conditionMessage(e), "\n"))
            })
        } else if (inherits(event, "condition")) {
            type <- if (inherits(event, "error")) "Error: " else if (inherits(event, "warning")) "Warning: " else ""
            errors <- errors || inherits(event, "error")
            console <- c(console, paste0(type, trimws(conditionMessage(event), which = "right"), "\n"))
        } else if (inherits(event, "source")) {
            console <- c(console, paste0("> ", sub("\n$", "", event$src), "\n"))
        } else if (is.character(event)) {
            console <- c(console, event)
        }
    }

    object <- get0("obj", envir = workspace, inherits = FALSE)
    schema <- NULL
    if (inherits(object, "Seurat")) {
        assays <- SeuratObject::Assays(object)
        schema <- list(cells = ncol(object), assays = stats::setNames(lapply(assays, function(assay) {
            SeuratObject::Layers(object[[assay]])
        }), assays), reductions = SeuratObject::Reductions(object), metadata = names(object[[]]))
    }
    list(console = paste0(console, collapse = ""), tables = tables, plots = plots, schema = schema, errors = errors)
}

capture_studio_object <- function() {
    workspace <- get(".studio_r_workspace", envir = globalenv(), inherits = FALSE)
    object <- get0("obj", envir = workspace, inherits = FALSE)
    if (!inherits(object, "Seurat")) stop("Assign a Seurat object to obj before saving.")
    methods::validObject(object)
    object
}
