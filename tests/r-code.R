code_project <- reactiveVal(list(sample = project))
code_state <- reactiveVal()
code_busy <- reactiveVal()
code_navigation <- reactiveVal()
testServer(r_code_server, args = list(project = code_project, clustering = reactiveVal(),
    integration = reactiveVal(), analysis_busy = code_busy, code_state = code_state,
    navigate = code_navigation), {
    session$flushReact()
    integration(list(label_transfer = list()))
    session$flushReact()
    stopifnot(!"integration" %in% choices())
    integration(NULL)
    await_job <- function() {
        for (i in seq_len(240L)) {
            session$elapse(150)
            session$flushReact()
            if (is.null(job())) return(invisible(NULL))
            Sys.sleep(0.05)
        }
        stop("Timed out waiting for the R Code worker.")
    }
    settings <- list(genes = c("Cd4", "Ccr7"), threshold = 1, group_by = "donor group",
                     filters = list(condition = "baseline"), layer = "counts")
    open_script("counts", settings)
    generated <- code_state()$draft
    stopifnot(identical(code_navigation(), "code"), grepl("scRNAStudio::query_gene_counts", generated, fixed = TRUE))
    session$setInputs(execute = list(code = generated, script = generated, mode = "script"))
    await_job()
    if (is.null(result())) stop(status())
    expected <- do.call(query_gene_counts, c(list(sample = code_project()$sample), settings))
    stopifnot(!result()$errors, identical(result()$tables[[1L]], expected$summary),
              "RNA" %in% names(result()$schema$assays), identical(code_busy(), NULL))

    expression <- paste(
        'x <- 29; obj$custom <- rep("reviewed", ncol(obj))',
        'warning("example warning"); plot(1:4)',
        'stopifnot(identical(.libPaths(), c("/opt/scrna-studio/library", .Library)))',
        sep = "\n")
    session$setInputs(execute = list(code = expression, mode = "selection",
                                    script = paste(expression, "stop('outside selection')", sep = "\n")))
    await_job()
    stopifnot(!result()$errors, grepl("Warning: example warning", result()$console, fixed = TRUE),
              length(result()$plots) == 1L, file.info(result()$plots)$size > 0L,
              "custom" %in% result()$schema$metadata)
    session$setInputs(execute = list(code = "data.frame(Persisted = x)", mode = "script"))
    await_job()
    stopifnot(identical(result()$tables[[1L]]$Persisted, 29),
              identical(code_state()$history[[3L]]$parent, 2L))

    session$setInputs(checkpoint_name = "Reviewed cells", save_object = 1)
    await_job()
    saved <- code_state()$checkpoints[["checkpoint-1"]]
    if (is.null(saved)) stop(status())
    stopifnot(inherits(saved$object, "Seurat"), identical(saved$run, 3L),
              all(saved$object$custom == "reviewed"))
    file <- tempfile(fileext = ".rds")
    save_count_project(file, code_project()$sample, code = code_state())
    stopifnot(identical(open_count_project(file)$code$checkpoints[["checkpoint-1"]]$name, "Reviewed cells"))

    session$setInputs(execute = list(code = "Sys.sleep(30)", mode = "script"))
    for (i in seq_len(200L)) {
        session$elapse(150)
        session$flushReact()
        if (isTRUE(job()$sent)) break
        Sys.sleep(0.03)
    }
    stopifnot(isTRUE(job()$sent), worker()$is_alive(), identical(code_busy(), "R Code"))
    session$setInputs(stop = 1)
    stopifnot(is.null(job()), is.null(worker()), is.null(code_busy()),
              identical(code_state()$history[[4L]]$status, "Stopped"))
    session$setInputs(source = "checkpoint-1")
    session$setInputs(execute = list(code = 'stopifnot(all(obj$custom == "reviewed")); stop("example error")', mode = "script"))
    await_job()
    stopifnot(result()$errors, grepl("example error", result()$console, fixed = TRUE),
              identical(code_state()$history[[5L]]$status, "Error"))
    session$setInputs(restart = 1)
    stopifnot(is.null(worker()), is.null(result()), identical(source(), "checkpoint-1"))
    session$setInputs(activate_checkpoint = 1)
    stopifnot(identical(code_navigation(), "data"), identical(code_project()$sample$name, "Reviewed cells"),
              all(code_project()$sample$wells$custom == "reviewed"))
})

local({
    workspace <- new.env()
    workspace$studio_sample <- project
    for (condition in c("baseline", "treated")) {
        filters <- utils::modifyList(qc_settings, list(filters = list(condition = condition)))
        eval(parse(text = r_code_script("qc", filters)), envir = workspace)
        expected <- project$wells$well[project$wells$condition == condition]
        stopifnot(identical(colnames(workspace$obj), expected))
    }
    for (workflow in c("qc", "counts", "population", "bubble", "clustering", "integration")) {
        settings <- switch(workflow, bubble = list(query = list(genes = "Cd4"), figure = list(palette = "E")),
                           clustering = list(qc = qc_settings, clustering = list(dimensions = 8L)), qc_settings)
        stopifnot(length(parse(text = r_code_script(workflow, settings))) > 0L)
    }
})
