studio_file_roots <- function(desktop = identical(Sys.getenv("SCRNA_STUDIO_DESKTOP"), "1"),
                              volumes = shinyFiles::getVolumes()) {
    if (!desktop) return(c(Workspace = getwd()))
    # A missing system utility or inaccessible drive must not abort the Shiny session.
    drives <- tryCatch(volumes(), error = function(e) {
        message("Could not list drives. Using Home. ", conditionMessage(e))
        NULL
    })
    choices <- c(Home = path.expand("~"), drives)
    choices[!duplicated(choices) & dir.exists(choices)]
}

studio_picker <- function(input, output, session, id, roots, title, formats, on_open) {
    roots <- vapply(roots, normalizePath, character(1), winslash = "/", mustWork = TRUE)
    location <- reactiveVal(unname(roots[[1L]]))
    selected <- reactiveVal(NULL)
    active <- reactiveVal(FALSE)
    snapshot <- reactiveVal(NULL)
    revision <- 0L
    ns <- session$ns

    within <- function(path) {
        resolved <- normalizePath(path, winslash = "/", mustWork = FALSE)
        if (.Platform$OS.type == "windows") {
            resolved <- tolower(resolved)
            allowed <- tolower(roots)
        } else {
            allowed <- roots
        }
        any(resolved == allowed | startsWith(resolved, paste0(sub("/$", "", allowed), "/")))
    }

    read_listing <- function(folder) {
        paths <- list.files(folder, all.files = FALSE, full.names = TRUE)
        dirs <- dir.exists(paths)
        files <- tolower(tools::file_ext(paths)) %in% formats
        keep <- (dirs | files) & vapply(paths, within, logical(1))
        paths <- c(paths[keep & dirs], paths[keep & !dirs])
        parent <- dirname(folder)
        if (!folder %in% roots && within(parent)) paths <- c(parent, paths)
        revision <<- revision + 1L
        list(paths = paths, parent = if (!folder %in% roots && within(parent)) parent else NULL,
             revision = revision)
    }

    browse <- function(folder) {
        location(folder)
        selected(NULL)
        snapshot(read_listing(folder))
    }

    show_picker <- function() {
        browse(if (dir.exists(location()) && within(location())) location() else unname(roots[[1L]]))
        active(TRUE)
        showModal(modalDialog(
            title = title, size = "l", easyClose = TRUE,
            uiOutput(ns(paste0(id, "_entries"))),
            footer = tagList(modalButton("Cancel"), uiOutput(ns(paste0(id, "_confirm")), inline = TRUE))
        ))
    }
    observeEvent(input[[id]], show_picker())
    if (studio_window()) {
        observeEvent(input[[paste0(id, "_native")]], {
            path <- input[[paste0(id, "_native")]]
            req(is.character(path), length(path) == 1L, file.exists(path),
                dir.exists(path) || tolower(tools::file_ext(path)) %in% formats)
            on_open(path)
        })
    }

    output[[paste0(id, "_entries")]] <- renderUI({
        req(active())
        listing <- req(snapshot())
        folder <- location()
        position <- which(roots == folder | startsWith(folder, paste0(sub("/$", "", roots), "/")))[1L]
        root_label <- names(roots)[[position]]
        relative <- sub("^/", "", substring(folder, nchar(roots[[position]]) + 1L))
        tags$div(class = "studio-picker",
            tags$p(class = "studio-picker-path", studio_icon("folder-open"),
                   paste(c(root_label, if (nzchar(relative)) relative), collapse = " / ")),
            tags$p(class = "studio-muted", "Browse into a folder, then open it, or select a file from the list."),
            tags$div(class = "studio-file-list", role = "group", "aria-label" = "Files and folders",
                if (!length(listing$paths)) tags$p(class = "studio-file-empty", "No supported files or subfolders here."),
                lapply(seq_along(listing$paths), function(index) {
                    path <- listing$paths[[index]]
                    folder_row <- dir.exists(path)
                    up <- identical(path, listing$parent)
                    label <- if (up) "Go up one folder" else basename(path)
                    tags$button(type = "button", class = "studio-file-row",
                        "aria-pressed" = if (!folder_row) "false",
                        "data-studio-picker" = ns(paste0(id, "_entry")),
                        "data-entry" = paste(listing$revision, index, sep = ":"),
                        studio_icon(if (up) "arrow-up" else if (folder_row) "folder" else "file-lines"),
                        tags$span(label),
                        if (folder_row) studio_icon("chevron-right")
                    )
                })
            )
        )
    })
    observeEvent(input[[paste0(id, "_entry")]], {
        req(active())
        listing <- req(snapshot())
        index <- match(input[[paste0(id, "_entry")]], paste(listing$revision, seq_along(listing$paths), sep = ":"))
        req(!is.na(index))
        path <- listing$paths[[index]]
        req(within(path), file.exists(path))
        if (dir.exists(path)) browse(path) else selected(path)
    })
    output[[paste0(id, "_confirm")]] <- renderUI({
        req(active())
        file <- selected()
        tags$button(type = "button", class = "btn btn-primary",
                    "data-studio-picker" = ns(paste0(id, "_open")),
                    "data-entry" = as.character(snapshot()$revision),
                    if (is.null(file)) "Open this folder" else "Open selected file")
    })
    observeEvent(input[[paste0(id, "_open")]], {
        req(active(), identical(input[[paste0(id, "_open")]], as.character(snapshot()$revision)))
        path <- selected() %||% location()
        req(within(path), file.exists(path))
        active(FALSE)
        removeModal()
        on_open(path)
    })
    show_picker
}
