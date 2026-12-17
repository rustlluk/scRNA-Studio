studio_detect_lan_ips <- function() {
    ips <- character()
    sysname <- Sys.info()[["sysname"]]
    if (is.null(sysname)) sysname <- ""
    if (identical(sysname, "Linux")) {
        if (nzchar(Sys.which("hostname"))) {
            out <- tryCatch(system2("hostname", "-I", stdout = TRUE, stderr = FALSE), error = function(e) "")
            ips <- unlist(strsplit(paste(out, collapse = " "), "\\s+"), use.names = FALSE)
        }
        if (!length(ips) && nzchar(Sys.which("ip"))) {
            out <- tryCatch(system2("ip", c("-4", "-o", "addr", "show", "scope", "global"),
                                    stdout = TRUE, stderr = FALSE), error = function(e) character())
            hits <- regmatches(out, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+", out))
            ips <- hits
        }
    } else if (identical(sysname, "Darwin") && nzchar(Sys.which("ifconfig"))) {
        out <- tryCatch(system2("ifconfig", stdout = TRUE, stderr = FALSE), error = function(e) character())
        hits <- regmatches(out, regexpr("inet [0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+", out))
        ips <- sub("^inet ", "", hits)
    } else if (identical(sysname, "Windows") && nzchar(Sys.which("ipconfig"))) {
        out <- tryCatch(system2("ipconfig", stdout = TRUE, stderr = FALSE), error = function(e) character())
        v4_lines <- out[grepl("IPv4|\\(IPv4|v4", out, ignore.case = TRUE)]
        hits <- regmatches(v4_lines, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+", v4_lines))
        ips <- hits
    }
    ips <- ips[grepl("^[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+$", ips)]
    ips <- ips[!startsWith(ips, "127.") & !startsWith(ips, "0.") &
               !startsWith(ips, "169.254.") & !startsWith(ips, "255.")]
    unique(ips)
}

studio_network_config_path <- function() {
    override <- Sys.getenv("SCRNA_STUDIO_NET_CONFIG", "")
    if (nzchar(override)) return(override)
    file.path(tools::R_user_dir("scRNAStudio", "config"), "network.json")
}

studio_read_network_config <- function(path = studio_network_config_path()) {
    if (!nzchar(path) || !file.exists(path)) return(NULL)
    cfg <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE), error = function(e) NULL)
    if (!is.list(cfg) || !is.logical(cfg$lan) || length(cfg$lan) != 1L || is.na(cfg$lan)) return(NULL)
    port <- suppressWarnings(as.integer(cfg$port))
    if (length(port) != 1L || is.na(port) || port < 1L || port > 65535L) port <- NULL
    list(lan = isTRUE(cfg$lan), port = port)
}

studio_write_network_config <- function(lan, port = 3838L, path = studio_network_config_path()) {
    if (!nzchar(path)) return(invisible(FALSE))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    payload <- list(lan = isTRUE(lan))
    port_num <- suppressWarnings(as.integer(port))
    if (length(port_num) == 1L && is.finite(port_num) && port_num >= 1L && port_num <= 65535L) {
        payload$port <- port_num
    }
    jsonlite::write_json(payload, path, auto_unbox = TRUE, pretty = TRUE)
    invisible(TRUE)
}

studio_clear_network_config <- function(path = studio_network_config_path()) {
    if (nzchar(path) && file.exists(path)) unlink(path)
    invisible(TRUE)
}

studio_parse_network_args <- function(cli_args = commandArgs(trailingOnly = TRUE)) {
    desktop <- "--desktop" %in% cli_args
    cli_lan <- if ("--lan" %in% cli_args) TRUE else if ("--local" %in% cli_args) FALSE else NA
    cli_port <- NULL
    eq <- grep("^--port=[0-9]+$", cli_args, value = TRUE)
    if (length(eq)) {
        cli_port <- as.integer(sub("^--port=", "", eq[[1L]]))
    } else {
        idx <- which(cli_args == "--port")
        if (length(idx) && idx[[1L]] < length(cli_args) && grepl("^[0-9]+$", cli_args[[idx[[1L]] + 1L]])) {
            cli_port <- as.integer(cli_args[[idx[[1L]] + 1L]])
        }
    }
    if (!is.null(cli_port) && (!is.finite(cli_port) || cli_port < 1L || cli_port > 65535L)) cli_port <- NULL
    list(desktop = desktop, cli_lan = cli_lan, cli_port = cli_port)
}

studio_resolve_network_settings <- function(cli_args = commandArgs(trailingOnly = TRUE),
                                            config = studio_read_network_config(),
                                            env_host = Sys.getenv("SCRNA_STUDIO_HOST", ""),
                                            env_port = Sys.getenv("SCRNA_STUDIO_PORT", "")) {
    parsed <- studio_parse_network_args(cli_args)
    # A window owns a private server. Never inherit a web binding or a saved LAN port.
    if ("--window" %in% cli_args) {
        return(list(desktop = TRUE, lan = FALSE, host = "127.0.0.1", port = NULL))
    }
    desktop <- parsed$desktop
    lan <- if (!is.na(parsed$cli_lan)) {
        parsed$cli_lan
    } else if (!is.null(config)) {
        isTRUE(config$lan)
    } else {
        identical(env_host, "0.0.0.0")
    }
    host <- if (lan) "0.0.0.0" else if (!is.na(parsed$cli_lan) && !parsed$cli_lan) "127.0.0.1" else {
        if (nzchar(env_host) && !identical(env_host, "0.0.0.0")) env_host else "127.0.0.1"
    }
    env_port_num <- suppressWarnings(as.integer(env_port))
    if (length(env_port_num) != 1L || is.na(env_port_num) || env_port_num < 1L || env_port_num > 65535L) {
        env_port_num <- NULL
    }
    port <- if (!is.null(parsed$cli_port)) {
        parsed$cli_port
    } else if (!is.null(config$port) && is.na(parsed$cli_lan)) {
        config$port
    } else if (!is.null(env_port_num)) {
        env_port_num
    } else if (lan || !desktop) {
        3838L
    } else {
        NULL
    }
    list(desktop = desktop, lan = lan, host = host, port = port)
}

studio_window <- function() isTRUE(getOption("scrna.window"))

studio_current_network_status <- function(session = NULL) {
    in_container <- identical(Sys.getenv("SCRNA_STUDIO_CONTAINER"), "1")
    supervised <- identical(Sys.getenv("SCRNA_STUDIO_SUPERVISED"), "1")
    desktop <- identical(Sys.getenv("SCRNA_STUDIO_DESKTOP"), "1")
    if (in_container) {
        bind <- Sys.getenv("SCRNA_STUDIO_DOCKER_BIND", "127.0.0.1")
        lan <- identical(bind, "0.0.0.0")
        port_raw <- Sys.getenv("SCRNA_STUDIO_HOST_PORT", "")
        port <- suppressWarnings(as.integer(port_raw))
        if (length(port) != 1L || is.na(port)) {
            port <- suppressWarnings(as.integer(session$clientData$url_port %||% "3838"))
        }
        host <- bind
    } else {
        host <- Sys.getenv("SCRNA_STUDIO_ACTIVE_HOST", Sys.getenv("SCRNA_STUDIO_HOST", "127.0.0.1"))
        lan <- identical(host, "0.0.0.0")
        port <- suppressWarnings(as.integer(Sys.getenv("SCRNA_STUDIO_ACTIVE_PORT", "")))
        if (length(port) != 1L || is.na(port)) {
            port <- suppressWarnings(as.integer(session$clientData$url_port %||% "3838"))
        }
    }
    if (length(port) != 1L || is.na(port) || port < 1L) port <- 3838L
    saved <- studio_read_network_config()
    list(
        in_container = in_container,
        supervised = supervised,
        desktop = desktop,
        lan = lan,
        host = host,
        port = port,
        ips = if (in_container) character() else studio_detect_lan_ips(),
        saved_config = saved
    )
}

studio_network_modal_ui <- function(status, client_host = "") {
    if (studio_window()) {
        return(modalDialog(
            title = "Network & Local Sharing", easyClose = TRUE,
            tags$div(class = "studio-network-modal",
                tags$h5("This desktop window is local only"),
                tags$p("Start a separate web app to work in a browser or connect from another computer. The web app keeps running when you close this window."),
                tags$p("Save your project first. In the browser, use Resume a project to open the saved .rds file on this computer."),
                tags$p("For workstation access, choose Local only in the browser, enable Local network and copy the LAN address."),
                tags$p(class = "alert alert-warning",
                    "LAN mode has no sign-in. Anyone who can reach Studio can browse files and run R code. Use only a trusted network.")),
            footer = tagList(modalButton("Close"),
                tags$button(id = "start_web", type = "button", class = "btn btn-primary",
                            "data-bs-dismiss" = "modal", "Start web app"))))
    }
    lan_urls <- if (length(status$ips)) sprintf("http://%s:%d", status$ips, status$port) else character()
    local_url <- sprintf("http://127.0.0.1:%d", status$port)
    modalDialog(
        title = "Network & Local Sharing",
        size = "m",
        easyClose = TRUE,
        tags$div(class = "studio-network-modal",
            tags$p(class = "alert alert-warning",
                "LAN mode has no sign-in. Anyone who can reach the app can browse files and run R code with the app's permissions. Only enable it on a trusted network."),
            studio_alert(
                if (status$lan) "warning" else "info",
                if (status$lan) {
                    sprintf("Listening on local network (0.0.0.0:%d)", status$port)
                } else {
                    sprintf("Local only (127.0.0.1:%d)", status$port)
                },
                if (status$lan) {
                    tagList(
                        tags$p("Other computers or tablets on your local network can open scRNA Studio at:"),
                        tags$div(class = "studio-url-list",
                            lapply(c(lan_urls, local_url), function(u) {
                                tags$div(class = "studio-url-chip",
                                    tags$code(u),
                                    tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                                                "data-studio-copy" = u, "Copy"))
                            }),
                            if (!length(lan_urls)) {
                                tags$p(class = "studio-muted small mb-0",
                                       sprintf("Use this machine's LAN IPv4 address with port %d.", status$port))
                            }
                        )
                    )
                } else {
                    tags$p("Only browsers running on this same computer can connect. Switch to Local network below if you want to run scRNA Studio on a workstation and connect from a laptop.")
                }
            ),
            if (status$in_container) {
                tagList(
                    tags$p(class = "studio-muted small",
                        "You are running inside the Docker development container. Host port publishing is set when starting Docker:"),
                    tags$pre(class = "p-2 rounded border small",
                        if (status$lan) "./dev app 3838\n# or default localhost only" else "./dev app --lan\n./dev app 3838 --lan"),
                    tags$p(class = "studio-muted small mb-0",
                        "Desktop installers (Linux AppImage / .deb, macOS .app, Windows .exe) and native R launches can switch directly from this dialog.")
                )
            } else if (status$supervised) {
                tagList(
                    radioButtons("network_mode", "Access mode",
                        choices = c(
                            "Local only (127.0.0.1) — only this computer" = "local",
                            "Local network (0.0.0.0) — allow laptops/devices on your LAN" = "lan"
                        ),
                        selected = if (status$lan) "lan" else "local"),
                    numericInput("network_port", "Port (for LAN or fixed local URL)",
                                 value = status$port %||% 3838L, min = 1024L, max = 65535L, step = 1L),
                    checkboxInput("network_remember", "Remember this setting for future launches",
                                  value = !is.null(status$saved_config)),
                    if (!status$lan && length(status$ips)) {
                        tags$p(class = "studio-muted small",
                               paste("Detected LAN IPv4 addresses on this computer:", paste(status$ips, collapse = ", ")))
                    },
                    tags$div(class = "alert alert-secondary small mb-0",
                        tags$strong("Before switching:"),
                        tags$ul(class = "mb-0 ps-3 mt-1",
                            tags$li("Applying restarts the local Shiny server and clears unsaved in-memory results — click Save project (.rds) first if needed."),
                            tags$li("Make sure your OS firewall (Windows Defender, macOS Firewall, or Linux ufw) allows incoming TCP connections on this port."),
                            tags$li("Switch back to Local only when finished.")
                        )
                    )
                )
            } else {
                tagList(
                    tags$p(class = "studio-muted small",
                        "This session was started directly outside the scRNA Studio launcher, so live network switching is disabled."),
                    tags$pre(class = "p-2 rounded border small", "Rscript run-app.R --lan --port 3838")
                )
            }
        ),
        footer = tagList(
            modalButton("Close"),
            if (!status$in_container && status$supervised) {
                actionButton("apply_network_mode", "Apply & restart server", class = "btn-primary")
            }
        )
    )
}
