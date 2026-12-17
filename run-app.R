source("ui/network.R", local = TRUE)

studio_open_startup_splash <- function(port) {
    target_url <- sprintf("http://127.0.0.1:%d/", as.integer(port))
    probe_url <- sprintf("http://127.0.0.1:%d/favicon.svg", as.integer(port))
    logo_svg <- if (file.exists("www/favicon.svg")) {
        paste(readLines("www/favicon.svg", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    } else ""
    html <- paste0(
        '<!DOCTYPE html><html lang="en"><head><meta charset="utf-8">',
        '<meta name="viewport" content="width=device-width,initial-scale=1">',
        '<title>Starting scRNA Studio…</title>',
        '<style>',
        ':root{--bg:#f6f7fb;--card:#ffffff;--ink:#20233b;--muted:#5e657b;--accent:#5946ce;--line:#e2e4ee;--track:#e8e7f8;}',
        '@media(prefers-color-scheme:dark){:root{--bg:#151624;--card:#1d2032;--ink:#f0effb;--muted:#b0b4ca;--accent:#9b8cff;--line:#35394e;--track:#2a2d47;}}',
        '*{box-sizing:border-box;}html,body{height:100%;margin:0;font-family:Inter,system-ui,-apple-system,Segoe UI,Roboto,sans-serif;background:var(--bg);color:var(--ink);}',
        'body{display:grid;place-items:center;padding:1.5rem;}',
        '.card{width:min(100%,26rem);background:var(--card);border:1px solid var(--line);border-radius:1.2rem;padding:2.25rem 2rem;text-align:center;box-shadow:0 18px 46px rgba(25,20,68,.14);}',
        '.logo{width:76px;height:76px;margin:0 auto 1.15rem;display:grid;place-items:center;animation:float 2.6s ease-in-out infinite;}',
        '.logo svg{width:76px;height:76px;display:block;}',
        'h1{margin:0 0 .3rem;font-size:1.45rem;font-weight:760;letter-spacing:-.03em;}',
        '.sub{margin:0 0 1.45rem;color:var(--muted);font-size:.9rem;}',
        '.bar{position:relative;height:.42rem;border-radius:999px;background:var(--track);overflow:hidden;margin:0 auto 1rem;}',
        '.bar::after{content:"";position:absolute;inset:0 auto 0 0;width:42%;border-radius:999px;background:linear-gradient(90deg,#5946ce,#14b8a6);animation:slide 1.35s ease-in-out infinite;}',
        '.status{margin:0;font-size:.86rem;color:var(--muted);min-height:1.3em;}',
        '.fallback{margin-top:1.15rem;font-size:.8rem;color:var(--muted);display:none;}',
        '.fallback a{color:var(--accent);font-weight:600;}',
        '@keyframes slide{0%{transform:translateX(-110%);}100%{transform:translateX(260%);}}',
        '@keyframes float{0%,100%{transform:translateY(0);}50%{transform:translateY(-4px);}}',
        '</style></head><body><main class="card" role="status" aria-live="polite">',
        '<div class="logo" aria-hidden="true">', logo_svg, '</div>',
        '<h1>scRNA Studio</h1>',
        '<p class="sub">Local Single-Cell &amp; Plate RNA-seq Workspace</p>',
        '<div class="bar" aria-hidden="true"></div>',
        '<p class="status" id="st">Starting R &amp; Seurat environment…</p>',
        '<p class="fallback" id="fb">Taking longer than expected? <a href="', target_url, '">Open workspace manually</a></p>',
        '</main><script>',
        'const targetUrl="', target_url, '";',
        'const probeUrl="', probe_url, '";',
        'const st=document.getElementById("st"),fb=document.getElementById("fb");',
        'const started=Date.now();let done=false;',
        'function updateHint(){if(done)return;const s=(Date.now()-started)/1000;',
        'if(s>20){st.textContent="Still preparing R & interface theme (first launch can take a moment)…";fb.style.display="block";}',
        'else if(s>8){st.textContent="Preparing Shiny workspace & theme…";}',
        'else if(s>3){st.textContent="Loading Seurat & analysis modules…";}}',
        'function probe(){if(done)return;updateHint();const img=new Image();',
        'img.onload=()=>{done=true;st.textContent="Opening scRNA Studio…";window.location.replace(targetUrl);};',
        'img.onerror=()=>{setTimeout(probe,260);};',
        'img.src=probeUrl+"?t="+Date.now();}',
        'setTimeout(probe,220);',
        '</script></body></html>'
    )
    splash_file <- file.path(tempdir(), "scrna-studio-splash.html")
    tryCatch({
        writeLines(html, splash_file, useBytes = TRUE)
        norm <- normalizePath(splash_file, winslash = "/", mustWork = TRUE)
        splash_url <- if (.Platform$OS.type == "windows") {
            paste0("file:///", utils::URLencode(norm))
        } else {
            paste0("file://", utils::URLencode(norm))
        }
        utils::browseURL(splash_url)
        TRUE
    }, error = function(e) FALSE)
}

args <- commandArgs(trailingOnly = TRUE)
# Installed browser launchers may also receive --window alongside --lan.
if ("--desktop" %in% args) args <- setdiff(args, "--window")
if ("--window" %in% args) {
    key <- Sys.getenv("SCRNA_STUDIO_WINDOW_KEY")
    if (!grepl("^[0-9a-f]{64}$", key)) stop("Launch the window from scRNA Studio.")
    options(scrna.window = TRUE, shiny.sharedSecret = key)
    Sys.unsetenv("SCRNA_STUDIO_WINDOW_KEY")
    rm(key)
}
settings <- studio_resolve_network_settings(args)
desktop <- settings$desktop
host <- settings$host
port <- settings$port

if (desktop) Sys.setenv(SCRNA_STUDIO_DESKTOP = "1")
Sys.setenv(SCRNA_STUDIO_SUPERVISED = "1")

first_launch <- TRUE
repeat {
    active_port <- if (is.null(port)) httpuv::randomPort() else as.integer(port)
    Sys.setenv(SCRNA_STUDIO_ACTIVE_HOST = host, SCRNA_STUDIO_ACTIVE_PORT = as.character(active_port))

    if (identical(host, "0.0.0.0") && !nzchar(Sys.getenv("SCRNA_STUDIO_CONTAINER"))) {
        cat(sprintf("scRNA Studio listening on all interfaces (port %d):\n", active_port))
        cat(sprintf("  Local: http://127.0.0.1:%d\n", active_port))
        ips <- studio_detect_lan_ips()
        if (length(ips)) {
            for (ip in ips) cat(sprintf("  LAN:   http://%s:%d\n", ip, active_port))
        } else {
            cat(sprintf("  LAN:   http://<this-machine-ip>:%d\n", active_port))
        }
        cat("Note: Anyone on your local network (as permitted by your firewall) can access this session while it is running.\n")
    }

    launch_now <- desktop && first_launch && !studio_window()
    first_launch <- FALSE
    splash_opened <- if (launch_now) studio_open_startup_splash(active_port) else FALSE

    # Shiny calls this function only after the listener has successfully bound.
    launcher <- if (studio_window()) function(url) {
        cat("STUDIO_READY ", url, "\n", sep = "")
        flush(stdout())
    } else launch_now && !splash_opened

    res <- NULL
    for (attempt in 1:3) {
        err <- NULL
        res <- tryCatch(
            shiny::runApp(".", host = host, port = active_port, launch.browser = launcher),
            error = function(e) { err <<- e; NULL }
        )
        if (is.null(err)) break
        if (attempt < 3L) {
            if (studio_window()) {
                active_port <- httpuv::randomPort()
                Sys.setenv(SCRNA_STUDIO_ACTIVE_PORT = as.character(active_port))
            }
            Sys.sleep(0.35)
        } else if (!is.null(port)) {
            warning(sprintf("Could not bind port %d (%s); falling back to an available port on %s.",
                            active_port, conditionMessage(err), host), call. = FALSE)
            active_port <- httpuv::randomPort()
            Sys.setenv(SCRNA_STUDIO_ACTIVE_PORT = as.character(active_port))
            res <- shiny::runApp(".", host = host, port = active_port, launch.browser = launch_now)
        } else {
            stop(err)
        }
    }

    if (!studio_window() && is.list(res) && isTRUE(res$restart)) {
        host <- if (isTRUE(res$lan)) "0.0.0.0" else "127.0.0.1"
        port <- if (!is.null(res$port)) as.integer(res$port) else if (isTRUE(res$lan)) 3838L else NULL
        Sys.sleep(0.25)
        next
    }
    break
}
