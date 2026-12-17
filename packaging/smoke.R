lock <- jsonlite::read_json("../renv.lock")
desktop_binary <- switch(Sys.info()[["sysname"]],
    Windows = "electron.exe", Darwin = "Electron.app/Contents/MacOS/Electron", Linux = "electron")
stopifnot(file.exists(file.path("../electron", desktop_binary)),
          all(file.exists(file.path("desktop", c("main.cjs", "preload.cjs", "runtime.cjs", "package.json", "start.html")))),
          !dir.exists("desktop/node_modules"))
root <- normalizePath("../runtime", winslash = "/", mustWork = TRUE)
home_path <- normalizePath(R.home(), winslash = "/", mustWork = TRUE)
stopifnot(as.character(getRversion()) == lock$R$Version,
          startsWith(paste0(home_path, "/"), paste0(root, "/")),
          identical(.libPaths(), unique(c(normalizePath(Sys.getenv("R_LIBS_USER"), winslash = "/"),
                                          normalizePath(.Library, winslash = "/")))))
for (package in names(lock$Packages)) {
    stopifnot(identical(utils::packageDescription(package, fields = "Version"), lock$Packages[[package]]$Version))
}
Sys.setenv(SCRNA_STUDIO_DESKTOP = "1")
app_env <- new.env()
app <- source("app.R", local = app_env)$value
home <- app$httpHandler(list(REQUEST_METHOD = "GET", PATH_INFO = "/"))
stopifnot(home$status == 200L, grepl("scRNA Studio", paste(home$content, collapse = " "), fixed = TRUE),
          grepl("quit_studio", paste(home$content, collapse = " "), fixed = TRUE))
demo <- scRNAStudio::read_count_folder(file.path("demo", "pbmc3k"))
stopifnot(ncol(demo$counts) > 2000L, nrow(demo$counts) > 10000L)
detected <- scRNAStudio::query_gene_counts(demo, "CD3D")
stopifnot(detected$summary$wells_tested == ncol(demo$counts), detected$summary$positive_wells > 0L)
figure <- scRNAStudio::build_cell_plot(demo, list(type = "histogram", source = "qc", x = "detected_genes", group = ""))
png_path <- tempfile(fileext = ".png")
ggplot2::ggsave(png_path, figure$plot, width = 4, height = 3)
stopifnot(figure$cells == ncol(demo$counts), file.info(png_path)$size > 0)
if (identical(Sys.info()[["sysname"]], "Linux")) {
    # A missing font can still produce a valid PNG with blank or boxed labels.
    grDevices::png(png_path, width = 240, height = 100, bg = "white")
    graphics::par(mar = rep(0, 4), family = "sans")
    graphics::plot.new()
    graphics::text(0.5, 0.5, "Studio")
    widths <- graphics::strwidth(c("WW", "ii"))
    invisible(grDevices::dev.off())
    stopifnot(widths[1] > widths[2], any(png::readPNG(png_path) < 0.5))
}
unlink(png_path)
h5_path <- tempfile(fileext = ".h5")
h5 <- hdf5r::H5File$new(h5_path, mode = "w")
h5[["count"]] <- 3L
stopifnot(h5[["count"]]$read() == 3L)
h5$close_all()
unlink(h5_path)
worker <- callr::r(function() list(home = R.home(), library = .libPaths(), seurat = as.character(packageVersion("Seurat"))),
                   libpath = .libPaths(), system_profile = FALSE, user_profile = FALSE)
stopifnot(identical(worker$home, R.home()), identical(worker$library, .libPaths()),
          identical(worker$seurat, lock$Packages$Seurat$Version))
verify_ollama <- function() {
    model_dir <- tempfile("ollama-smoke-")
    dir.create(model_dir)
    on.exit(unlink(model_dir, recursive = TRUE))
    withr::local_envvar(c(SCRNA_STUDIO_OLLAMA = NA_character_, OLLAMA_MODELS = model_dir))
    expected <- normalizePath(app_env$bundled_ollama_executable(), winslash = "/", mustWork = TRUE)
    stopifnot(identical(app_env$ollama_executable(), expected))
    # CPU-only CI runners cannot exercise the GPU. Check the installed files too.
    backend_dir <- file.path("..", "ollama", "lib", "ollama")
    if (Sys.info()[["sysname"]] == "Darwin") {
        if (Sys.info()[["machine"]] == "arm64") {
            stopifnot(file.exists("../ollama/mlx_metal_v3/mlx.metallib"),
                      file.exists("../ollama/mlx_metal_v3/libmlx.dylib"))
        }
    } else {
        windows <- .Platform$OS.type == "windows"
        required <- if (windows) "vulkan/ggml-vulkan.dll" else "vulkan/libggml-vulkan.so"
        sizes <- file.size(file.path(backend_dir, required))
        missing <- required[is.na(sizes) | sizes == 0]
        if (length(missing)) stop("Missing Ollama Vulkan files: ", paste(missing, collapse = ", "))
        bundled_cuda <- file.path(backend_dir, c("cuda_v12", "cuda_v13"))
        if (any(dir.exists(bundled_cuda))) {
            stop("Base installer must not bundle CUDA libraries directly: ",
                 paste(bundled_cuda[dir.exists(bundled_cuda)], collapse = ", "))
        }
        manifest_path <- file.path("..", "ollama", "cuda-manifest.json")
        if (!file.exists(manifest_path)) stop("Missing embedded CUDA manifest: ", manifest_path)
        manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
        expected_platform <- if (windows) "windows-x64" else "linux-x86_64"
        stopifnot(identical(manifest$schema_version, 1L),
                  identical(manifest$platform, expected_platform),
                  is.character(manifest$ollama_version), nzchar(manifest$ollama_version),
                  is.list(manifest$backends), length(manifest$backends) == 2L)
        ids <- vapply(manifest$backends, function(b) b$id %||% "", character(1L))
        stopifnot(setequal(ids, c("cuda12", "cuda13")))
        verify_dir <- Sys.getenv("SCRNA_STUDIO_VERIFY_CUDA_DIR", unset = "")
        for (b in manifest$backends) {
            stopifnot(is.character(b$filename), nzchar(b$filename),
                      is.character(b$sha256), grepl("^[0-9a-f]{64}$", b$sha256),
                      is.numeric(b$size_bytes), b$size_bytes > 0, b$size_bytes < 2147483648,
                      is.numeric(b$unpacked_bytes), b$unpacked_bytes > 0,
                      is.list(b$required_files), length(b$required_files) >= 4L)
            if (nzchar(verify_dir)) {
                arc <- file.path(verify_dir, b$filename)
                if (!file.exists(arc)) stop("Missing CUDA archive for manifest entry: ", arc)
                actual_size <- as.numeric(file.info(arc)$size)
                if (!identical(actual_size, as.numeric(b$size_bytes))) {
                    stop("CUDA archive size mismatch for ", b$filename, ": ", actual_size, " != ", b$size_bytes)
                }
                con <- file(arc, open = "rb")
                actual_sha <- tryCatch(paste(as.character(openssl::sha256(con)), collapse = ""),
                                       finally = close(con))
                if (!identical(actual_sha, b$sha256)) {
                    stop("CUDA archive SHA-256 mismatch for ", b$filename)
                }
                entries <- if (identical(b$format, "zip")) {
                    gsub("\\\\", "/", utils::unzip(arc, list = TRUE)$Name)
                } else {
                    utils::untar(arc, list = TRUE)
                }
                for (rf in unlist(b$required_files, use.names = FALSE)) {
                    expected_entry <- paste0(b$subdir, "/", rf)
                    if (!(expected_entry %in% entries)) {
                        stop("CUDA archive ", b$filename, " is missing ", expected_entry)
                    }
                }
                if (!("notices/CUDA_NOTICE.txt" %in% entries)) {
                    stop("CUDA archive ", b$filename, " is missing notices/CUDA_NOTICE.txt")
                }
            }
        }
    }
    server <- app_env$start_local_ollama()
    on.exit(server$process$kill_tree(), add = TRUE, after = FALSE)
    models <- tryCatch(app_env$ollama_request(server$port, "tags", startup = TRUE), error = function(e) {
        stop(conditionMessage(e), "\n", paste(server$process$read_error_lines(), collapse = "\n"), call. = FALSE)
    })
    stopifnot(is.list(models$models), !length(models$models),
              any(grepl("cloud disabled.*true", server$process$read_error_lines(), ignore.case = TRUE)))
}
verify_ollama()
cat("Installed runtime, locked libraries, Shiny, PBMC demo, gene query, plot export, HDF5, R worker, and bundled Ollama passed.\n")
