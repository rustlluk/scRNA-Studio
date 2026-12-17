library(scRNAStudio)

lock <- jsonlite::read_json("renv.lock")
library_dir <- "/opt/scrna-studio/library"
stopifnot(as.character(getRversion()) == lock$R$Version,
          identical(.libPaths(), c(library_dir, .Library)))
for (package in names(lock$Packages)) {
    version <- utils::packageDescription(package, fields = "Version")
    if (!identical(version, lock$Packages[[package]]$Version)) {
        stop("Locked package version differs for ", package, ": ", version)
    }
}

temp_parent <- tempfile("count-samples-")
dir.create(temp_parent)
for (i in c(3L, 1L, 2L)) {
    folder <- file.path(temp_parent, paste0("batch-", i))
    dir.create(folder)
    order <- if (i == 2L) 2:1 else 1:2
    Matrix::writeMM(Matrix::sparseMatrix(i = 1:2, j = c(1L, 1L), x = c(i, 10 * i)[order]),
                    file.path(folder, "matrix.mtx"))
    writeLines(c("gene-a\tA", "gene-b\tB")[order], file.path(folder, "genes.tsv"))
    writeLines("shared-barcode", file.path(folder, "barcodes.tsv"))
}
combined <- read_count_folder(temp_parent)
stopifnot(identical(combined$wells$sample, paste0("batch-", 1:3)),
          identical(colnames(combined$counts), paste0("batch-", 1:3, "-shared-barcode")),
          identical(unname(as.matrix(combined$counts)), rbind(c(1, 2, 3), c(10, 20, 30))))
metadata_file <- tempfile(fileext = ".csv")
writeLines(c("well,donor group", "batch-3-shared-barcode,02", "batch-1-shared-barcode,01"), metadata_file)
combined <- attach_count_metadata(combined, metadata_file)
stopifnot(identical(combined$wells[["donor group"]], c("01", NA, "02")))
writeLines(c("sample,treatment", "batch-2,treated"), metadata_file)
stopifnot(identical(attach_count_metadata(combined, metadata_file)$wells$treatment, c(NA, "treated", NA)))
writeLines(c("sample,barcode,treatment", "batch-1,shared-barcode,control"), metadata_file)
stopifnot(identical(attach_count_metadata(combined, metadata_file)$wells$treatment, c("control", NA, NA)))
writeLines(c("barcode,treatment", "shared-barcode,control"), metadata_file)
stopifnot(grepl("several samples", tryCatch(attach_count_metadata(combined, metadata_file),
                                         error = conditionMessage), fixed = TRUE))
writeLines(c("well,condition", "unknown,control"), metadata_file)
stopifnot(inherits(try(attach_count_metadata(combined, metadata_file), silent = TRUE), "try-error"))
single <- read_count_folder(file.path(temp_parent, "batch-1"))
stopifnot(identical(single$counts, Seurat::Read10X(file.path(temp_parent, "batch-1"))))
count_csv <- tempfile(fileext = ".csv")
writeLines(c("gene,shared-barcode", "A,1", "B,10"), count_csv)
stopifnot(identical(read_count_sample(count_csv)$counts, single$counts),
          identical(read_integration_reference(count_csv)$counts, single$counts))
mapping <- file.path(temp_parent, "different-name.csv")
writeLines(c('"","Sequence","Number","wellID"', '"1","shared-barcode",1,"A12"',
             '"2","unused-barcode",2,"B4"'), mapping)
stopifnot(identical(find_barcode_label_tables(temp_parent), mapping))
renamed <- rename_count_cells(combined, mapping)
stopifnot(identical(renamed$wells$well, paste0("batch-", 1:3, "-A12")),
          identical(colnames(renamed$counts), renamed$wells$well),
          identical(renamed$counts@x, combined$counts@x),
          identical(renamed$wells$barcode, combined$wells$barcode),
          all(renamed$wells$well_row == "A"), all(renamed$wells$well_column == "12"))
single_renamed <- rename_count_cells(single, mapping)
stopifnot(identical(colnames(single_renamed$counts), "A12"))
writeLines(c("sample,barcode,cell_label", "batch-2,shared-barcode,Renamed"), mapping)
partial <- rename_count_cells(combined, mapping)
stopifnot(identical(partial$wells$well, c("batch-1-shared-barcode", "batch-2-Renamed", "batch-3-shared-barcode")))
unlink(mapping)
incomplete <- file.path(temp_parent, "batch-4")
dir.create(incomplete)
writeLines("only-barcode", file.path(incomplete, "barcodes.tsv"))
stopifnot(grepl("Missing matrix", tryCatch(read_count_folder(temp_parent), error = conditionMessage)))

set.seed(173)
genes <- c("Cd4", "Cd8a", "Ccr7", "Cd3e", "Cd3d", "MT-Test", "Zero", paste0("Gene", 1:493))
cells <- paste0("Cell", 1:180)
counts <- matrix(rpois(length(genes) * length(cells), lambda = 1.5),
                 nrow = length(genes), dimnames = list(genes, cells))
for (i in 1:3) {
    columns <- seq.int(60 * (i - 1) + 1, 60 * i)
    rows <- seq.int(35 * (i - 1) + 8, 35 * i + 7)
    counts[rows, columns] <- counts[rows, columns] + 8L
}
counts["Zero", ] <- 0L
matrix_file <- tempfile(fileext = ".rds")
saveRDS(counts, matrix_file)
project <- read_integration_reference(matrix_file)
project <- set_count_metadata(project, "condition", cells, rep(c("baseline", "treated"), 90L))
project <- set_count_metadata(project, "donor group", cells, rep(c("01", "02"), each = 90L))
settings <- list(genes = c("Cd4", "Zero", "Missing"), threshold = 1,
                 group_by = "donor group", filters = list(condition = "baseline"))
result <- do.call(query_gene_counts, c(list(sample = project), settings))
selection <- cells[project$wells$condition == "baseline" & project$wells[["donor group"]] == "01"]
expected <- counts["Cd4", selection]
group <- subset(result$summary, gene == "Cd4" & group == "01")
stopifnot(group$wells_tested == 45L, group$total_count == sum(expected),
          group$positive_wells == sum(expected > 1), group$positive_count == sum(expected[expected > 1]),
          all(result$summary$total_count[result$summary$gene == "Zero"] == 0),
          all(is.na(result$summary$total_count[result$summary$gene == "Missing"])))
normalized <- query_gene_counts(project, "Cd4", layer = "data")
direct <- Seurat::NormalizeData(Seurat::CreateSeuratObject(project$counts), verbose = FALSE)
stopifnot(isTRUE(all.equal(normalized$wells$count,
                          as.numeric(SeuratObject::LayerData(direct, layer = "data")["Cd4", ]))))

checkpoint <- tempfile(fileext = ".rds")
save_count_project(checkpoint, project, settings)
reopened <- open_count_project(checkpoint)
stopifnot(identical(reopened$sample, project), identical(reopened$query, settings))

h5_path <- tempfile(fileext = ".h5")
h5 <- hdf5r::H5File$new(h5_path, mode = "w")
matrix_group <- h5$create_group("matrix")
matrix_group[["data"]] <- c(2L, 7L)
matrix_group[["indices"]] <- c(0L, 1L)
matrix_group[["indptr"]] <- c(0L, 1L, 2L)
matrix_group[["shape"]] <- c(2L, 2L)
matrix_group[["barcodes"]] <- c("a", "b")
features <- matrix_group$create_group("features")
features[["id"]] <- c("g1", "g2")
features[["name"]] <- c("First", "Second")
features[["feature_type"]] <- c("Gene Expression", "Gene Expression")
h5$close_all()
small_sample <- read_count_sample(h5_path)
stopifnot(identical(unname(as.matrix(small_sample$counts)), matrix(c(2, 0, 0, 7), nrow = 2L)),
          all(is.na(qc_metrics(small_sample)$percent_mito)))
rownames(small_sample$counts)[1L] <- "mt-test"
small_qc <- qc_metrics(small_sample)
stopifnot(identical(small_qc$percent_mito, c(100, 0)),
          identical(filter_qc(small_qc, max_mito = 50)$retained, c(FALSE, TRUE)))
flagged_sample <- set_count_metadata(small_sample, "well_type", c("a", "b"), c("Empty", "Sample"))
flagged_qc <- evaluate_qc(flagged_sample, list(min_features = 1, max_features = Inf, min_counts = 1,
                                               max_counts = Inf, max_mito = 100, exclude_non_sample = TRUE))
stopifnot(identical(flagged_qc$non_sample_excluded, c(TRUE, FALSE)),
          identical(flagged_qc$retained, c(FALSE, TRUE)))
flagged_sample2 <- set_count_metadata(small_sample, "qc_exclude", "b", "TRUE")
stopifnot(identical(qc_metrics(flagged_sample2, exclude_non_sample = TRUE)$non_sample_excluded, c(FALSE, TRUE)))

qc_settings <- list(filters = list(), min_features = 1, max_features = Inf,
                    min_counts = 1, max_counts = Inf, max_mito = 100)
qc <- evaluate_qc(project, qc_settings)
stopifnot(identical(qc$total_counts, unname(Matrix::colSums(project$counts))),
          identical(qc$detected_genes, unname(Matrix::colSums(project$counts > 0))),
          all(qc$retained))
save_count_project(checkpoint, project, settings, qc = qc_settings)
stopifnot(identical(open_count_project(checkpoint)$qc, qc_settings), is.null(reopened$qc))
profiles <- list(a = utils::modifyList(qc_settings, list(filters = list(condition = "baseline"))),
                 b = utils::modifyList(qc_settings, list(filters = list(condition = "treated"))))
comparison <- compare_qc(project, profiles$a, profiles$b, group_by = "donor group", genes = "Cd4",
                         gate = list(required = "Cd4"))
stopifnot(identical(comparison$retention$a_only, c(90L, 45L, 45L)),
          identical(comparison$retention$b_only, c(90L, 45L, 45L)),
          all(comparison$retention$both == 0L), all(comparison$detection$tested > 0L))
save_count_project(checkpoint, project, settings, qc_profiles = profiles)
stopifnot(identical(open_count_project(checkpoint)$qc_profiles, profiles))
legacy_path <- tempfile(fileext = ".rds")
save_count_project(legacy_path, project, bubble_plot = list(layout = "Retired", gates = list("Saved" = list(list(required = "Cd4")))))
legacy <- open_count_project(legacy_path)
stopifnot(is.null(legacy$bubble_plot), identical(legacy$legacy_bubble_plot$gates$Saved[[1L]]$required, "Cd4"))

population_settings <- list(required = "Cd4", any_of = c("Cd3e", "Cd3d"), forbidden = "Cd8a",
                            filters = list(condition = "baseline"), group_by = "donor group",
                            expression_gene = "Cd4", receptors = "Ccr7", label = "CD4 gate")
population <- do.call(query_population, c(list(sample = project), population_settings))
ids <- project$wells$well[project$wells$condition == "baseline"]
m <- counts[, ids]
matches <- m["Cd4", ] > 0 & (m["Cd3e", ] > 0 | m["Cd3d", ] > 0) & m["Cd8a", ] == 0
pooled <- subset(population$summary, group == "Pooled")
stopifnot(identical(population$wells$well[population$wells$matched], ids[matches]),
          pooled$matched[1L] == sum(matches), pooled$denominator[1L] == length(ids),
          pooled$matched[2L] == sum(m["Ccr7", matches] > 0), pooled$denominator[2L] == sum(matches),
          setequal(population$summary$group, c("Pooled", "01", "02")))
unknown <- query_population(project, required = "Cd4", forbidden = "Missing", filters = list(condition = "baseline"))
stopifnot(all(is.na(unknown$wells$matched[m["Cd4", ] > 0])),
          all(!unknown$wells$matched[m["Cd4", ] == 0]), is.na(unknown$summary$percent[1L]))
filtered_population <- query_population(project, required = "Cd4", qc = qc_settings)
stopifnot(identical(filtered_population$wells$well, qc$well[qc$retained]))
saved_population_path <- tempfile(fileext = ".rds")
save_count_project(saved_population_path, project, population = population_settings)
stopifnot(identical(open_count_project(saved_population_path)$population, population_settings))
selected_plot <- list(type = "scatter", source = "expression", x = "Cd4", y = "Ccr7",
                      group = "donor group", layer = "counts", qc = profiles$a, population = population_settings)
gated_plot <- build_cell_plot(project, selected_plot)
stopifnot(identical(gated_plot$table$cell, ids[matches]),
          identical(gated_plot$table$x_value, unname(as.numeric(m["Cd4", matches]))),
          inherits(gated_plot$plot, "ggplot"))
dot_from_gate <- bubble_plot_data(project, "Cd4", population = population_settings, qc = profiles$a)
stopifnot(dot_from_gate$table$denominator == sum(matches))
save_count_project(checkpoint, project, plot = selected_plot)
stopifnot(identical(open_count_project(checkpoint)$plot, selected_plot))
qc_excluded <- evaluate_qc(project, utils::modifyList(qc_settings, list(exclude = list(well = "Cell1", condition = "treated"))))
stopifnot(!any(qc_excluded$well == "Cell1"), !any(qc_excluded$condition == "treated"),
          nrow(qc_excluded) == sum(project$wells$condition != "treated" & project$wells$well != "Cell1"))
pop_excluded <- query_population(project, required = "Cd4",
                                 exclude = list(well = c("Cell1", "Cell3"), "donor group" = "02"))
expected_pop_wells <- project$wells$well[!project$wells$well %in% c("Cell1", "Cell3") & project$wells[["donor group"]] != "02"]
stopifnot(setequal(pop_excluded$wells$well, expected_pop_wells),
          subset(pop_excluded$summary, group == "Pooled")$denominator[1L] == length(expected_pop_wells))
gc_excluded <- query_gene_counts(project, "Cd4", exclude = list(condition = "treated", well = "Cell1"))
stopifnot(nrow(gc_excluded$wells) == sum(project$wells$condition == "baseline" & project$wells$well != "Cell1"),
          !any(gc_excluded$wells$well == "Cell1"), !any(gc_excluded$wells$condition == "treated"))
plot_excluded <- build_cell_plot(project, c(selected_plot, list(exclude = list(well = ids[matches][1L]))))
stopifnot(!ids[matches][1L] %in% plot_excluded$table$cell, plot_excluded$cells == sum(matches) - 1L)
clustered_excluded <- cluster_sample(project, qc_settings, dimensions = 6L, variable_features = 200L,
                                       exclude = list(well = "Cell1", condition = "treated"))
stopifnot(!any(colnames(clustered_excluded) == "Cell1"),
          !any(clustered_excluded$condition == "treated"))
clustered_gated <- cluster_sample(project, qc_settings, dimensions = 6L, variable_features = 200L,
                                    population = list(required = "Cd4", exclude = list(well = "Cell1")))
stopifnot(!any(colnames(clustered_gated) == "Cell1"),
          all(project$counts["Cd4", colnames(clustered_gated)] > 0))

library(shiny)
app <- source("app.R", local = new.env())$value
stopifnot(inherits(app, "shiny.appobj"))
source("ui/parameter-catalog.R")
source("ui/query-controls.R")
source("ui/r-code-scripts.R")
source("ui/r-code-worker.R")
source("ui/r-code.R")
source("ui/path-picker.R")
local({
    unavailable <- function() stop("Drive enumeration unavailable")
    stopifnot(identical(studio_file_roots(FALSE, unavailable), c(Workspace = getwd())),
              identical(studio_file_roots(TRUE, unavailable), c(Home = path.expand("~"))),
              identical(studio_file_roots(TRUE, function() c(Data = tempdir(), Duplicate = tempdir())),
                        c(Home = path.expand("~"), Data = tempdir())))
})
source("ui/plate-editor.R")
source("ui/import.R")
source("ui/local-help.R")
check_dev_ollama <- function() {
    models <- tempfile("ollama-models-")
    dir.create(models)
    on.exit(unlink(models, recursive = TRUE))
    withr::local_envvar(c(OLLAMA_MODELS = models))
    stopifnot(nzchar(ollama_executable()))
    service <- start_local_ollama()
    on.exit(service$process$kill_tree(), add = TRUE, after = FALSE)
    tags <- ollama_request(service$port, "tags", startup = TRUE)
    stopifnot(is.list(tags$models), !length(tags$models),
              any(grepl("cloud disabled.*true", service$process$read_error_lines(), ignore.case = TRUE)))
    cat("Passed offline Ollama startup and empty model discovery.\n")
}
check_dev_ollama()
local({
    placement <- function(vram, size = 100) {
        ps <- list(models = list(list(name = "embedding", size_vram = 0, size = 10),
                                 list(name = "chat", size_vram = vram, size = size)))
        ollama_inference_label(ps, "chat")
    }
    stopifnot(identical(placement(0), "CPU"),
              identical(placement(50), "CPU + GPU"),
              identical(placement(100), "GPU"),
              identical(placement(NULL), ""),
              identical(placement(NA_real_), ""),
              identical(placement(1, 0), ""),
              identical(ollama_inference_label(list(models = list()), "chat"), ""),
              is.function(ollama_worker_helpers()$ollama_inference_label))
})
local({
    # Phase 3.12: On-demand CUDA detection, manifest selection, assembly, locking, updates and removal.
    p2 <- parse_nvidia_smi_output("NVIDIA RTX A4000, 16384")
    stopifnot(identical(p2$gpu_name, "NVIDIA RTX A4000"), identical(p2$vram_gb, 16), identical(p2$gpu_count, 1L))
    p4 <- parse_nvidia_smi_output(c("Quadro RTX 5000, 16384, 7.5, 580.65.06"))
    stopifnot(identical(p4$gpu_count, 1L), identical(p4$driver_version, "580.65.06"),
              identical(p4$gpus[[1L]]$compute_cap, 7.5))
    stopifnot(compare_dotted_version("580.65.06", "580.65") > 0L,
              compare_dotted_version("580.65", "580.65.0") == 0L,
              compare_dotted_version("549.99", "550.0") < 0L)

    mock_manifest <- list(
        schema_version = 1L,
        studio_version = "0.1.0",
        ollama_version = "0.40.21",
        platform = "linux-x86_64",
        backends = list(
            list(id = "cuda13", label = "CUDA 13", cuda_major = 13L, subdir = "cuda_v13",
                 filename = "scrna-studio-ollama-0.40.21-linux-x86_64-cuda13.tar.gz",
                 url = "http://127.0.0.1/cuda13.tar.gz", format = "tar.gz",
                 size_bytes = 1024L, unpacked_bytes = 2048L, sha256 = strrep("a", 64L),
                 min_driver = "580.65.06", min_compute_cap = "7.5",
                 legacy_compute_cap_below = NULL, min_driver_legacy = NULL,
                 required_files = c("libggml-cuda.so", "libcudart.so.13", "libcublas.so.13", "libcublasLt.so.13")),
            list(id = "cuda12", label = "CUDA 12", cuda_major = 12L, subdir = "cuda_v12",
                 filename = "scrna-studio-ollama-0.40.21-linux-x86_64-cuda12.tar.gz",
                 url = "http://127.0.0.1/cuda12.tar.gz", format = "tar.gz",
                 size_bytes = 1024L, unpacked_bytes = 2048L, sha256 = strrep("b", 64L),
                 min_driver = "550.0", min_compute_cap = "5.0",
                 legacy_compute_cap_below = "7.0", min_driver_legacy = "570.0",
                 required_files = c("libggml-cuda.so", "libcudart.so.12", "libcublas.so.12", "libcublasLt.so.12"))
        )
    )
    mk_hw <- function(lines) {
        p <- parse_nvidia_smi_output(lines)
        list(nvidia_gpus = p$gpus, nvidia_driver = p$driver_version, gpu_name = p$gpu_name, vram_gb = p$vram_gb)
    }
    stopifnot(
        identical(select_cuda_backend(mk_hw("Quadro RTX 5000, 16384, 7.5, 580.65.06"), mock_manifest)$backend$id, "cuda13"),
        identical(select_cuda_backend(mk_hw("NVIDIA RTX 3090, 24576, 8.6, 550.120"), mock_manifest)$backend$id, "cuda12"),
        identical(select_cuda_backend(mk_hw("GeForce GTX 1080, 8192, 6.1, 580.65.06"), mock_manifest)$backend$id, "cuda12"),
        !isTRUE(select_cuda_backend(mk_hw("GeForce GTX 1080, 8192, 6.1, 550.120"), mock_manifest)$eligible),
        !isTRUE(select_cuda_backend(mk_hw("GeForce GT 710, 2048, 3.5, 470.0"), mock_manifest)$eligible),
        identical(select_cuda_backend(mk_hw(c("NVIDIA RTX 4090, 24576, 8.9, 580.65.06",
                                              "GeForce GTX 1080, 8192, 6.1, 580.65.06")), mock_manifest)$backend$id, "cuda12"),
        identical(select_cuda_backend(mk_hw(c("NVIDIA RTX 4090, 24576, 8.9, 580.65.06",
                                              "GeForce GT 710, 2048, 3.5, 580.65.06")), mock_manifest)$backend$id, "cuda13"),
        !isTRUE(select_cuda_backend(list(nvidia_gpus = list()), mock_manifest)$eligible)
    )

    # Synthetic bundled layout + private runtime assembly in paths with spaces.
    tmp <- tempfile("cuda-test-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    app_base <- file.path(tmp, "AppImage mount 1")
    bundled_root <- file.path(app_base, "ollama")
    bundled_lib <- file.path(app_base, "lib")
    user_dir <- file.path(tmp, "user data with spaces", "scRNAStudio", "ollama")
    models_dir <- file.path(tmp, "user models")
    dir.create(file.path(bundled_root, "bin"), recursive = TRUE)
    dir.create(file.path(bundled_root, "lib", "ollama", "vulkan"), recursive = TRUE)
    dir.create(bundled_lib, recursive = TRUE)
    dir.create(models_dir, recursive = TRUE)
    writeLines("model-blob", file.path(models_dir, "keep-me.bin"))

    fake_ollama <- file.path(bundled_root, "bin", "ollama")
    writeLines("#!/bin/sh\nexit 0\n", fake_ollama)
    Sys.chmod(fake_ollama, "0755")
    writeLines("server", file.path(bundled_root, "lib", "ollama", "llama-server"))
    writeLines("vulkan", file.path(bundled_root, "lib", "ollama", "vulkan", "libggml-vulkan.so"))
    writeLines("ggml", file.path(bundled_root, "lib", "ollama", "libggml.so.1.1.1"))
    file.symlink("libggml.so.1.1.1", file.path(bundled_root, "lib", "ollama", "libggml.so.1"))
    writeLines("stdcxx", file.path(bundled_lib, "libstdc++.so.6"))
    writeLines("gcc", file.path(bundled_lib, "libgcc_s.so.1"))

    # Build a valid synthetic CUDA 13 tar.gz preserving symlinks.
    pkg_src <- file.path(tmp, "pkg_src")
    dir.create(file.path(pkg_src, "cuda_v13"), recursive = TRUE)
    dir.create(file.path(pkg_src, "notices"), recursive = TRUE)
    writeLines("ggml-cuda", file.path(pkg_src, "cuda_v13", "libggml-cuda.so"))
    writeLines("cudart", file.path(pkg_src, "cuda_v13", "libcudart.so.13.0.96"))
    file.symlink("./libcudart.so.13.0.96", file.path(pkg_src, "cuda_v13", "libcudart.so.13"))
    writeLines("cublas", file.path(pkg_src, "cuda_v13", "libcublas.so.13"))
    writeLines("cublasLt", file.path(pkg_src, "cuda_v13", "libcublasLt.so.13"))
    writeLines("CUDA notice", file.path(pkg_src, "notices", "CUDA_NOTICE.txt"))
    arc_path <- file.path(tmp, "scrna-studio-ollama-0.40.21-linux-x86_64-cuda13.tar.gz")
    status_tar <- processx::run("tar", c("-C", pkg_src, "-czf", arc_path, "cuda_v13", "notices"), error_on_status = FALSE)$status
    stopifnot(identical(as.integer(status_tar), 0L))

    good_sha <- file_sha256(arc_path)
    good_backend <- mock_manifest$backends[[1L]]
    good_backend$sha256 <- good_sha
    good_backend$size_bytes <- as.numeric(file.info(arc_path)$size)
    good_manifest <- mock_manifest
    good_manifest$backends[[1L]] <- good_backend
    jsonlite::write_json(good_manifest, file.path(bundled_root, "cuda-manifest.json"), auto_unbox = TRUE, pretty = TRUE)

    # 1. Bad checksum is rejected before extraction.
    bad_backend <- good_backend
    bad_backend$sha256 <- strrep("0", 64L)
    bad_err <- tryCatch({
        assemble_private_cuda_runtime(arc_path, bad_backend, good_manifest, user_dir,
                                      bundled_root = bundled_root, bundled_lib_dir = bundled_lib)
        ""
    }, error = function(e) conditionMessage(e))
    stopifnot(grepl("SHA-256", bad_err, fixed = TRUE))

    # 2. Insufficient disk space is rejected cleanly.
    space_err <- tryCatch({
        cuda_setup_worker(good_backend, good_manifest, user_dir, bundled_root, bundled_lib,
                          progress_file = "", certificates = NULL, helpers = cuda_worker_helpers(),
                          disk_free_override = 1024)
        ""
    }, error = function(e) conditionMessage(e))
    stopifnot(grepl("free disk space", space_err, ignore.case = TRUE))

    # 3. Concurrent setup lock blocks second attempt while active, and clears stale lock.
    lk <- acquire_cuda_setup_lock(user_dir, "cuda13")
    lock_err <- tryCatch({ acquire_cuda_setup_lock(user_dir, "cuda13"); "" }, error = function(e) conditionMessage(e))
    stopifnot(grepl("already running", lock_err, fixed = TRUE))
    release_cuda_setup_lock(lk)
    stale_lk <- file.path(user_dir, "setup.lock")
    dir.create(stale_lk, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(list(pid = 99999999L, backend_id = "cuda13"), file.path(stale_lk, "owner.json"), auto_unbox = TRUE)
    stopifnot(!cuda_setup_lock_active(user_dir))
    lk2 <- acquire_cuda_setup_lock(user_dir, "cuda13")
    release_cuda_setup_lock(lk2)

    # 4. Valid assembly preserves symlinks, survives source mount deletion, and honors SCRNA_STUDIO_OLLAMA override.
    installed <- assemble_private_cuda_runtime(arc_path, good_backend, good_manifest, user_dir,
                                               bundled_root = bundled_root, bundled_lib_dir = bundled_lib)
    stopifnot(isTRUE(installed$valid),
              identical(Sys.readlink(file.path(installed$runtime_dir, "ollama", "lib", "ollama", "libggml.so.1")), "libggml.so.1.1.1"),
              identical(Sys.readlink(file.path(installed$runtime_dir, "ollama", "lib", "ollama", "cuda_v13", "libcudart.so.13")), "./libcudart.so.13.0.96"),
              file.exists(file.path(installed$runtime_dir, "lib", "libstdc++.so.6")),
              file.exists(file.path(installed$runtime_dir, "notices", "CUDA_NOTICE.txt")))

    withr::with_envvar(c(SCRNA_STUDIO_OLLAMA = NA_character_), {
        stopifnot(identical(ollama_executable(base_dir = app_base, user_dir = user_dir), installed$executable))
    })
    override_bin <- file.path(tmp, "custom-ollama")
    writeLines("#!/bin/sh\nexit 0\n", override_bin)
    Sys.chmod(override_bin, "0755")
    withr::with_envvar(c(SCRNA_STUDIO_OLLAMA = override_bin), {
        stopifnot(identical(ollama_executable(base_dir = app_base, user_dir = user_dir),
                            normalizePath(override_bin, winslash = "/", mustWork = TRUE)))
    })

    # Simulate AppImage remounting at a different path (source mount gone).
    unlink(app_base, recursive = TRUE, force = TRUE)
    stopifnot(isTRUE(validate_private_runtime(installed$runtime_dir, manifest = good_manifest,
                                              backend = good_backend, bundled_lib_dir = "")$valid))

    # 5. Studio upgrade with same Ollama & digest reuses runtime; Ollama bump marks needs_update.
    upgraded_studio <- good_manifest
    upgraded_studio$studio_version <- "0.1.1"
    stopifnot(!is.null(inspect_private_cuda_runtimes(user_dir, upgraded_studio, bundled_lib_dir = "")$active))
    upgraded_ollama <- good_manifest
    upgraded_ollama$ollama_version <- "0.41.0"
    insp_up <- inspect_private_cuda_runtimes(user_dir, upgraded_ollama, bundled_lib_dir = "")
    stopifnot(is.null(insp_up$active), isTRUE(insp_up$needs_update))

    # 6. Preferences persistence and removal preserving user models.
    write_cuda_preferences(user_dir, "cpu", ollama_version = "0.40.21")
    stopifnot(identical(read_cuda_preferences(user_dir)$choice, "cpu"))
    write_cuda_preferences(user_dir, "ask")
    stopifnot(identical(read_cuda_preferences(user_dir)$choice, "ask"))

    rem <- remove_private_cuda_runtimes(user_dir)
    stopifnot(rem$removed >= 1L, !dir.exists(installed$runtime_dir),
              file.exists(file.path(models_dir, "keep-me.bin")))
    err_parent <- simpleError("\033[33m!\033[39m Connection refused")
    err_wrap <- structure(list(message = "in callr subprocess", parent = err_parent), class = c("callr_error", "error", "condition"))
    stopifnot(identical(clean_worker_error(err_wrap), "! Connection refused"))
    cat("Passed on-demand CUDA detection, assembly, locking, update, and removal checks.\n")
})
source("ui/workspace.R")
source("ui/analysis-chooser.R")
source("ui/gene-counts.R")
source("ui/population-counts.R")
source("ui/plots.R")
source("ui/qc-comparison.R")
source("ui/network.R")
source("ui/cell-filter.R")
source("ui/quality-control.R")
source("ui/cell-cycle.R")
source("ui/clustering.R")
source("tests/bubble-plots.R")
source("tests/cell-cycle.R")
source("tests/reference-integration.R")
source("tests/r-code.R")
home <- paste(as.character(app$httpHandler(list(REQUEST_METHOD = "GET", PATH_INFO = "/"))$content),
              collapse = "\n")
stopifnot(grepl("Load data", home, fixed = TRUE), grepl("Choose an analysis", home, fixed = TRUE),
          !grepl("Open a 10x H5 file", home, fixed = TRUE),
          grepl("1. Data &amp; Well Assignment", home, fixed = TRUE),
          grepl("3. Well &amp; Cell Filtering", home, fixed = TRUE),
          grepl("Add-ons", home, fixed = TRUE),
          grepl("Reference Integration", home, fixed = TRUE),
          !grepl("5. Integration", home, fixed = TRUE),
          grepl("network_button_ui", home, fixed = TRUE),
          grepl("Guide &amp; Reference", home, fixed = TRUE),
          grepl("Presentation &amp; Handout", home, fixed = TRUE),
          grepl("guide-slides.html", home, fixed = TRUE),
          grepl("analysis-guide.md", home, fixed = TRUE),
          grepl('data-bwignore="true"', home, fixed = TRUE),
          grepl('autocomplete="off"', home, fixed = TRUE))
slides_html <- paste(readLines("www/guide-slides.html", warn = FALSE), collapse = "\n")
stopifnot(file.exists("www/guide-slides.html"), file.exists("www/analysis-guide.md"),
          identical(readLines("ANALYSIS_GUIDE.md", warn = FALSE), readLines("www/analysis-guide.md", warn = FALSE)),
          grepl("Slide 16 of 16", slides_html, fixed = TRUE),
          grepl("is-handout", slides_html, fixed = TRUE),
          !grepl("https?://", slides_html, perl = TRUE))

stopifnot(identical(detect_gene_species(c("MT-CO1", "CD3D", "MS4A1")), "Human"),
          identical(detect_gene_species(c("mt-Co1", "Cd3d", "Ms4a1")), "Mouse"),
          identical(detect_gene_species(c("CD3D", "CD4", "MS4A1")), "Human"),
          identical(detect_gene_species(c("Cd3d", "Cd4", "Ms4a1")), "Mouse"),
          identical(detect_gene_species(character()), "Unknown"))
for (p_key in names(studio_parameters)) {
    entry <- studio_parameters[[p_key]]
    if (!nzchar(entry$hint %||% "") || !nzchar(entry$detail %||% "") || !nzchar(entry$workflow %||% "")) {
        stop("Parameter catalog entry incomplete for: ", p_key)
    }
    if (is.numeric(entry$default) && (!nzchar(entry$low_high %||% "") || !nzchar(entry$typical_range %||% ""))) {
        stop("Numeric parameter catalog entry missing low_high/typical_range for: ", p_key)
    }
}

plate_rows <- LETTERS[1:16]
plate_cols <- as.character(1:24)
all_pos_cells <- stats::setNames(as.list(paste0("cell-", seq_len(16L * 24L))), as.character(seq_len(16L * 24L)))
all_pos_cells[["26"]] <- NULL # Leave B2 empty
assigned_flags <- stats::setNames(rep(FALSE, length(all_pos_cells)), names(all_pos_cells))
assigned_flags[["1"]] <- TRUE
lin_res <- parse_plate_selection("A1, H13:I4, Z99", plate_rows, plate_cols, all_pos_cells,
                                 mode = "linear", existing_values = assigned_flags)
stopifnot(identical(lin_res$positions, c("1", as.character(seq.int((8L - 1L) * 24L + 13L, (9L - 1L) * 24L + 4L)))),
          identical(lin_res$invalid, "Z99"), lin_res$already_assigned == 1L)
rect_res <- parse_plate_selection("A1:B3", plate_rows, plate_cols, all_pos_cells, mode = "rect")
stopifnot(identical(sort(as.integer(rect_res$positions)), sort(c(1L, 2L, 3L, 25L, 27L))),
          rect_res$empty_wells == 1L)
match_vals <- c("1" = "Control", "2" = "Treated", "3" = "Control", "4" = NA_character_, "5" = "")
stopifnot(identical(matching_plate_positions(match_vals, "1"), c("1", "3")),
          identical(matching_plate_positions(match_vals, "4"), c("4", "5")),
          identical(matching_plate_positions(match_vals, character()), character()))

testServer(import_server, args = list(roots = c(Workspace = temp_parent)), {
    file.copy(h5_path, file.path(temp_parent, "counts.h5"))
    session$flushReact()
    session$setInputs(load = 1)
    session$setInputs(load_entry = "1:1")
    session$setInputs(load_open = "2")
    stopifnot(identical(dim(project()$sample$counts), c(2L, 1L)))
    session$setInputs(metadata_column = "condition", metadata_wells = "shared-barcode",
                      metadata_value = "control", edit_metadata = 1)
    stopifnot(identical(project()$sample$wells$condition, "control"),
              grepl("<dd>2</dd>", output$preview$html, fixed = TRUE))
    session$setInputs(load = 2)
    session$setInputs(load_entry = "3:1")
    session$setInputs(load_entry = "4:5")
    session$setInputs(load_open = "4")
    stopifnot(identical(project()$sample$counts, read_count_sample(h5_path)$counts))
    mapping <- tempfile(fileext = ".csv")
    writeLines(c("Sequence,wellID", "a,A12"), mapping)
    apply_labels(mapping)
    stopifnot(identical(project()$sample$wells$well, c("A12", "b")))
    session$setInputs(editor_row = "well_row", editor_column = "well_column", editor_visible_plate = "All cells")
    current_map <- plate_map()
    session$setInputs(plate_selection = list(key = current_map$key, positions = "1"),
                      plate_annotation = "well_type", plate_value = "Control", apply_plate_annotation = 1)
    stopifnot(identical(project()$sample$wells$well_type, c("Control", NA_character_)),
              identical(project()$sample$metadata_history$source, "Plate editor"))
})
downstream_active <- reactiveVal(FALSE)
h5_sample <- read_count_sample(h5_path)
testServer(import_server, args = list(roots = c(Workspace = temp_parent),
                                      has_downstream_results = function() downstream_active()), {
    project(list(sample = h5_sample))
    session$flushReact()
    mapping <- tempfile(fileext = ".csv")
    writeLines(c("Sequence,wellID", "a,A1", "b,A2"), mapping)
    apply_labels(mapping)
    session$setInputs(editor_row = "well_row", editor_column = "well_column", editor_visible_plate = "All cells")
    current_map <- plate_map()
    session$setInputs(plate_selection = list(key = current_map$key, positions = c("1", "2")),
                      mf_val_subject_id = "S01", mf_val_well_type = "Sample", apply_multi_annotation = 1)
    stopifnot(identical(project()$sample$wells$subject_id, c("S01", "S01")),
              identical(project()$sample$wells$well_type, c("Sample", "Sample")))
    downstream_active(TRUE)
    session$setInputs(plate_selection = list(key = plate_map()$key, positions = "1"),
                      mf_val_well_type = "Empty", apply_multi_annotation = 2)
    # Deferred until confirm_metadata_reset
    stopifnot(identical(project()$sample$wells$well_type, c("Sample", "Sample")))
    session$setInputs(confirm_metadata_reset = 1)
    stopifnot(identical(project()$sample$wells$well_type, c("Empty", "Sample")))
    session$setInputs(undo_metadata = 1)
    # Re-confirm undo when downstream_active is TRUE
    session$setInputs(confirm_metadata_reset = 2)
    stopifnot(identical(project()$sample$wells$well_type, c("Sample", "Sample")),
              grepl("redo_metadata", output$undo_ui$html, fixed = TRUE))
    session$setInputs(redo_metadata = 1)
    session$setInputs(confirm_metadata_reset = 3)
    stopifnot(identical(project()$sample$wells$well_type, c("Empty", "Sample")))
    session$setInputs(plate_color_by = "well_type",
                      plate_selection = list(key = plate_map()$key, positions = "1"),
                      sel_matching = 1)
    session$setInputs(undo_metadata = 2)
    session$setInputs(confirm_metadata_reset = 4)
    stopifnot(grepl("redo_metadata", output$undo_ui$html, fixed = TRUE))
    session$setInputs(plate_selection = list(key = plate_map()$key, positions = "2"),
                      mf_val_well_type = "Control", apply_multi_annotation = 3)
    session$setInputs(confirm_metadata_reset = 5)
    stopifnot(identical(project()$sample$wells$well_type, c("Sample", "Control")),
              !grepl("redo_metadata", output$undo_ui$html, fixed = TRUE))
})
stopifnot(identical(ollama_model_names(list(models = list(list(name = "local"),
    list(name = "remote:cloud"), list(name = "proxy", remote_host = "https://example.invalid")))), "local"),
    is.function(httpuv::randomPort))
# Match curl's warning followed by a generic connection error without binding a socket.
local({
    slow <- function(...) {
        warning("Operation timed out after 1000 milliseconds with 0 bytes received")
        stop("cannot open the connection")
    }
    result <- tryCatch(ollama_chat_stream_round(11434L, list(model = "test"), "", timeout = 1L,
                                               fetch_stream = slow), error = conditionMessage)
    stopifnot(grepl("Local Ollama timed out", result, fixed = TRUE))
    stream <- function(url, fun, handle) {
        fun(charToRaw('{"message":{"content":"first "}}\n{"message":'))
        fun(charToRaw('{"content":"second"},"done":true}\n'))
        list(status_code = 200L)
    }
    reply <- ollama_chat_stream_round(11434L, list(model = "test"), "", fetch_stream = stream)
    stopifnot(identical(reply$content, "first second"))
})
recommended <- recommended_ollama_model
stopifnot(identical(default_ollama_model(c("aaa", recommended)), recommended),
          identical(default_ollama_model(c("aaa", recommended), "aaa"), "aaa"),
          identical(default_ollama_model(c("zeta", "alpha")), "alpha"),
          identical(default_ollama_model(character()), ""))
hw_detected <- detect_local_hardware()
stopifnot(is.list(hw_detected), nzchar(hw_detected$summary),
          hw_detected$tier %in% c("compact", "standard", "capable", "workstation"))
parsed_multi_gpu <- parse_nvidia_smi_output(c("Quadro RTX 5000, 16384", "Quadro RTX 5000, 16384"))
stopifnot(identical(parsed_multi_gpu$gpu_count, 2L),
          identical(parsed_multi_gpu$gpu_name, "2x Quadro RTX 5000"),
          identical(parsed_multi_gpu$vram_gb, 32))
parsed_mixed_gpu <- parse_nvidia_smi_output(c("Quadro RTX 5000, 16384", "RTX 3060, 12288", "BadLine, [N/A]"))
stopifnot(identical(parsed_mixed_gpu$gpu_count, 2L),
          identical(parsed_mixed_gpu$gpu_name, "Quadro RTX 5000 + RTX 3060"),
          identical(parsed_mixed_gpu$vram_gb, 28))
stopifnot(identical(parse_nvidia_smi_output(character())$gpu_count, 0L))
hw_compact <- list(cpu_cores = 4L, ram_gb = 4, vram_gb = NA_real_, gpu_name = "", unified = FALSE,
                   has_gpu = FALSE, effective_gb = 2.9, tier = "compact", tier_hint = "compact", summary = "compact")
hw_cpu_laptop <- list(cpu_cores = 16L, ram_gb = 32, vram_gb = NA_real_, gpu_name = "", unified = FALSE,
                      has_gpu = FALSE, effective_gb = 23.0, tier = "capable", tier_hint = "cpu", summary = "cpu")
hw_cpu_big_ram <- list(cpu_cores = 16L, ram_gb = 64, vram_gb = NA_real_, gpu_name = "", unified = FALSE,
                       has_gpu = FALSE, effective_gb = 46.1, tier = "capable", tier_hint = "cpu", summary = "cpu")
hw_workstation <- list(cpu_cores = 16L, ram_gb = 64, vram_gb = 24, gpu_name = "GPU", unified = FALSE,
                       has_gpu = TRUE, effective_gb = 24, tier = "workstation", tier_hint = "workstation", summary = "workstation")
hw_multi_gpu_ws <- list(cpu_cores = 36L, ram_gb = 128, vram_gb = 32, gpu_name = "2x Quadro RTX 5000", gpu_count = 2L,
                        unified = FALSE, has_gpu = TRUE, effective_gb = 32, tier = "workstation",
                        tier_hint = "workstation", summary = "2x RTX 5000")
cur_compact <- curated_ollama_models(hw_compact)
stopifnot(identical(Filter(function(x) x$name == "qwen3.8:27b", cur_compact)[[1L]]$fit, "Tight on memory"),
          identical(Filter(function(x) x$name == "qwen2.5:1.5b", cur_compact)[[1L]]$fit, "Best fit"))
cur_cpu_laptop <- curated_ollama_models(hw_cpu_laptop)
cur_cpu_big <- curated_ollama_models(hw_cpu_big_ram)
cur_multi_gpu <- curated_ollama_models(hw_multi_gpu_ws)
cpu_top3 <- vapply(utils::head(Filter(function(x) !(x$fit %in% c("Tight on memory", "Slow on CPU")), cur_cpu_laptop), 3L),
                   function(x) x$name, character(1L))
ws_top3 <- vapply(utils::head(Filter(function(x) !(x$fit %in% c("Tight on memory", "Slow on CPU")), cur_multi_gpu), 3L),
                  function(x) x$name, character(1L))
stopifnot(identical(cpu_top3, c("qwen3.5:4b", "gemma4:e4b", "qwen3-coder:30b")),
          identical(ws_top3, c("qwen3.8:27b", "qwen3-coder:30b", "gemma4:26b")),
          identical(Filter(function(x) x$name == "qwen2.5-coder:14b", cur_cpu_laptop)[[1L]]$fit, "Slow on CPU"),
          identical(Filter(function(x) x$name == "qwen3.8:27b", cur_cpu_big)[[1L]]$fit, "Slow on CPU"),
          identical(Filter(function(x) x$name == "qwen3-coder:30b", cur_cpu_big)[[1L]]$fit, "Fast MoE on CPU"),
          identical(Filter(function(x) x$name == "qwen3.8:27b", cur_multi_gpu)[[1L]]$fit, "Best fit"))
raw_models_fixture <- list(
    list(name = "qwen2.5:1.5b", size = 1.0 * 1024^3, details = list(parameter_size = "1.5B")),
    list(name = "qwen3.5:4b", size = 2.7 * 1024^3, details = list(parameter_size = "4.3B")),
    list(name = "qwen3.5:9b", size = 5.6 * 1024^3, details = list(parameter_size = "9B")),
    list(name = "qwen3-coder:30b", size = 18.0 * 1024^3, details = list(parameter_size = "30B")),
    list(name = "qwen3.8:27b", size = 17.0 * 1024^3, details = list(parameter_size = "27B")),
    list(name = "qwen3-embedding:0.6b", size = 0.6 * 1024^3, details = list(parameter_size = "0.6B"))
)
model_labels <- ollama_model_choices(raw_models_fixture, hw_workstation)
cpu_labels <- ollama_model_choices(raw_models_fixture, hw_cpu_big_ram)
ws_labels <- ollama_model_choices(raw_models_fixture, hw_multi_gpu_ws)
stopifnot(length(model_labels) == 5L,
          !any(unname(model_labels) == "qwen3-embedding:0.6b"),
          identical(ollama_embedding_models(raw_models_fixture), "qwen3-embedding:0.6b"),
          all(grepl("GB", names(model_labels), fixed = TRUE)),
          grepl("Slow on CPU", names(cpu_labels[cpu_labels == "qwen3.8:27b"]), fixed = TRUE),
          grepl("Fast MoE on CPU", names(cpu_labels[cpu_labels == "qwen3-coder:30b"]), fixed = TRUE),
          grepl("Great fit", names(ws_labels[ws_labels == "qwen3.8:27b"]), fixed = TRUE),
          grepl("Fits VRAM", names(ws_labels[ws_labels == "qwen3-coder:30b"]), fixed = TRUE),
          identical(choose_best_ollama_model(raw_models_fixture, hw_compact), "qwen2.5:1.5b"),
          identical(choose_best_ollama_model(raw_models_fixture, hw_cpu_laptop), "qwen3.5:9b"),
          identical(choose_best_ollama_model(raw_models_fixture, hw_cpu_big_ram), "qwen3-coder:30b"),
          identical(choose_best_ollama_model(raw_models_fixture, hw_workstation), "qwen3.8:27b"),
          identical(choose_best_ollama_model(raw_models_fixture, hw_multi_gpu_ws), "qwen3-coder:30b"),
          identical(choose_best_ollama_model(raw_models_fixture, hw_workstation, "qwen2.5:1.5b"), "qwen2.5:1.5b"))
library_search <- paste('<a href="/library/example-model">Example</a>',
                        '<a href="/library/embed"><span>embedding</span></a>',
                        '<a href="/library/example-model">Duplicate</a>',
                        '<a href="https://other.invalid/library/other">Other site</a>',
                        '<li hx-get="/search?page=2"></li>')
stopifnot(identical(ollama_library_search(library_search), list(families = "example-model", more = TRUE)),
          identical(ollama_library_search("<p>No models found.</p>"), list(families = character(), more = FALSE)))
library_tags <- paste('<a href="/library/example-model:1b-q4_K_M">',
                      '<span>0123456789ab</span> • 986MB • 32K context window</a>',
                      '<a href="/library/example-model:1b-q4_K_M">Duplicate link</a>',
                      '<a href="/library/example-model:2b">• 1.5GB - 2GB •</a>',
                      '<a href="/library/example-model:120b-cloud">• Medium Usage •</a>',
                      '<a href="/library/example-model:latest">• High Usage •</a>',
                      '<a href="/library/unrelated:latest">• 2GB •</a>')
choices <- ollama_library_variants(library_tags, "example-model")
stopifnot(identical(unname(choices), c("example-model:1b-q4_K_M", "example-model:2b")),
          identical(names(choices), c("example-model:1b-q4_K_M · 986MB", "example-model:2b · 1.5GB - 2GB")),
          !length(ollama_library_variants(library_tags, "unlisted")))
help_answer <- paste("1. **Check the threshold**", "", "```r", "x <- 10", "```", "",
                     "[Read more](https://example.test/guide)", "![Example](https://example.test/pixel)",
                     "<script>unsafe()</script>", sep = "\n")
testServer(local_help_server, args = list(project = reactiveVal(NULL), insert_code = identity, apply_gate = identity), {
    answer(help_answer)
    html <- output$result$html
    stopifnot(grepl("data-studio-markdown=", html, fixed = TRUE),
              grepl("&lt;ol&gt;", html, fixed = TRUE),
              grepl("&lt;strong&gt;Check the threshold&lt;/strong&gt;", html, fixed = TRUE),
              grepl("language-r", html, fixed = TRUE), identical(draft(), "x <- 10"),
              !grepl("<img", html, fixed = TRUE), !grepl("<script", html, fixed = TRUE))
})
loaded <- list(sample = project, query = settings)
chooser_project <- reactiveVal()
testServer(analysis_chooser_server, args = list(project = chooser_project), {
    session$setInputs(search = "Which cells express my genes?")
    stopifnot(grepl("Needs data", output$workflows$html, fixed = TRUE))
    chooser_project(loaded)
    session$flushReact()
    stopifnot(grepl("#counts-panel", output$workflows$html, fixed = TRUE))
    for (term in c("UMAP", "target gene panel", "bubble plots", "CCA anchors", "Visium")) {
        session$setInputs(search = term)
        target <- c("UMAP" = "#cluster-panel", "target gene panel" = "#population-panel",
                    "bubble plots" = "#plots-panel", "CCA anchors" = "#integration-panel", "Visium" = "Planned")
        stopifnot(grepl(target[[term]], output$workflows$html, fixed = TRUE))
    }
})
testServer(plots_server, args = list(project = reactiveVal(list(sample = project)), qc = reactiveVal(profiles$a),
                                    population = reactiveVal(population_settings), clustering = reactiveVal(),
                                    integration = reactiveVal()), {
    session$flushReact()
    session$setInputs(plot_type = "histogram", data_source = "qc", x = "detected_genes", group = "", draw = 1)
    stopifnot(identical(applied()$qc, profiles$a), result()$cells == 90L, is.null(applied()$population),
              grepl("Quality-control metrics", output$source_choice$html, fixed = TRUE),
              grepl("Mitochondrial (%)", output$fields$html, fixed = TRUE))
    session$setInputs(plot_type = "bar", data_source = "metadata", group = "donor group", plot_population = "gate", draw = 2)
    stopifnot(identical(applied()$population, population_settings), result()$cells == sum(matches),
              sum(result()$table$cells) == sum(matches))
    session$setInputs(plot_population = "", use_qc = FALSE, draw = 3)
    stopifnot(is.null(applied()$qc), is.null(applied()$population), result()$cells == ncol(project()$sample$counts))
})
population_project <- reactiveVal(list(sample = project))
synced_qc <- NULL
testServer(population_counts_server, args = list(project = population_project, qc = reactiveVal(qc_settings),
                                                 sync_qc_exclude = function(ex) synced_qc <<- ex), {
    session$flushReact()
    session$setInputs(required = "Cd4", any_of = "Cd3e, Cd3d", forbidden = "Cd8a",
                      filter_column = "condition", values = "baseline", group_by = "donor group",
                      expression_gene = "Cd4", receptors = "Ccr7", label = "Custom gate",
                      missing = "Unresolved", threshold = 0, use_qc = TRUE, run = 1)
    stopifnot(grepl("Custom gate", output$report$html, fixed = TRUE), identical(applied()$qc, qc_settings))
    gate_csv <- read.csv(output$save_gate)
    stopifnot(gate_csv$label == "Custom gate", gate_csv$forbidden == "Cd8a")
    session$setInputs(threshold = -1, run = 2)
    stopifnot(grepl("nonnegative", output$error, fixed = TRUE), applied()$threshold == 0)
    session$setInputs(threshold = 0, exclude_wells = "Cell1", exclude_column = "donor group", exclude_values = "02")
    session$setInputs(pin_exclude = 1)
    stopifnot(grepl("donor group != 02", output$pinned_excludes_ui$html, fixed = TRUE))
    session$setInputs(run = 3)
    stopifnot(identical(applied()$exclude$well, "Cell1"),
              identical(applied()$exclude[["donor group"]], "02"),
              !any(result()$wells$well == "Cell1"),
              !any(result()$wells[["donor group"]] == "02"),
              grepl("Discarded wells / metadata", output$report$html, fixed = TRUE))
    session$setInputs(sync_qc_exclude = 1)
    stopifnot(identical(synced_qc$well, "Cell1"), identical(synced_qc[["donor group"]], "02"))
    session$setInputs(clear_excludes = 1)
    population_project(open_count_project(saved_population_path))
    session$flushReact()
    stopifnot(identical(applied(), population_settings))
})
testServer(gene_counts_server, args = list(project = reactiveVal(loaded)), {
    session$flushReact()
    stopifnot(grepl("Show counts", output$panel$html, fixed = TRUE))
    stopifnot(identical(unique(result()$summary$gene), loaded$query$genes))
    session$setInputs(run = 1, genes = "Cd4, Ccr7", threshold = 0, filter_column = "condition",
                      values = "baseline", group_by = "donor group")
    stopifnot(identical(unique(result()$summary$gene), c("Cd4", "Ccr7")),
              grepl("Total expression", output$summary, fixed = TRUE))
})
qc_project <- reactiveVal(c(loaded, list(qc = qc_settings)))
project_sample_counts <- project$counts
testServer(quality_control_server, args = list(project = qc_project), {
    session$flushReact()
    stopifnot(identical(applied(), qc_settings))
    do.call(session$setInputs, qc_settings[setdiff(names(qc_settings), "filters")])
    stopifnot(grepl("Preview retains", output$preview, fixed = TRUE), identical(preview()$retained, qc$retained))
    session$setInputs(matrix_genes = "Cd4, Ccr7", first_barcode = 177)
    stopifnot(identical(matrix_slice(), as.matrix(project_sample_counts[c("Cd4", "Ccr7"), 177:180])))
    session$setInputs(min_features = 2, apply = 1)
    stopifnot(applied()$min_features == 2)
    session$setInputs(capture_a = 1)
    session$setInputs(min_features = max(qc$detected_genes) + 1, apply = 2)
    stopifnot(!any(preview()$retained), applied()$min_features == 2)
    session$setInputs(capture_b = 1, compare_genes = "Cd4")
    csv <- read.csv(output$retention_csv)
    stopifnot(csv$a_only[1L] == nrow(qc), csv$retained_b[1L] == 0L,
              grepl("Retention and overlap", paste(readLines(output$comparison_html), collapse = "\n"), fixed = TRUE))
    qc_project(loaded)
    session$flushReact()
    stopifnot(is.null(applied()))
    session$setInputs(preset_pct = 1, preset_mad = 1)
    session$flushReact()
})
pct_b <- qc_data_driven_bounds(qc, "pct")
mad_b <- qc_data_driven_bounds(qc, "mad")
stopifnot(is.finite(pct_b$min_features), pct_b$min_features >= 1,
          is.finite(pct_b$max_features), pct_b$max_features >= pct_b$min_features,
          is.finite(mad_b$min_features), mad_b$min_features >= 1,
          is.finite(mad_b$max_features), mad_b$max_features >= mad_b$min_features,
          mad_b$max_mito >= 0, mad_b$max_mito <= 100,
          mad_b$max_features >= pct_b$max_features,
          sum(filter_qc(qc, min_features = mad_b$min_features, max_features = mad_b$max_features,
                        min_counts = mad_b$min_counts, max_counts = mad_b$max_counts,
                        max_mito = mad_b$max_mito)$retained) > 0L)
cluster_project <- reactiveVal(loaded)
applied_qc <- reactiveVal(qc_settings)
checkpoint_path <- checkpoint
project_sample <- project
retained_wells <- qc$well[qc$retained]
testServer(clustering_server, args = list(project = cluster_project, qc = applied_qc), {
    session$flushReact()
    session$setInputs(dimensions = 8, variable_features = 500, resolution = 0.7, seed = 42, run = 1)
    if (is.null(running())) stop(output$status)
    future::value(running()$task)
    session$elapse(300)
    session$flushReact()
    saved <- checkpoint()
    stopifnot(is.null(running()), identical(saved$qc, qc_settings),
              identical(colnames(saved$object), retained_wells),
              ncol(SeuratObject::Embeddings(saved$object, "umap")) == 2L,
              grepl("Find markers", output$results$html, fixed = TRUE))
    session$setInputs(view = "PCA", pc = "2")
    stopifnot(grepl("PC_2", output$pca_coordinates, fixed = TRUE))
    for (view in c("Variable genes", "PCA loadings", "PCA heatmap")) {
        session$setInputs(view = view)
        stopifnot(file.info(output$pdf)$size > 0L)
    }
    clusters <- sort(table(SeuratObject::Idents(saved$object)), decreasing = TRUE)
    stopifnot(length(clusters) > 1L)
    session$setInputs(label_cluster = names(clusters)[1L], label = "Test label", save_label = 1)
    stopifnot(identical(unname(labels()), "Test label"),
              any(grepl("Test label", labeled_object()$cluster_label, fixed = TRUE)))
    session$setInputs(cluster = names(clusters)[1L], marker_test = "wilcox",
                      min_pct = 0.1, logfc = 0.25, marker_run = 1)
    if (is.null(running())) stop(output$status)
    future::value(running()$task)
    session$elapse(300)
    session$flushReact()
    stopifnot(is.null(running()), nrow(markers()) > 0L)
    session$setInputs(marker_genes = utils::head(markers()$gene, 2L))
    for (view in c("Violin", "UMAP", "Heatmap")) {
        session$setInputs(marker_view = view)
        stopifnot(file.info(output$marker_pdf)$size > 0L)
    }
    session$setInputs(all_markers = TRUE, top_markers = 5, marker_run = 2)
    if (is.null(running())) stop(output$status)
    future::value(running()$task)
    session$elapse(300)
    session$flushReact()
    eligible_clusters <- names(clusters)[clusters >= 3 & sum(clusters) - clusters >= 3]
    stopifnot(isTRUE(attr(markers(), "all_clusters")),
              setequal(unique(markers()$cluster), eligible_clusters),
              grepl("cluster", output$marker_table, fixed = TRUE))

    saved$markers <- markers()
    saved$labels <- labels()
    save_count_project(checkpoint_path, project_sample, qc = qc_settings, clustering = saved)
    reopened_cluster <- open_count_project(checkpoint_path)
    stopifnot(identical(SeuratObject::Idents(reopened_cluster$clustering$object),
                       SeuratObject::Idents(saved$object)),
              identical(reopened_cluster$clustering$markers, saved$markers),
              identical(reopened_cluster$clustering$labels, saved$labels))
    script <- output$script
    replay <- local({
        previous <- getwd()
        on.exit(setwd(previous))
        setwd(tempdir())
        logs <- system2(file.path(R.home("bin"), "Rscript"),
                        c("--vanilla", shQuote(script), shQuote(checkpoint_path)),
                        stdout = TRUE, stderr = TRUE)
        if (!is.null(attr(logs, "status"))) stop(paste(logs, collapse = "\n"))
        readRDS("seurat-object.rds")
    })
    stopifnot(identical(SeuratObject::Idents(replay), SeuratObject::Idents(saved$object)))
    pca_match <- all.equal(SeuratObject::Embeddings(replay, "pca"),
                          SeuratObject::Embeddings(saved$object, "pca"))
    umap_match <- all.equal(SeuratObject::Embeddings(replay, "umap"),
                           SeuratObject::Embeddings(saved$object, "umap"))
    if (!isTRUE(pca_match) || !isTRUE(umap_match)) stop("PCA: ", pca_match, ". UMAP: ", umap_match)
    session$setInputs(run = 2)
    stopifnot(!is.null(running()))
    session$setInputs(cancel = 1)
    stopifnot(is.null(running()), identical(checkpoint(), saved[names(checkpoint())]))
    applied_qc(utils::modifyList(qc_settings, list(min_features = 2)))
    session$flushReact()
    stopifnot(grepl("QC filters changed", output$results$html, fixed = TRUE))
})
pop_carry <- reactiveVal(list(required = "Cd4", label = "Cd4 gate", exclude = list(condition = "treated")))
testServer(clustering_server, args = list(project = cluster_project, qc = reactiveVal(qc_settings),
                                          population = pop_carry), {
    session$flushReact()
    expected_left <- sum(project_sample$wells$condition != "treated")
    stopifnot(grepl(sprintf("%s cells retained", expected_left), output$dataset_limits, fixed = TRUE),
              identical(draft()$exclude, list(condition = "treated")))
    session$setInputs(plot_population = "gate")
    stopifnot(identical(draft()$population, pop_carry()))
    expected_gated <- sum(project_sample$wells$condition != "treated" & project_sample$counts["Cd4", ] > 0)
    stopifnot(grepl(sprintf("%s cells retained", expected_gated), output$dataset_limits, fixed = TRUE))
})

# Post-QC Well & Cell Filtering tests
cf_settings <- list(
    use_qc = TRUE,
    filters = list(condition = "baseline"),
    exclude = list(well = "Cell1", "donor group" = "02"),
    gene_filter = list(exclude_genes = c("Cd8a", "Ccr7"), exclude_mode = "any",
                       exclude_layer = "counts", exclude_threshold = 2)
)
cf_eval <- evaluate_cell_filter(project_sample, qc_settings, cf_settings)
cf_combined <- combine_qc_filter(qc_settings, cf_settings)
cf_qc_eval <- evaluate_qc(project_sample, cf_combined)
expected_cf_keep <- project_sample$wells$condition == "baseline" &
    project_sample$wells$well != "Cell1" &
    project_sample$wells[["donor group"]] != "02" &
    !(project_sample$counts["Cd8a", ] > 2 | project_sample$counts["Ccr7", ] > 2)
stopifnot(identical(cf_eval$wells$retained, unname(expected_cf_keep)),
          identical(cf_eval$wells$well[cf_eval$wells$retained], cf_qc_eval$well[cf_qc_eval$retained]))

cf_all_mode <- list(
    use_qc = FALSE,
    gene_filter = list(exclude_genes = c("Cd4", "Cd8a"), exclude_mode = "all",
                       exclude_layer = "data", exclude_threshold = 1,
                       require_genes = "Cd3d", require_mode = "all",
                       require_layer = "counts", require_threshold = 0)
)
cf_all_eval <- evaluate_cell_filter(project_sample, NULL, cf_all_mode)
cf_all_qc_eval <- evaluate_qc(project_sample, combine_qc_filter(NULL, cf_all_mode))
stopifnot(identical(cf_all_eval$wells$well[cf_all_eval$wells$retained], cf_all_qc_eval$well[cf_all_qc_eval$retained]))

cf_checkpoint <- tempfile(fileext = ".rds")
save_count_project(cf_checkpoint, project_sample, qc = qc_settings, cell_filter = cf_settings)
cf_reopened <- open_count_project(cf_checkpoint)
stopifnot(identical(cf_reopened$cell_filter, cf_settings))

cf_proj <- reactiveVal(c(loaded, list(qc = qc_settings)))
cf_ext_ex <- reactiveVal()
cf_script_capture <- NULL

human_feats <- c("RNY1", "RNY4", "RNY1P2", "RPS4Y1", "DDX3Y", "XIST", "HBB", "HBEGF", "MT-CO1", "RPL13", "RPS6KA1", "FOS", "MKI67", "MALAT1")
hp <- cell_filter_presets("Human", features = human_feats)
stopifnot(setequal(hp$y_rna$genes, c("RNY1", "RNY4", "RNY1P2")),
          setequal(hp$y_chromosome$genes, c("RPS4Y1", "DDX3Y")),
          identical(hp$x_inactivation$genes, "XIST"),
          identical(hp$hemoglobin$genes, "HBB"),
          identical(hp$mitochondrial$genes, "MT-CO1"),
          identical(hp$ribosomal$genes, "RPL13"),
          identical(hp$proliferation$genes, "MKI67"),
          identical(hp$nuclear_ambient$genes, "MALAT1"))
mp <- cell_filter_presets("Mouse", features = c("Rny1", "Rny3", "Ddx3y", "Hbb-bs", "mt-Nd1", "Rpl13", "Rps6ka1"))
stopifnot(setequal(mp$y_rna$genes, c("Rny1", "Rny3")),
          identical(mp$y_chromosome$genes, "Ddx3y"),
          identical(mp$ribosomal$genes, "Rpl13"))

testServer(cell_filter_server, args = list(project = cf_proj, qc_raw = reactiveVal(qc_settings),
                                           edit_code = function(wf, st) cf_script_capture <<- r_code_script(wf, st, TRUE),
                                           external_exclude = cf_ext_ex), {
    session$flushReact()
    session$setInputs(exclude_wells = "Cell1", exclude_column = "donor group", exclude_values = "02",
                      exclude_genes = "NoSuchGene", exclude_mode = "any", exclude_layer = "counts",
                      exclude_threshold = 0, apply = 1)
    stopifnot(grepl("absent", output$status, fixed = TRUE), is.null(applied()))
    session$setInputs(exclude_genes = "Cd8a", exclude_threshold = 2, apply = 2)
    stopifnot(!is.null(applied()), identical(applied()$exclude$well, "Cell1"),
              identical(applied()$gene_filter$exclude_genes, "Cd8a"))
    session$setInputs(edit_r = 1)
    stopifnot(grepl("evaluate_cell_filter", cf_script_capture, fixed = TRUE))
    cf_ext_ex(list(exclude = list(condition = "treated"), at = Sys.time()))
    session$flushReact()
    stopifnot(identical(applied()$exclude$condition, "treated"))
})

preset_sample <- project_sample
rownames(preset_sample$counts)[1:3] <- c("RNY1", "RNY4", "HBB")
testServer(cell_filter_server, args = list(project = reactiveVal(list(sample = preset_sample)), qc_raw = reactiveVal()), {
    session$flushReact()
    session$setInputs(gene_preset_species = "Human", gene_preset = "y_rna")
    html <- output$gene_preset_preview$html
    stopifnot(grepl("Detected in matrix (2)", html, fixed = TRUE),
              grepl("RNY1, RNY4", html, fixed = TRUE),
              grepl("add_preset_exclude", html, fixed = TRUE))
    session$setInputs(add_preset_exclude = 1, add_preset_require = 1)
})

# Network & Local Sharing config + modal tests
net_cfg_tmp <- tempfile(fileext = ".json")
withr::local_envvar(c(SCRNA_STUDIO_NET_CONFIG = net_cfg_tmp, SCRNA_STUDIO_SUPERVISED = "1",
                      SCRNA_STUDIO_CONTAINER = "", SCRNA_STUDIO_ACTIVE_HOST = "127.0.0.1",
                      SCRNA_STUDIO_ACTIVE_PORT = "3838"))
stopifnot(identical(studio_resolve_network_settings(c("--desktop"), config = NULL)$host, "127.0.0.1"),
          is.null(studio_resolve_network_settings(c("--desktop"), config = NULL)$port))
studio_write_network_config(TRUE, 4545L)
cfg_read <- studio_read_network_config()
window_settings <- studio_resolve_network_settings("--window", config = cfg_read,
                                                    env_host = "0.0.0.0", env_port = "5050")
stopifnot(identical(window_settings, list(desktop = TRUE, lan = FALSE, host = "127.0.0.1", port = NULL)))
withr::with_options(list(scrna.window = TRUE), {
    html <- as.character(studio_network_modal_ui(studio_current_network_status()))
    stopifnot(grepl("start_web", html, fixed = TRUE), !grepl("apply_network_mode", html, fixed = TRUE),
              identical(studio_read_network_config(), cfg_read))
})
stopifnot(isTRUE(cfg_read$lan), identical(cfg_read$port, 4545L),
          identical(studio_resolve_network_settings(c("--desktop"), config = cfg_read)$host, "0.0.0.0"),
          identical(studio_resolve_network_settings(c("--desktop"), config = cfg_read)$port, 4545L),
          identical(studio_resolve_network_settings(c("--desktop", "--local"), config = cfg_read)$host, "127.0.0.1"),
          identical(studio_resolve_network_settings(c("--desktop", "--lan", "--port", "5050"), config = NULL)$port, 5050L))
modal_html <- as.character(studio_network_modal_ui(studio_current_network_status()))
stopifnot(grepl("apply_network_mode", modal_html, fixed = TRUE), grepl("Local network", modal_html, fixed = TRUE))
studio_clear_network_config()
fresh_modal <- as.character(studio_network_modal_ui(studio_current_network_status()))
stopifnot(grepl("LAN mode has no sign-in", fresh_modal, fixed = TRUE),
          !grepl('id="network_remember"[^>]*checked', fresh_modal))

# Phase 1 regression tests
stopifnot("use_pop_exclude" %in% names(studio_parameters),
          all(vapply(studio_parameters, function(e) nzchar(e$label %||% ""), logical(1L))),
          grepl("studio-help-parameters", home, fixed = TRUE),
          grepl('data-studio-param="resolution"', home, fixed = TRUE),
          grepl(as.character(htmltools::htmlEscape(studio_parameters$resolution$label)), home, fixed = TRUE),
          grepl("Open a dataset to use the R session", home, fixed = TRUE))

stopifnot(studio_dom_id("Plate 1") != studio_dom_id("Plate-1"),
          identical(studio_dom_id("subject_id"), "subject_id"),
          startsWith(studio_dom_id("id_foo"), "id_"),
          studio_dom_id("id_foo") != "id_foo")

rd_files <- list.files("analysis/man", pattern = "\\.Rd$", full.names = TRUE)
stopifnot(length(rd_files) > 0L,
          !any(vapply(rd_files, function(f) any(grepl("`", readLines(f, warn = FALSE), fixed = TRUE)), logical(1L))))

pop_ex_html <- as.character(inherited_population_exclude_ui(NS("test"), list(exclude = list(condition = "treated"))))
stopifnot(grepl("use_pop_exclude", pop_ex_html, fixed = TRUE),
          grepl("condition != treated", pop_ex_html, fixed = TRUE))

lh_html <- as.character(local_help_ui("lh", entry = studio_parameters$resolution,
                                      label = studio_parameters$resolution$label,
                                      question = "How should I set resolution?", hw = hw_cpu_laptop))
stopifnot(grepl("How should I set resolution?", lh_html, fixed = TRUE),
          grepl(as.character(htmltools::htmlEscape(studio_parameters$resolution$label)), lh_html, fixed = TRUE),
          grepl(hw_cpu_laptop$summary, lh_html, fixed = TRUE))
testServer(local_help_server, args = list(project = reactiveVal(NULL), insert_code = identity, apply_gate = identity), {
    ask_fn <- session$getReturned()
    ask_fn(parameter = "resolution")
    stopifnot(identical(active_parameter(), "resolution"),
              identical(active_label(), studio_parameters$resolution$label))
    ask_fn(question = "Custom AI starter prompt")
    stopifnot(identical(active_parameter(), ""), identical(active_label(), ""))
})

qc_alert_project <- reactiveVal(loaded)
testServer(quality_control_server, args = list(project = qc_alert_project), {
    session$flushReact()
    stopifnot(grepl("studio-alert", output$status_alert$html, fixed = TRUE),
              grepl("alert-info", output$status_alert$html, fixed = TRUE),
              grepl("Filter A pending", output$comparison_status_alert$html, fixed = TRUE))
    session$setInputs(min_features = 1, max_features = NA, min_counts = 1, max_counts = NA, max_mito = 100, apply = 1)
    stopifnot(grepl("alert-success", output$status_alert$html, fixed = TRUE))
    session$setInputs(capture_a = 1, min_features = 2)
    stopifnot(grepl("alert-warning", output$status_alert$html, fixed = TRUE),
              grepl("Filter A captured", output$comparison_status_alert$html, fixed = TRUE))
})

testServer(cell_filter_server, args = list(project = reactiveVal(list(sample = project_sample)),
                                           qc_raw = reactiveVal(qc_settings)), {
    session$flushReact()
    stopifnot(grepl("studio-alert", output$status_alert$html, fixed = TRUE),
              grepl("alert-info", output$status_alert$html, fixed = TRUE))
    session$setInputs(use_qc = FALSE, inspect_scope = "all",
                      exclude_genes = "Cd8a", exclude_mode = "any", exclude_layer = "data", exclude_threshold = 1,
                      require_genes = "Cd3d", require_mode = "all", require_layer = "counts", require_threshold = 0,
                      apply = 1)
    stopifnot(grepl("alert-success", output$status_alert$html, fixed = TRUE),
              grepl("Cd8a (data)", output$cell_table, fixed = TRUE),
              grepl("Cd3d (counts)", output$cell_table, fixed = TRUE))
})

testServer(gene_counts_server, args = list(project = reactiveVal(loaded)), {
    session$flushReact()
    session$setInputs(genes = "cd62L")
    session$flushReact()
    stopifnot(grepl("Unavailable symbols: cd62L", output$gene_feedback$html, fixed = TRUE))
    session$setInputs(genes = c("cd62L", "cd4"))
    session$flushReact()
    stopifnot(grepl("Unavailable symbols: cd62L, cd4", output$gene_feedback$html, fixed = TRUE),
              grepl("cd4 → Cd4", output$gene_feedback$html, fixed = TRUE))
    session$setInputs(genes = "Cd4", threshold = -1, filter_column = "", group_by = "", run = 1)
    stopifnot(grepl("studio-alert", output$error_alert$html, fixed = TRUE),
              grepl("alert-danger", output$error_alert$html, fixed = TRUE))
})

testServer(clustering_server, args = list(project = reactiveVal(loaded), qc = reactiveVal(qc_settings)), {
    session$flushReact()
    session$setInputs(exclude_column = "condition", exclude_values = "treated", pin_exclude = 1)
    session$setInputs(exclude_column = "")
    session$flushReact()
    stopifnot(identical(exclusions$values()$condition, "treated"))
    session$setInputs(reset_clustering = 1)
    session$flushReact()
    stopifnot(length(exclusions$values()) == 0L)
})

testServer(reference_integration_server, args = list(project = reactiveVal(loaded), qc = reactiveVal(qc_settings)), {
    session$flushReact()
    session$setInputs(exclude_column = "condition", exclude_values = "treated", pin_exclude = 1)
    session$setInputs(exclude_column = "")
    session$flushReact()
    stopifnot(identical(exclusions$values()$condition, "treated"))
    session$setInputs(reset_integration = 1)
    session$flushReact()
    stopifnot(length(exclusions$values()) == 0L)
})

mat600 <- matrix(1L, nrow = 2L, ncol = 600L, dimnames = list(c("Cd4", "Cd8a"), paste0("Cell", seq_len(600L))))
rds600 <- tempfile(fileext = ".rds")
saveRDS(mat600, rds600)
sample600 <- read_integration_reference(rds600)
import_profiles_np <- reactiveVal(list())
testServer(import_server, args = list(roots = c(Workspace = temp_parent), plate_profiles = import_profiles_np), {
    project(list(sample = sample600))
    session$flushReact()
    stopifnot(grepl('data-studio-server-selectize="true"', output$non_plate_assign_panel$html, fixed = TRUE))
    session$setInputs(non_plate_cells_ready = 1, non_plate_cells = c("Cell550", "Cell600"))
    session$flushReact()
    session$setInputs(custom_field_name = "batch", add_custom_field = 1)
    session$flushReact()
    stopifnot(grepl('<span class="studio-plate-sel-count">2</span>', output$multi_editor_ui$html, fixed = TRUE))
    session$setInputs(mf_val_condition = "treated", apply_multi_annotation = 1)
    stopifnot(identical(project()$sample$wells$condition[c(550L, 600L)], c("treated", "treated")))
})

plate_mat <- matrix(1L, nrow = 2L, ncol = 4L, dimnames = list(c("Cd4", "Cd8a"), c("P1_A1", "P1_A2", "P2_A1", "P2_A2")))
plate_rds <- tempfile(fileext = ".rds")
saveRDS(plate_mat, plate_rds)
plate_sample <- read_integration_reference(plate_rds)
plate_sample <- set_count_metadata(plate_sample, "plate_id", c("P1_A1", "P1_A2", "P2_A1", "P2_A2"),
                                   c("Plate 1", "Plate 1", "Plate-1", "Plate-1"))
plate_sample <- set_count_metadata(plate_sample, "well_row", c("P1_A1", "P1_A2", "P2_A1", "P2_A2"), rep("A", 4L))
plate_sample <- set_count_metadata(plate_sample, "well_column", c("P1_A1", "P1_A2", "P2_A1", "P2_A2"),
                                   c("1", "2", "1", "2"))
plate_cp <- tempfile(fileext = ".rds")
import_profiles_pl <- reactiveVal(list())
testServer(import_server, args = list(roots = c(Workspace = temp_parent), plate_profiles = import_profiles_pl), {
    project(list(sample = plate_sample))
    session$flushReact()
    session$setInputs(editor_row = "well_row", editor_column = "well_column", editor_plate = "plate_id")
    pills_html <- output$plate_pills_ui$html
    stopifnot(grepl(paste0("plate_pill_", studio_dom_id("Plate 1")), pills_html, fixed = TRUE),
              grepl(paste0("plate_pill_", studio_dom_id("Plate-1")), pills_html, fixed = TRUE))
    session$setInputs(custom_field_name = "tissue", add_custom_field = 1)
    session$setInputs(mf_val_condition = "Control", mf_val_tissue = "Blood", save_profile = 1)
    stopifnot(length(import_profiles_pl()) == 1L)
    saved_pname <- names(import_profiles_pl())[[1L]]
    save_count_project(plate_cp, project()$sample, plate_profiles = import_profiles_pl())
    stopifnot(identical(open_count_project(plate_cp)$plate_profiles, import_profiles_pl()))
    load_project(function() list(sample = h5_sample))
    session$flushReact()
    stopifnot(length(import_profiles_pl()) == 0L)
    load_project(function() open_count_project(plate_cp))
    session$flushReact()
    stopifnot(identical(names(import_profiles_pl()), saved_pname))
    profs_with_extra <- list("Donor A" = list(condition = "Control", tissue = "Blood", cohort = "Cohort1"))
    save_count_project(plate_cp, plate_sample, plate_profiles = profs_with_extra)
    load_project(function() open_count_project(plate_cp))
    session$flushReact()
    session$setInputs(mf_val_condition = "", mf_val_tissue = "")
    do.call(session$setInputs, stats::setNames(list(1), paste0("load_profile_", studio_dom_id("Donor A"))))
    session$flushReact()
    me_html <- output$multi_editor_ui$html
    stopifnot(grepl('value="Cohort1"', me_html, fixed = TRUE),
              grepl('value="Blood"', me_html, fixed = TRUE),
              grepl('value="Control"', me_html, fixed = TRUE))
    do.call(session$setInputs, stats::setNames(list(1), paste0("rename_profile_", studio_dom_id("Donor A"))))
    session$setInputs(rename_profile_input = "Donor B", confirm_rename_profile = 1)
    stopifnot(identical(names(import_profiles_pl()), "Donor B"))
    session$setInputs(editor_visible_plate = "Plate 1")
    session$setInputs(plate_selection = list(key = plate_map()$key, positions = "1"),
                      mf_val_condition = "Control", apply_multi_annotation = 1)
    stopifnot(identical(names(import_profiles_pl()), "Donor B"))
    do.call(session$setInputs, stats::setNames(list(1), paste0("delete_profile_", studio_dom_id("Donor B"))))
    stopifnot(length(import_profiles_pl()) == 0L)
})

testServer(app, {
    session$setInputs("import-demo" = 1)
    session$flushReact()
    stopifnot(!grepl("is-complete", strsplit(output$home_pipeline$html, 'data-studio-view="plots"', fixed = TRUE)[[1L]][2L], fixed = TRUE),
              !grepl('(?s)<li class="is-done">\\s*<i[^>]*></i>\\s*<span>5\\.', output$home_demo$html, perl = TRUE))
    session$setInputs("bubble-genes" = "MS4A1", "bubble-source" = "Metadata groups",
                      "bubble-group_by" = "", "bubble-layer" = "data", "bubble-threshold" = 0,
                      "bubble-sizing" = "Continuous", "bubble-palette" = "D",
                      "bubble-dot_size" = 10, "bubble-axis_size" = 11, "bubble-run" = 1)
    session$flushReact()
    stopifnot(!is.null(bubble_plot()),
              grepl("is-complete", strsplit(output$home_pipeline$html, 'data-studio-view="plots"', fixed = TRUE)[[1L]][2L], fixed = TRUE),
              grepl('(?s)<li class="is-done">\\s*<i[^>]*></i>\\s*<span>5\\.', output$home_demo$html, perl = TRUE))
    session$setInputs(studio_ai_prompt = list(prompt = "How does resolution work?", id = 1))
    session$flushReact()
})

testServer(plots_server, args = list(project = reactiveVal(loaded), qc = reactiveVal(qc_settings),
                                     population = reactiveVal(), clustering = reactiveVal(),
                                     integration = reactiveVal()), {
    session$flushReact()
    panel_html <- output$panel$html
    stopifnot(grepl('-plot_type"', panel_html, fixed = TRUE),
              !grepl('data-for="[^"]*-plot_type"', panel_html, perl = TRUE))
    for (pt in c("histogram", "violin", "box", "scatter", "bar")) {
        session$setInputs(plot_type = pt, data_source = if (pt == "bar") "metadata" else "qc",
                          x = "detected_genes", y = "total_counts", group = "condition", use_qc = TRUE, draw = 1)
        session$flushReact()
        stopifnot(identical(applied()$type, pt), inherits(result()$plot, "ggplot"))
    }
})

# Phase 3.5: Gene alias & CD-nomenclature resolver tests
stopifnot(
    identical(is_gene_alias_phrase(c("Integrin alpha4", "Integrin alpha-4", "L-selectin", "E-cadherin", "not_a_real_phrase")),
              c(TRUE, TRUE, TRUE, TRUE, FALSE)),
    identical(parse_gene_list("Integrin alpha4"), "Integrin alpha4"),
    identical(parse_gene_list("Cd4 Integrin alpha4 cd62L"), c("Cd4", "Integrin alpha4", "cd62L")),
    identical(parse_gene_list("Cd4 Cd8a Ccr7"), c("Cd4", "Cd8a", "Ccr7")),
    identical(parse_gene_list("Integrin alpha-4, L-selectin; CD45RA"), c("Integrin alpha-4", "L-selectin", "CD45RA"))
)

mouse_alias_feats <- c("Sell", "Ptprc", "Il7r", "Il2ra", "Itgam", "Itgax", "Itga4", "Itgb1",
                       "Pdcd1", "Cd274", "Cdh1", "Epcam", "Ly6a", "Adgre1", "Isg20", "Snca",
                       "Cd3d", "Cd3e", "Cd3g", "mt-Nd1")
mouse_res <- resolve_gene_aliases(
    c("CD62L", "cd62L", "L-selectin", "CD45", "CD45RA", "B220", "CD127", "CD25",
      "CD11b", "CD11c", "CD49d", "Integrin alpha4", "Integrin alpha-4", "VLA-4", "CD29",
      "PD-1", "PD-L1", "E-cadherin", "EpCAM", "Sca-1", "F4/80", "CD3"),
    mouse_alias_feats
)
mouse_match <- stats::setNames(mouse_res$match, mouse_res$query)
mouse_kind <- stats::setNames(mouse_res$kind, mouse_res$query)
stopifnot(
    identical(unname(mouse_match[c("CD62L", "cd62L", "L-selectin")]), rep("Sell", 3L)),
    identical(unname(mouse_match[c("CD45", "CD45RA", "B220")]), rep("Ptprc", 3L)),
    identical(mouse_match[["CD127"]], "Il7r"),
    identical(mouse_match[["CD25"]], "Il2ra"),
    identical(mouse_match[["CD11b"]], "Itgam"),
    identical(mouse_match[["CD11c"]], "Itgax"),
    identical(unname(mouse_match[c("CD49d", "Integrin alpha4", "Integrin alpha-4", "VLA-4")]), rep("Itga4", 4L)),
    identical(mouse_match[["CD29"]], "Itgb1"),
    identical(mouse_match[["PD-1"]], "Pdcd1"),
    identical(mouse_match[["PD-L1"]], "Cd274"),
    identical(mouse_match[["E-cadherin"]], "Cdh1"),
    identical(mouse_match[["EpCAM"]], "Epcam"),
    identical(mouse_match[["Sca-1"]], "Ly6a"),
    identical(mouse_match[["F4/80"]], "Adgre1"),
    identical(mouse_kind[["CD3"]], "ambiguous"),
    setequal(mouse_res$candidates[[which(mouse_res$query == "CD3")]], c("Cd3d", "Cd3e", "Cd3g"))
)

mouse_hints <- gene_alias_hints(mouse_alias_feats)
stopifnot(grepl("CD62L", mouse_hints[["Sell"]], fixed = TRUE),
          grepl("CD45|B220", mouse_hints[["Ptprc"]]),
          grepl("CD49d|Integrin alpha4|VLA-4", mouse_hints[["Itga4"]]))

human_alias_feats <- c("SELL", "PTPRC", "IL7R", "IL2RA", "ITGAM", "ITGAX", "ITGA4", "ITGB1",
                       "PDCD1", "CD274", "CDH1", "EPCAM", "ISG20", "SNCA", "CD3D", "CD3E", "CD3G", "MT-CO1")
human_res <- resolve_gene_aliases(
    c("CD62L", "B220", "CD127", "CD25", "CD11b", "CD11c", "Integrin alpha4", "VLA-4",
      "CD29", "PD-1", "PD-L1", "E-cadherin", "EpCAM", "CD3"),
    human_alias_feats
)
human_match <- stats::setNames(human_res$match, human_res$query)
stopifnot(
    identical(human_match[["CD62L"]], "SELL"),
    identical(human_match[["B220"]], "PTPRC"),
    identical(human_match[["CD127"]], "IL7R"),
    identical(human_match[["CD25"]], "IL2RA"),
    identical(human_match[["CD11b"]], "ITGAM"),
    identical(human_match[["CD11c"]], "ITGAX"),
    identical(unname(human_match[c("Integrin alpha4", "VLA-4")]), c("ITGA4", "ITGA4")),
    identical(human_match[["CD29"]], "ITGB1"),
    identical(human_match[["PD-1"]], "PDCD1"),
    identical(human_match[["PD-L1"]], "CD274"),
    identical(human_match[["E-cadherin"]], "CDH1"),
    identical(human_match[["EpCAM"]], "EPCAM"),
    identical(human_res$kind[[which(human_res$query == "CD3")]], "ambiguous")
)

gs_df <- gene_selector_choices(mouse_alias_feats)
stopifnot(all(c("value", "label", "aliases") %in% names(gs_df)),
          grepl("CD62L", gs_df$aliases[gs_df$value == "Sell"], fixed = TRUE))
gs_html <- as.character(gene_selector("alias_test", "Genes", parameter = "genes"))
stopifnot(grepl('data-studio-gene-selector="true"', gs_html, fixed = TRUE),
          grepl("searchField", gs_html, fixed = TRUE))

alias_sample <- project_sample
rownames(alias_sample$counts)[1:5] <- c("Sell", "Itga4", "Ptprc", "Cd3d", "Cd3e")
alias_loaded <- list(sample = alias_sample)
testServer(gene_counts_server, args = list(project = reactiveVal(alias_loaded)), {
    session$flushReact()
    session$setInputs(genes = "cd62L, Integrin alpha4")
    session$flushReact()
    stopifnot(grepl("cd62L → Sell", output$gene_feedback$html, fixed = TRUE),
              grepl("Integrin alpha4 → Itga4", output$gene_feedback$html, fixed = TRUE),
              grepl("Use matching gene symbols", output$gene_feedback$html, fixed = TRUE))
    session$setInputs(genes = "CD3")
    session$flushReact()
    stopifnot(grepl("Possible matches:", output$gene_feedback$html, fixed = TRUE),
              grepl("Cd3d / Cd3e", output$gene_feedback$html, fixed = TRUE))
})

# Plate editor auto-range selection and pre-fill tests
prefill_df <- data.frame(
    well = c("A1", "A2", "A3"),
    condition = c("Control", "Control", "Treated"),
    tissue = c("Blood", NA_character_, "Blood"),
    stringsAsFactors = FALSE
)
sum_uni <- summarize_selection_field_values(prefill_df, c("A1", "A2"), c("condition", "tissue", "batch"))
stopifnot(identical(sum_uni$condition, list(state = "uniform", value = "Control")),
          identical(sum_uni$tissue, list(state = "mixed", value = "")),
          identical(sum_uni$batch, list(state = "empty", value = "")))
sum_mix <- summarize_selection_field_values(prefill_df, c("A1", "A3"), c("condition", "tissue"))
stopifnot(identical(sum_mix$condition, list(state = "mixed", value = "")),
          identical(sum_mix$tissue, list(state = "uniform", value = "Blood")))

plate_auto_sample <- set_count_metadata(plate_sample, "condition", c("P1_A1", "P1_A2"), c("Control", "Treated"))
plate_auto_sample <- set_count_metadata(plate_auto_sample, "tissue", c("P1_A1", "P1_A2"), c("Blood", "Blood"))
plate_auto_sample <- set_count_metadata(plate_auto_sample, "batch", c("P1_A1", "P1_A2"), c("Batch7", "Batch7"))
testServer(import_server, args = list(roots = c(Workspace = temp_parent), plate_profiles = reactiveVal(list())), {
    project(list(sample = plate_auto_sample))
    session$flushReact()
    session$setInputs(editor_row = "well_row", editor_column = "well_column", editor_plate = "plate_id")
    session$setInputs(editor_visible_plate = "Plate 1")
    session$flushReact()
    st <- attr(plate_map, "studio_state")
    session$setInputs(plate_range_mode = "linear", plate_range = "A1:A2")
    session$flushReact()
    stopifnot(identical(st$last_range_selection()$positions, c("1", "2")))
    session$setInputs(plate_range_mode = "rect")
    session$flushReact()
    stopifnot(identical(st$last_range_selection()$positions, c("1", "2")))
    session$setInputs(plate_range = "")
    session$flushReact()
    stopifnot(length(st$last_range_selection()$positions) == 0L)
    session$setInputs(plate_selection = list(key = plate_map()$key, positions = "1"))
    session$flushReact()
    pf1 <- st$selection_prefill()
    stopifnot(identical(pf1$condition, list(state = "uniform", value = "Control")),
              identical(pf1$tissue, list(state = "uniform", value = "Blood")))
    session$setInputs(plate_selection = list(key = plate_map()$key, positions = c("1", "2")))
    session$flushReact()
    pf12 <- st$selection_prefill()
    stopifnot(identical(pf12$condition, list(state = "mixed", value = "")),
              identical(pf12$tissue, list(state = "uniform", value = "Blood")))
    session$setInputs(custom_field_name = "custom_lot", add_custom_field = 1)
    session$flushReact()
    me_html <- output$multi_editor_ui$html
    stopifnot(grepl('value="Blood"', me_html, fixed = TRUE),
              grepl("Mixed values", me_html, fixed = TRUE))
})

# Phase 3.6: Local AI dynamic context, offline KB RAG, capabilities, tools, vision, and triggers
b_comp <- ai_budget_for_hardware(hw_compact)
b_ws <- ai_budget_for_hardware(hw_workstation)
stopifnot(b_comp$num_ctx == 8192L, b_ws$num_ctx == 32768L,
          b_comp$num_predict >= 1536L, b_comp$max_prompt_chars < b_ws$max_prompt_chars)

kb_pkg <- scRNAStudio::ai_kb_chunks()
stopifnot(nrow(kb_pkg$chunks) >= 70L,
          all(c("api", "script", "guide", "faq", "seurat") %in% kb_pkg$chunks$source))
kb_hits_l <- scRNAStudio::search_ai_kb("LayerData counts Seurat 6", workflow = "R Code", top_k = 3L)
stopifnot(nrow(kb_hits_l) >= 1L, any(grepl("LayerData", kb_hits_l$text, fixed = TRUE)))
rrf_test <- scRNAStudio::combine_hybrid_ranks(c(10, 8, 0), c(0, 8, 10))
stopifnot(rrf_test[[2L]] > rrf_test[[1L]], rrf_test[[2L]] > rrf_test[[3L]])

rel_params <- select_relevant_parameters("UMAP resolution", parameter = "resolution",
                                         workflow = "Clustering & Markers", limit = 8L)
stopifnot(length(rel_params) == 8L, startsWith(rel_params[[1L]], "resolution |"),
          identical(workflow_from_workspace("code"), "R Code"))

ai_markers_df <- data.frame(
    gene = c("Cd4", "Cd3d", "Cd8a"),
    avg_log2FC = c(2.4, 1.9, 2.2),
    pct.1 = c(0.9, 0.85, 0.8),
    pct.2 = c(0.1, 0.2, 0.08),
    p_val_adj = c(1e-10, 1e-8, 1e-9),
    cluster = c("0", "0", "1"),
    stringsAsFactors = FALSE
)
ai_state <- list(
    qc = profiles$a,
    population = list(label = "T helpers", required = "Cd4", any_of = "Cd3d", forbidden = character(), receptors = "Cd3e"),
    clustering = list(object = clustered_gated, settings = list(dimensions = 6L, variable_features = 200L, resolution = 0.5),
                      labels = c("0" = "CD4 T"), markers = ai_markers_df),
    code_result = list(schema = list(cells = 180L, assays = list(RNA = c("counts", "data")),
                                     reductions = "pca", metadata = c("condition", "donor group")),
                       console = "Error in LayerData(obj, slot = \"counts\"): unused argument\n", errors = TRUE)
)
ai_ctx <- local_help_context(loaded, parameter = "resolution",
                             question = "How does cd4 and MS4A1 look in Cd3d clusters?",
                             workflow = "Clustering & Markers", state = ai_state, hw = hw_compact)
stopifnot(nchar(ai_ctx) <= b_comp$max_prompt_chars,
          grepl("cd4 -> Cd4", ai_ctx, fixed = TRUE),
          grepl("Top PCA SDs", ai_ctx, fixed = TRUE),
          grepl("Top markers per cluster:", ai_ctx, fixed = TRUE),
          grepl("Recent R Console output:", ai_ctx, fixed = TRUE))

vg_good <- validate_local_help_gate(list(required = c("cd4"), any_of = c("Cd3d"), forbidden = character()),
                                    rownames(project$counts))
vg_bad <- validate_local_help_gate(list(required = c("Cd4", "FAKE_GENE"), any_of = character(), forbidden = character()),
                                   rownames(project$counts))
stopifnot(isTRUE(vg_good$valid), identical(vg_good$normalized$required, "Cd4"),
          !isTRUE(vg_bad$valid), identical(vg_bad$missing, "FAKE_GENE"))

local({
    code_q <- "Write R code to summarize QC by donor."
    gate_q <- "Draft a population gate with CD4 but exclude Cd3d."
    chat_q <- "How do I interpret my R code error?"
    ctx <- function(q) local_help_context(loaded, question = q, state = ai_state, hw = hw_compact)
    code_ctx <- ctx(code_q)
    gate_ctx <- ctx(gate_q)
    chat_ctx <- ctx(chat_q)
    for (prompt in list(code_ctx, gate_ctx, chat_ctx)) {
        stopifnot(grepl("ask one focused question", prompt, fixed = TRUE),
                  grepl("Never invent data", prompt, fixed = TRUE))
    }
    short_q <- "R code for cells per donor"
    short_messages <- build_chat_messages(ctx(short_q), list(), short_q)
    stopifnot(identical(short_messages[[1L]]$role, "system"),
              grepl("Copy requested column names verbatim", short_messages[[1L]]$content, fixed = TRUE),
              grepl("freq <- table(", short_messages[[1L]]$content, fixed = TRUE),
              !grepl("freq <- table(", ctx("R code for median counts by donor"), fixed = TRUE),
              identical(short_messages[[2L]], list(role = "user", content = short_q)),
              identical(local_help_draft_type("Count cells by sample in R"), "r"),
              identical(local_help_draft_type("Give me a script for this"), "r"),
              identical(local_help_draft_type("Gate for CD4"), "gate"),
              identical(local_help_draft_type("How many cells per donor?"), "chat"),
              identical(local_help_draft_type("What is a factor in R?"), "chat"))
    stopifnot(nchar(code_ctx) <= 3500L, nchar(gate_ctx) <= 3500L,
              grepl("obj$nCount_RNA", code_ctx, fixed = TRUE),
              grepl("Recent R Console output", code_ctx, fixed = TRUE),
              !grepl("population_gate", code_ctx, fixed = TRUE),
              grepl("population_gate", gate_ctx, fixed = TRUE),
              grepl("CD4 -> Cd4", gate_ctx, fixed = TRUE),
              identical(local_help_draft_type(chat_q), "chat"))
    request <- function(q, deep = FALSE) local_help_chat_body(
        "test", build_chat_messages("system", list(), q), list(tools = TRUE, thinking = TRUE),
        b_comp, deep)
    stopifnot(is.null(request(gate_q)$tools), is.null(request(code_q)$tools),
              identical(request(code_q)$options$temperature, 0),
              length(request(chat_q)$tools) > 0L, length(request(code_q, TRUE)$tools) > 0L,
              isTRUE(request(code_q, TRUE)$think),
              identical(extract_r_block("Draft\n```R\nx <- 3\nx\n```"), "x <- 3\nx"))
    stopifnot(!lint_seurat6_r_code("obj[")$ok,
              !lint_seurat6_r_code('GetAssayData(obj, slot = "counts")')$ok,
              !lint_seurat6_r_code("obj@assays$RNA@counts")$ok,
              lint_seurat6_r_code('message("slot =") # obj@assays$RNA@counts')$ok,
              is.null(lint_seurat6_r_code('message("%>%")')$note),
              grepl("magrittr", lint_seurat6_r_code("obj %>% head()")$note))

    block <- '```json\n{"type":"population_gate","required":["CD20"],"any_of":[],"forbidden":["MS4A1"]}\n```'
    gate <- local_help_gate(block)
    conflict <- validate_local_help_gate(gate, c("MS4A1", "CD3D"))
    stopifnot(!conflict$valid, identical(conflict$conflicts, "MS4A1"),
              !validate_local_help_gate(gate, character())$valid,
              is.null(local_help_gate(sub("forbidden", "exclude", block))),
              is.null(local_help_gate(sub('"any_of":', '"extra":[],"any_of":', block, fixed = TRUE))),
              validate_local_help_gate(local_help_gate(sub("MS4A1", "CD3D", block)), c("MS4A1", "CD3D"))$valid)
})

testServer(local_help_server, args = list(project = reactiveVal(list(sample = list(
    counts = matrix(1, nrow = 2L, dimnames = list(c("MS4A1", "CD3D"), NULL))))),
    insert_code = identity, apply_gate = reactiveVal(NULL)), {
    answer_project(project())
    answer('```json\n{"type":"population_gate","required":["CD20"],"any_of":[],"forbidden":["MS4A1"]}\n```')
    session$flushReact()
    stopifnot(grepl("Included and excluded", output$result$html, fixed = TRUE),
              !grepl("Fill population gene rules", output$result$html, fixed = TRUE))
    session$setInputs(apply_gate = 1)
    stopifnot(is.null(apply_gate()))
    answer(sub("MS4A1", "CD3D", answer()))
    session$flushReact()
    stopifnot(grepl("Fill population gene rules", output$result$html, fixed = TRUE))
    session$setInputs(apply_gate = 2)
    stopifnot(identical(apply_gate()$required, "MS4A1"), identical(apply_gate()$forbidden, "CD3D"))
    answer("```r\nobj %>% head()\n```")
    session$flushReact()
    stopifnot(grepl("magrittr", output$result$html, fixed = TRUE),
              grepl("Append R draft to editor", output$result$html, fixed = TRUE))
})

tool_res_g <- execute_studio_tool("check_genes", list(genes = c("cd4", "NOPE"), group_by = "condition"),
                                  list(sample = project))
tool_res_m <- execute_studio_tool("get_cluster_markers", list(cluster = "0", top_n = 2L),
                                  list(markers = ai_markers_df))
tool_res_m_nocl <- execute_studio_tool("get_cluster_markers", list(top_n = 2L),
                                       list(markers = ai_markers_df[, setdiff(names(ai_markers_df), "cluster"), drop = FALSE]))
tool_res_q <- execute_studio_tool("get_group_qc_stats", list(group_by = "condition"),
                                  list(sample = project, qc = profiles$a))
tool_res_d <- execute_studio_tool("search_studio_docs", list(query = "LayerData"), list())
gene_desc <- scRNAStudio::describe_gene_symbols(c("MS4A1", "CD62L", "Sell"))
kb_bio <- scRNAStudio::search_ai_kb("droplet 10x vs plate smart-seq2 umi qc", top_k = 4L)
kb_mk <- scRNAStudio::search_ai_kb("canonical B cell and T cell markers MS4A1 CD3D", workflow = "Clustering & Markers", top_k = 4L)
no_sample_ground <- ground_question_genes("What is MS4A1 and CD62L?", NULL)
no_sample_tool <- execute_studio_tool("check_genes", list(genes = c("MS4A1", "CD62L")), list(sample = NULL))
stopifnot(grepl("cd4 -> Cd4", tool_res_g, fixed = TRUE),
          nrow(gene_desc) == 3L,
          identical(gene_desc$human_symbol[[1L]], "MS4A1"),
          identical(gene_desc$human_symbol[[2L]], "SELL"),
          nzchar(gene_desc$name[[1L]]),
          any(kb_bio$source == "biology"),
          any(kb_mk$source == "markers"),
          grepl("MS4A1", no_sample_ground$summary, fixed = TRUE),
          grepl("SELL", no_sample_tool, fixed = TRUE),
          grepl("Cluster 0:", tool_res_m, fixed = TRUE),
          grepl("Cluster selected:", tool_res_m_nocl, fixed = TRUE),
          grepl("retained=", tool_res_q, fixed = TRUE),
          grepl("LayerData", tool_res_d, fixed = TRUE),
          isTRUE(parse_ollama_capabilities(list(), "qwen3.5:4b")$vision),
          isTRUE(parse_ollama_capabilities(list(), "qwen3.5:4b")$tools),
          length(build_chat_messages("SYS", list(list(question = "Q1", content = "A1")), "Q2")) == 4L,
          nchar(render_attached_plot_b64("qc_hist", loaded)) > 500L,
          all(c("%||%", "ollama_request", "execute_studio_tool") %in% names(ollama_worker_helpers())))

ai_trigger_calls <- list()
record_ai_trigger <- function(parameter = "", label = "", question = NULL) {
    ai_trigger_calls[[length(ai_trigger_calls) + 1L]] <<- list(parameter = parameter, label = label, question = question)
}
testServer(quality_control_server, args = list(project = reactiveVal(loaded), ask_ai = record_ai_trigger), {
    session$flushReact()
    session$setInputs(min_features = 5, max_features = NA, min_counts = 10, max_counts = NA, max_mito = 25,
                      ask_qc_cutoffs = 1)
    stopifnot(length(ai_trigger_calls) == 1L, identical(ai_trigger_calls[[1L]]$parameter, "min_features"))
})
testServer(clustering_server, args = list(project = reactiveVal(loaded), qc = reactiveVal(qc_settings),
                                          ask_ai = record_ai_trigger), {
    session$flushReact()
    checkpoint(list(object = clustered_gated, qc = qc_settings, settings = list()))
    markers(ai_markers_df)
    session$flushReact()
    session$setInputs(ask_label_markers = 1)
    session$flushReact()
    stopifnot(length(ai_trigger_calls) == 2L, identical(ai_trigger_calls[[2L]]$parameter, "cluster_label"))
})
testServer(r_code_server, args = list(project = reactiveVal(loaded), clustering = reactiveVal(),
                                      integration = reactiveVal(), analysis_busy = reactiveVal(),
                                      code_state = reactiveVal(), navigate = identity,
                                      code_result = reactiveVal(), ask_ai = record_ai_trigger), {
    session$flushReact()
    result(list(console = "Error: object 'foo' not found\n", errors = TRUE))
    session$flushReact()
    stopifnot(grepl("ask_fix_error", output$ai_error_action$html, fixed = TRUE))
    session$setInputs(ask_fix_error = 1)
    stopifnot(length(ai_trigger_calls) == 3L, identical(ai_trigger_calls[[3L]]$parameter, "code_source"))
})

stopifnot(file.exists("LICENSE"), file.exists("THIRD_PARTY_LICENSES.md"),
          grepl("License: MIT + file LICENSE", paste(readLines("analysis/DESCRIPTION", warn = FALSE), collapse = "\n"), fixed = TRUE))

# Phase 3.8 non-plate / droplet dataset detection & sample-sheet metadata test
droplet_sample <- list(
    name = "Droplet Multi-Sample",
    counts = project$counts,
    wells = data.frame(
        well = colnames(project$counts),
        barcode = colnames(project$counts),
        sample = rep(c("LibA", "LibB"), length.out = ncol(project$counts)),
        stringsAsFactors = FALSE
    )
)
stopifnot(!scRNAStudio::is_plate_dataset(droplet_sample))
sheet_path <- tempfile(fileext = ".csv")
utils::write.csv(data.frame(sample = c("LibA", "LibB"), condition = c("Control", "Treated"),
                            batch = c("B1", "B2"), stringsAsFactors = FALSE),
                 sheet_path, row.names = FALSE)
droplet_annotated <- scRNAStudio::attach_count_metadata(droplet_sample, sheet_path)
unlink(sheet_path)
stopifnot(all(droplet_annotated$wells$condition[droplet_annotated$wells$sample == "LibA"] == "Control"),
          all(droplet_annotated$wells$condition[droplet_annotated$wells$sample == "LibB"] == "Treated"),
          !scRNAStudio::is_plate_dataset(droplet_annotated))
plate_like_sample <- droplet_annotated
plate_like_sample$wells$well_row <- rep(c("A", "B"), length.out = nrow(plate_like_sample$wells))
plate_like_sample$wells$well_column <- rep(c("1", "2"), length.out = nrow(plate_like_sample$wells))
stopifnot(scRNAStudio::is_plate_dataset(plate_like_sample))

# Phase 3.10 customizable non-dot plots & pure ggplot2 R code export
styled_bar <- scRNAStudio::build_cell_plot(project, list(
    type = "bar", source = "metadata", group = "donor group",
    bar_percent = TRUE, fill_color = "#0d9488", theme_name = "classic", title = "Group Share"
))
styled_vln <- scRNAStudio::build_cell_plot(project, list(
    type = "violin", source = "expression", x = "Cd4", layer = "counts", group = "donor group",
    palette = "okabe_ito", show_points = TRUE, show_box = TRUE, log_y = TRUE, theme_name = "bw"
))
styled_scat <- scRNAStudio::build_cell_plot(project, list(
    type = "scatter", source = "qc", x = "detected_genes", y = "total_counts", group = "donor group",
    point_size = 1.4, point_alpha = 0.5, log_x = TRUE, log_y = TRUE, legend_position = "bottom"
))
stopifnot(inherits(styled_bar$plot, "ggplot"), "pct" %in% names(styled_bar$table),
          abs(sum(styled_bar$table$pct) - 100) < 0.1,
          inherits(styled_vln$plot, "ggplot"), inherits(styled_scat$plot, "ggplot"))
for (cp_spec in list(
    list(type = "histogram", source = "qc", x = "detected_genes", group = "donor group", hist_bins = 20L, log_x = TRUE),
    list(type = "violin", source = "expression", x = "Cd4", layer = "counts", group = "donor group", palette = "okabe_ito", show_points = TRUE, show_box = TRUE),
    list(type = "box", source = "qc", x = "total_counts", group = "donor group", palette = "single", show_points = TRUE),
    list(type = "scatter", source = "qc", x = "detected_genes", y = "total_counts", group = "donor group", point_size = 1.2, point_alpha = 0.6),
    list(type = "bar", source = "metadata", group = "donor group", bar_percent = TRUE, fill_color = "#0d9488")
)) {
    cp_code <- r_code_script("cell_plot", cp_spec)
    stopifnot(grepl("ggplot(", cp_code, fixed = TRUE))
    cp_env <- new.env(parent = globalenv())
    cp_env$studio_sample <- project
    cp_env$obj <- NULL
    eval(parse(text = cp_code), envir = cp_env)
    stopifnot(inherits(cp_env$p, "ggplot"))
}

# v0.2 tests: SCTransform, IntegrateLayers (CCA & RPCA), Pseudobulk DE, RPCA Reference Integration, Label Transfer, Chooser
set.seed(123L)
v02_genes <- c(paste0("Gene", sprintf("%02d", 1:55)), "MT-CO1", "MT-ND1", "CD3D", "MS4A1", "LYZ")
v02_cells <- paste0("C", sprintf("%03d", 1:60))
v02_mat <- matrix(stats::rpois(length(v02_genes) * length(v02_cells), lambda = 3),
                  nrow = length(v02_genes), ncol = length(v02_cells),
                  dimnames = list(v02_genes, v02_cells))
v02_mat[1:6, 1:30] <- v02_mat[1:6, 1:30] + 15L
v02_mat[7:12, 31:60] <- v02_mat[7:12, 31:60] + 15L
v02_mat[13:16, seq(2, 60, by = 2)] <- v02_mat[13:16, seq(2, 60, by = 2)] + 18L
v02_sample <- list(
    name = "V02 Multi-Batch Synthetic",
    counts = Matrix::Matrix(v02_mat, sparse = TRUE),
    wells = data.frame(
        well = v02_cells,
        barcode = v02_cells,
        sample = rep(c("S1", "S2", "S3", "S4", "S5", "S6"), each = 10L),
        batch = rep(c("B1", "B2"), times = 30L),
        condition = rep(c("Control", "Treated"), times = 30L),
        subject_id = rep(c("D1", "D2", "D3", "D4", "D5", "D6"), each = 10L),
        cell_type = rep(c("T_cell", "B_cell"), each = 30L),
        stringsAsFactors = FALSE
    )
)
v02_sample$wells$condition <- ifelse(v02_sample$wells$subject_id %in% c("D1", "D2", "D3"), "Control", "Treated")
v02_qc <- list(stage = "All", organ = "All", min_features = 5, max_features = Inf,
               min_counts = 5, max_counts = Inf, max_mito = 100)

sct_obj <- scRNAStudio::cluster_sample(
    v02_sample, v02_qc, dimensions = 5L, variable_features = 40L, resolution = 0.5,
    neighbors = 10L, pca_components = 8L, min_cells = 1L, normalization = "SCTransform"
)
stopifnot("SCT" %in% names(sct_obj@assays),
          identical(SeuratObject::Misc(sct_obj, "studio_clustering_meta")$normalization, "SCTransform"),
          "umap" %in% SeuratObject::Reductions(sct_obj))

int_cca_obj <- scRNAStudio::cluster_sample(
    v02_sample, v02_qc, dimensions = 5L, variable_features = 40L, resolution = 0.5,
    neighbors = 10L, pca_components = 8L, min_cells = 1L,
    batch_column = "batch", integration_method = "CCA"
)
int_rpca_obj <- scRNAStudio::cluster_sample(
    v02_sample, v02_qc, dimensions = 5L, variable_features = 40L, resolution = 0.5,
    neighbors = 10L, pca_components = 8L, min_cells = 1L,
    batch_column = "batch", integration_method = "RPCA"
)
stopifnot("integrated.dr" %in% SeuratObject::Reductions(int_cca_obj),
          "integrated.dr" %in% SeuratObject::Reductions(int_rpca_obj),
          identical(SeuratObject::Misc(int_rpca_obj, "studio_clustering_meta")$integration_method, "RPCA"))

# Verify SCTransform + multi-batch IntegrateLayers (RPCA) combined
sct_rpca_obj <- scRNAStudio::cluster_sample(
    v02_sample, v02_qc, dimensions = 5L, variable_features = 40L, resolution = 0.5,
    neighbors = 10L, pca_components = 8L, min_cells = 1L,
    normalization = "SCTransform", batch_column = "batch", integration_method = "RPCA"
)
stopifnot("SCT" %in% names(sct_rpca_obj@assays),
          "integrated.dr" %in% SeuratObject::Reductions(sct_rpca_obj),
          identical(SeuratObject::Misc(sct_rpca_obj, "studio_clustering_meta")$normalization, "SCTransform"),
          identical(SeuratObject::Misc(sct_rpca_obj, "studio_clustering_meta")$integration_method, "RPCA"))

pb_res <- scRNAStudio::pseudobulk_de(
    int_rpca_obj, condition_col = "condition", group_a = "Treated", group_b = "Control",
    replicate_col = "subject_id", min_cells_per_rep = 3L, test = "t"
)
pb_volc <- scRNAStudio::plot_pseudobulk_volcano(pb_res, fdr_cutoff = 0.05, lfc_cutoff = 0.5)
stopifnot(nrow(pb_res$table) > 10L, nrow(pb_res$replicates) == 6L,
          all(c("gene", "log2FC", "p_val", "p_val_adj") %in% names(pb_res$table)),
          inherits(pb_volc, "ggplot"))

# Verify pseudobulk_de handles numeric condition labels safely (no Seurat "g" prefix mismatch)
int_num_cond <- int_rpca_obj
int_num_cond$num_cond <- ifelse(int_num_cond$condition == "Treated", "1", "0")
pb_num <- scRNAStudio::pseudobulk_de(
    int_num_cond, condition_col = "num_cond", group_a = "1", group_b = "0",
    replicate_col = "subject_id", min_cells_per_rep = 3L, test = "wilcox"
)
stopifnot(nrow(pb_num$table) > 10L, nrow(pb_num$replicates) == 6L)

v02_ref <- v02_sample
v02_ref$name <- "V02 Reference"
rpca_ref_obj <- scRNAStudio::integrate_reference(
    v02_sample, v02_ref, project_qc = v02_qc, reference_qc = v02_qc,
    features = 40L, anchor_dimensions = 8L, dimensions = 5L,
    k_anchor = 5L, k_weight = 10L, neighbors = 10L, method = "rpca"
)
stopifnot(identical(SeuratObject::Misc(rpca_ref_obj, "studio_integration")$method, "RPCA"),
          "umap" %in% SeuratObject::Reductions(rpca_ref_obj))

lt_res <- scRNAStudio::transfer_reference_labels(
    v02_sample, v02_ref, ref_label_col = "cell_type",
    project_qc = v02_qc, reference_qc = v02_qc,
    features = 40L, dims = 8L, k_anchor = 5L, k_weight = 10L
)
stopifnot(nrow(lt_res$predictions) == ncol(v02_sample$counts),
          all(lt_res$predictions$predicted_label %in% c("T_cell", "B_cell")),
          mean(lt_res$predictions$predicted_label == v02_sample$wells$cell_type) >= 0.85,
          nrow(lt_res$summary) >= 2L)

pb_code <- r_code_script("pseudobulk", list(
    condition_col = "condition", group_a = "Treated", group_b = "Control",
    replicate_col = "subject_id", cluster_col = "", cluster_value = "",
    min_cells_per_rep = 3L, test = "t", fdr_cutoff = 0.05, lfc_cutoff = 0.5
))
lt_code <- r_code_script("label_transfer", list(
    ref_label_col = "cell_type", features = 40L, dims = 8L, k_anchor = 5L, k_weight = 10L, seed = 42L
))
stopifnot(grepl("pseudobulk_de", pb_code, fixed = TRUE),
          grepl("transfer_reference_labels", lt_code, fixed = TRUE))

chooser_clust <- reactiveVal(NULL)
testServer(analysis_chooser_server, args = list(project = reactiveVal(list(sample = v02_sample)),
                                                qc = reactiveVal(v02_qc), clustering = chooser_clust), {
    session$setInputs(search = "pseudobulk")
    session$flushReact()
    stopifnot(grepl("Needs clustering", output$workflows$html, fixed = TRUE))
    chooser_clust(list(object = int_rpca_obj, qc = v02_qc, settings = list()))
    session$flushReact()
    stopifnot(grepl("Ready", output$workflows$html, fixed = TRUE))
})

# Verify clustering_server Pseudobulk DE UI tab & Edit as R handoff
pb_edit_captured <- NULL
testServer(clustering_server, args = list(
    project = reactiveVal(list(sample = v02_sample, clustering = list(
        object = int_rpca_obj, qc = v02_qc, settings = list(dimensions = 5L)
    ))),
    qc = reactiveVal(v02_qc),
    population = reactiveVal(NULL),
    analysis_busy = reactiveVal(NULL),
    edit_code = function(workflow, settings) pb_edit_captured <<- list(workflow = workflow, settings = settings)
), {
    session$flushReact()
    session$setInputs(
        pb_condition_col = "condition", pb_group_a = "Treated", pb_group_b = "Control",
        pb_replicate_col = "subject_id", pb_cluster_value = "", pb_test = "t",
        pb_min_cells = 3L, pb_fdr = 0.05, pb_lfc = 0.5
    )
    session$setInputs(pb_run = 1)
    session$flushReact()
    stopifnot(!is.null(pseudobulk()), nrow(pseudobulk()$table) > 10L,
              inherits(pb_volcano_plot(), "ggplot"))
    session$setInputs(pb_edit_r = 1)
    session$flushReact()
    stopifnot(identical(pb_edit_captured$workflow, "pseudobulk"),
              identical(pb_edit_captured$settings$group_a, "Treated"))
})

# Verify reference_integration_server label transfer attach callback
attached_preds <- NULL
testServer(reference_integration_server, args = list(
    project = reactiveVal(list(sample = v02_sample, integration = list(
        reference = v02_ref, label_transfer = lt_res
    ))),
    qc = reactiveVal(v02_qc),
    population = reactiveVal(NULL),
    analysis_busy = reactiveVal(NULL),
    attach_labels = function(preds) attached_preds <<- preds
), {
    session$flushReact()
    stopifnot(!is.null(label_transfer()), inherits(transfer_plot_reactive(), "ggplot"))
    session$setInputs(attach_predicted_labels = 1)
    session$flushReact()
    stopifnot(is.data.frame(attached_preds),
              nrow(attached_preds) == ncol(v02_sample$counts),
              all(c("well", "predicted_label", "prediction_score") %in% names(attached_preds)))
})

# Verify v0.2 save/open project roundtrip preserves SCTransform+IntegrateLayers, label_transfer, and attached metadata
v02_attached <- scRNAStudio::set_count_metadata(
    v02_sample, "predicted_label", lt_res$predictions$well, lt_res$predictions$predicted_label
)
v02_rds <- tempfile(fileext = ".rds")
scRNAStudio::save_count_project(
    v02_rds, v02_attached, qc = v02_qc,
    clustering = list(object = sct_rpca_obj, qc = v02_qc, settings = list(normalization = "SCTransform")),
    integration = list(reference = v02_ref, label_transfer = lt_res)
)
v02_reopened <- scRNAStudio::open_count_project(v02_rds)
unlink(v02_rds)
stopifnot(
    "predicted_label" %in% names(v02_reopened$sample$wells),
    identical(SeuratObject::Misc(v02_reopened$clustering$object, "studio_clustering_meta")$normalization, "SCTransform"),
    identical(SeuratObject::Misc(v02_reopened$clustering$object, "studio_clustering_meta")$integration_method, "RPCA"),
    !is.null(v02_reopened$integration$label_transfer),
    nrow(v02_reopened$integration$label_transfer$predictions) == ncol(v02_sample$counts)
)

future::plan(future::sequential)
cat("Passed locked runtime, synthetic count import and metadata, gene and population counts, bubble plots, QC, clustering, markers, cell cycle, reference integration, project reopening, H5 and Shiny modules.\n")
