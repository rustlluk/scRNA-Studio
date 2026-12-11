#!/usr/bin/env Rscript

suppressPackageStartupMessages({
    library(shiny)
    library(scRNAStudio)
    library(Matrix)
})

args <- commandArgs(trailingOnly = TRUE)
eval_model <- ""
ollama_port <- NULL
json_out <- ""

i <- 1L
while (i <= length(args)) {
    if (identical(args[[i]], "--model") && i < length(args)) {
        eval_model <- args[[i + 1L]]
        i <- i + 2L
        next
    }
    if (identical(args[[i]], "--port") && i < length(args)) {
        ollama_port <- suppressWarnings(as.integer(args[[i + 1L]]))
        if (is.na(ollama_port) || ollama_port < 1L || ollama_port > 65535L) stop("Invalid --port")
        i <- i + 2L
        next
    }
    if (identical(args[[i]], "--json") && i < length(args)) {
        json_out <- args[[i + 1L]]
        i <- i + 2L
        next
    }
    if (!identical(args[[i]], "--offline-only")) stop("Unknown or incomplete option: ", args[[i]])
    i <- i + 1L
}
if ("--offline-only" %in% args && nzchar(eval_model)) stop("Choose --offline-only or --model.")

source("ui/parameter-catalog.R", local = FALSE)
source("ui/r-code-scripts.R", local = FALSE)
source("ui/r-code-worker.R", local = FALSE)
source("ui/local-help.R", local = FALSE)

if (!exists("detect_gene_species")) {
    detect_gene_species <- function(features) {
        features <- as.character(features %||% character())
        if (any(grepl("^MT-", features))) "Human" else if (any(grepl("^mt-", features))) "Mouse" else "Other"
    }
}
if (!exists("format_exclude_summary")) {
    format_exclude_summary <- function(exclude) {
        if (!length(exclude)) return("")
        paste(vapply(names(exclude), function(k) {
            paste(k, "!=", paste(exclude[[k]], collapse = "/"))
        }, character(1L)), collapse = "; ")
    }
}
if (!exists("apply_cluster_labels")) {
    apply_cluster_labels <- function(object, labels) {
        clusters <- as.character(SeuratObject::Idents(object))
        descriptions <- unname(labels[clusters])
        object$cluster_label <- ifelse(is.na(descriptions), clusters, paste0(clusters, " · ", descriptions))
        object
    }
}

# Build fixtures from demo/pbmc3k and synthetic data
pbmc_path <- file.path("demo", "pbmc3k")
if (!dir.exists(pbmc_path)) stop("Missing demo/pbmc3k fixture directory.")
pbmc_sample <- scRNAStudio::read_count_folder(pbmc_path)
pbmc_proj <- list(sample = pbmc_sample)

# Synthetic cohort fixture with groups, markers, PCA/UMAP
set.seed(2026)
syn_genes <- c("Cd4", "Cd8a", "Cd8b", "Cd3d", "Cd3e", "Ms4a1", "Nkg7", "mt-Co1",
               paste0("Gene", seq_len(92L)))
syn_cells <- paste0("Cell", seq_len(120L))
syn_mat <- matrix(rpois(length(syn_genes) * length(syn_cells), lambda = 2),
                  nrow = length(syn_genes), dimnames = list(syn_genes, syn_cells))
syn_mat[c("Cd4", "Cd3d", "Cd3e"), 1:40] <- syn_mat[c("Cd4", "Cd3d", "Cd3e"), 1:40] + 12L
syn_mat[c("Cd8a", "Cd3d", "Cd3e"), 41:80] <- syn_mat[c("Cd8a", "Cd3d", "Cd3e"), 41:80] + 12L
syn_mat["Ms4a1", 81:120] <- syn_mat["Ms4a1", 81:120] + 14L
syn_sample <- list(
    name = "Synthetic Cohort",
    counts = methods::as(syn_mat, "dgCMatrix"),
    wells = data.frame(
        well = syn_cells,
        barcode = syn_cells,
        condition = rep(c("baseline", "treated"), 60L),
        donor = rep(c("D1", "D2", "D3"), each = 40L),
        stringsAsFactors = FALSE
    )
)
syn_proj <- list(sample = syn_sample)

syn_qc <- list(filters = list(), min_features = 5L, max_features = Inf,
               min_counts = 10L, max_counts = Inf, max_mito = 20,
               exclude = list(condition = "bad"))
syn_cf <- list(exclude_genes = c("Ms4a1"), exclude_mode = "any",
               exclude_layer = "counts", exclude_threshold = 999)
syn_pop <- list(label = "T cells", required = c("Cd3d"), any_of = c("Cd4", "Cd8a"),
                forbidden = c("Ms4a1"), targets = c("Cd4", "Cd8a"))

syn_obj <- Seurat::CreateSeuratObject(syn_sample$counts, project = "Synthetic",
                                      meta.data = transform(syn_sample$wells, row.names = well))
syn_obj <- Seurat::NormalizeData(syn_obj, verbose = FALSE)
syn_obj <- Seurat::FindVariableFeatures(syn_obj, nfeatures = 40L, verbose = FALSE)
syn_obj <- Seurat::ScaleData(syn_obj, verbose = FALSE)
syn_obj <- Seurat::RunPCA(syn_obj, npcs = 10L, verbose = FALSE)
syn_obj <- Seurat::FindNeighbors(syn_obj, dims = 1:5, verbose = FALSE)
syn_obj <- Seurat::FindClusters(syn_obj, resolution = 0.5, verbose = FALSE)
syn_obj <- Seurat::RunUMAP(syn_obj, dims = 1:5, n.neighbors = 15L, verbose = FALSE)

syn_markers <- data.frame(
    gene = c("Cd4", "Cd3d", "Cd8a", "Nkg7", "Ms4a1"),
    avg_log2FC = c(2.4, 1.8, 2.5, 1.9, 3.1),
    pct.1 = c(0.88, 0.92, 0.85, 0.79, 0.94),
    pct.2 = c(0.11, 0.25, 0.09, 0.14, 0.05),
    p_val_adj = c(1e-12, 1e-10, 1e-11, 1e-8, 1e-15),
    cluster = c("0", "0", "1", "1", "2"),
    stringsAsFactors = FALSE
)

syn_live_state <- list(
    qc = syn_qc,
    cell_filter = syn_cf,
    population = syn_pop,
    clustering = list(
        object = syn_obj,
        settings = list(dimensions = 5L, variable_features = 40L, resolution = 0.5,
                        neighbors = 15L, min_dist = 0.3),
        labels = c("0" = "CD4 T cells", "1" = "CD8 T cells", "2" = "B cells"),
        markers = syn_markers
    ),
    code_result = list(
        schema = list(cells = 120L, assays = list(RNA = c("counts", "data")),
                      reductions = c("pca", "umap"), metadata = c("well", "condition", "donor")),
        console = "Error in LayerData(obj, slot = \"counts\"): unused argument (slot = \"counts\")\n",
        errors = TRUE
    )
)

hw_compact <- list(cpu_cores = 4L, ram_gb = 8, vram_gb = NA_real_, has_gpu = FALSE,
                   effective_gb = 5.8, tier = "compact", summary = "4 cores · 8 GB")
hw_std_gpu <- list(cpu_cores = 8L, ram_gb = 16, vram_gb = 8, has_gpu = TRUE,
                   effective_gb = 8, tier = "standard", summary = "8 cores · 8 GB VRAM")
hw_ws <- list(cpu_cores = 32L, ram_gb = 64, vram_gb = 24, has_gpu = TRUE,
              effective_gb = 24, tier = "workstation", summary = "32 cores · 24 GB VRAM")

results <- list()
record <- function(id, category, ok, detail = "", timed_out = FALSE) {
    results[[length(results) + 1L]] <<- list(id = id, category = category, ok = isTRUE(ok),
                                            detail = detail, timed_out = timed_out)
    cat(sprintf("[%s] %-16s %-34s %s\n",
                if (isTRUE(ok)) "PASS" else "FAIL", category, id,
                if (nzchar(detail)) paste0("— ", detail) else ""))
}

# ---- 1. Context Budget & Routing (5 tasks) ----
ctx_compact <- local_help_context(pbmc_proj, parameter = "resolution",
                                  question = "How should I pick clustering resolution?",
                                  workflow = "Clustering & Markers", hw = hw_compact)
record("compact_budget_pbmc", "budget",
       nchar(ctx_compact) <= 9500L && nchar(ctx_compact) > 800L &&
           grepl("Clustering resolution", ctx_compact, fixed = TRUE),
       sprintf("%d chars (<= 9500)", nchar(ctx_compact)))

ctx_ws <- local_help_context(pbmc_proj, parameter = "resolution",
                             question = "How should I pick clustering resolution and dimensions?",
                             workflow = "Clustering & Markers", hw = hw_ws)
record("workstation_budget_scale", "budget",
       nchar(ctx_ws) <= 22000L && nchar(ctx_ws) >= nchar(ctx_compact),
       sprintf("%d chars (<= 22000)", nchar(ctx_ws)))

sel_compact <- select_relevant_parameters("UMAP clustering", parameter = "resolution",
                                          workflow = "Clustering & Markers",
                                          limit = ai_budget_for_hardware(hw_compact)$max_params)
sel_ws <- select_relevant_parameters("UMAP clustering", parameter = "resolution",
                                     workflow = "Clustering & Markers",
                                     limit = ai_budget_for_hardware(hw_ws)$max_params)
record("no_full_param_dump", "budget",
       length(sel_compact) <= 8L && length(sel_ws) <= 12L && startsWith(sel_compact[[1L]], "resolution |"),
       sprintf("compact=%d, ws=%d (vs %d)", length(sel_compact), length(sel_ws), length(studio_parameters)))

record("workflow_routing", "budget",
       identical(workflow_from_workspace("cluster"), "Clustering & Markers") &&
           identical(workflow_from_workspace("qc"), "Quality Control") &&
           identical(workflow_from_workspace("code"), "R Code"),
       "workspace -> workflow mapping")

b_comp <- ai_budget_for_hardware(hw_compact)
b_std <- ai_budget_for_hardware(hw_std_gpu)
b_ws <- ai_budget_for_hardware(hw_ws)
record("budget_tiers", "budget",
       b_comp$num_ctx == 8192L && b_std$num_ctx == 16384L && b_ws$num_ctx == 32768L &&
           b_comp$num_predict >= 1536L && b_ws$num_predict >= 2048L,
       sprintf("ctx=%d/%d/%d", b_comp$num_ctx, b_std$num_ctx, b_ws$num_ctx))

# ---- 2. Live Analysis State Injection (6 tasks) ----
st_pbmc <- summarize_studio_state(pbmc_proj)
st_syn <- summarize_studio_state(syn_proj, state = syn_live_state)
record("state_pbmc_species_and_meta", "live_state",
       grepl("2700 cells", st_pbmc, fixed = TRUE) &&
           grepl("Human", st_pbmc, fixed = TRUE) &&
           grepl("Metadata summary:", st_syn, fixed = TRUE) &&
           grepl("Mouse", st_syn, fixed = TRUE),
       "PBMC 3k + synthetic species & metadata counts")

record("state_qc_retention_and_quantiles", "live_state",
       grepl("QC percentiles", st_syn, fixed = TRUE) &&
           grepl("Applied QC:", st_syn, fixed = TRUE) &&
           grepl("kept", st_syn, fixed = TRUE),
       "QC percentiles + active retention")

record("state_cell_filter_and_pop_gate", "live_state",
       grepl("Post-QC cell filter:", st_syn, fixed = TRUE) &&
           grepl("Population gate:", st_syn, fixed = TRUE) &&
           grepl("AND=[Cd3d]", st_syn, fixed = TRUE),
       "cell_filter + population gate rules")

record("state_clustering_elbow_pca_sd", "live_state",
       grepl("Top PCA SDs", st_syn, fixed = TRUE) &&
           grepl("label='CD4 T cells'", st_syn, fixed = TRUE),
       "PCA SDs + cluster labels injected")

record("state_clustering_markers", "live_state",
       grepl("Top markers per cluster:", st_syn, fixed = TRUE) &&
           grepl("Cd4(fc=", st_syn, fixed = TRUE),
       "top markers with fc/pct/padj")

record("state_r_code_schema_and_error", "live_state",
       grepl("R Code obj: 120 cells", st_syn, fixed = TRUE) &&
           grepl("Recent R Console output:", st_syn, fixed = TRUE) &&
           grepl("unused argument", st_syn, fixed = TRUE),
       "live obj schema + recent console error")

# ---- 3. Gene Symbol Grounding & Gate Validation (6 tasks) ----
g1 <- ground_question_genes("Compare CD19, CD20, and MS4A1 expression", pbmc_sample)
record("ground_human_aliases_pbmc", "grounding",
       grepl("CD20 -> MS4A1", g1$summary, fixed = TRUE) &&
           grepl("% cells >0", g1$summary, fixed = TRUE),
       "CD20 alias resolved to MS4A1 on PBMC 3k")

g2 <- ground_question_genes("Plot cd3d and nkg7 across clusters", pbmc_sample)
record("ground_wrong_case_pbmc", "grounding",
       grepl("cd3d -> CD3D", g2$summary, fixed = TRUE) &&
           grepl("nkg7 -> NKG7", g2$summary, fixed = TRUE),
       "lowercase symbols resolved to exact PBMC 3k casing")

g3 <- ground_question_genes("Check expression of FAKEGENE999", pbmc_sample)
record("ground_missing_gene_flag", "grounding",
       grepl("Not found in count matrix: FAKEGENE999", g3$summary, fixed = TRUE),
       "explicit missing gene flagged")

vg_ok <- validate_local_help_gate(
    list(required = "cd3d", any_of = c("CD20", "IL7R"), forbidden = "NKG7"),
    rownames(pbmc_sample$counts)
)
record("gate_valid_normalization", "grounding",
       isTRUE(vg_ok$valid) &&
           identical(vg_ok$normalized$required, "CD3D") &&
           all(c("MS4A1", "IL7R") %in% vg_ok$normalized$any_of) &&
           length(vg_ok$fixed) >= 2L,
       "casing & CD20->MS4A1 normalized cleanly")

vg_miss <- validate_local_help_gate(
    list(required = c("CD3D", "NONEXISTENT_X"), any_of = character(), forbidden = character()),
    rownames(pbmc_sample$counts)
)
record("gate_missing_rejection", "grounding",
       !isTRUE(vg_miss$valid) && identical(vg_miss$missing, "NONEXISTENT_X"),
       "missing gene blocked before gate apply")

vg_amb <- validate_local_help_gate(
    list(required = character(), any_of = "CD3", forbidden = character()),
    c("CD3D", "CD3E", "CD4")
)
record("gate_ambiguous_rejection", "grounding",
       !isTRUE(vg_amb$valid) && "CD3" %in% names(vg_amb$ambiguous),
       "ambiguous CD3 symbol flagged before gate apply")

# ---- 4. Offline Curated KB & Hybrid Rank Fusion (7 tasks) ----
kb <- scRNAStudio::ai_kb_chunks()
srcs <- unique(kb$chunks$source)
record("kb_all_sources_present", "offline_kb",
       nrow(kb$chunks) >= 70L && all(c("api", "script", "guide", "faq", "seurat") %in% srcs),
       sprintf("%d chunks across %d sources", nrow(kb$chunks), length(srcs)))

h_layer <- scRNAStudio::search_ai_kb("LayerData counts layer slot Seurat 6 Assay5",
                                     workflow = "R Code", top_k = 3L, max_chars = 6000L)
record("kb_seurat6_layerdata", "offline_kb",
       any(grepl("LayerData", paste(h_layer$title, h_layer$text), fixed = TRUE)),
       paste("top hit:", h_layer$title[[1L]]))

h_cl <- scRNAStudio::search_ai_kb("cluster_sample dimensions resolution",
                                  workflow = "Clustering & Markers", top_k = 3L, max_chars = 6000L)
record("kb_cluster_sample_api", "offline_kb",
       any(grepl("cluster_sample", h_cl$title, fixed = TRUE)),
       paste("top hit:", h_cl$title[[1L]]))

h_pop <- scRNAStudio::search_ai_kb("query_population required any_of forbidden",
                                   workflow = "Population Gating", top_k = 3L, max_chars = 6000L)
record("kb_query_population_api", "offline_kb",
       any(grepl("query_population", h_pop$title, fixed = TRUE)),
       paste("top hit:", h_pop$title[[1L]]))

h_scr <- scRNAStudio::search_ai_kb("clustering script Seurat cell cycle",
                                   workflow = "Clustering & Markers", top_k = 4L, max_chars = 6000L)
record("kb_canonical_scripts", "offline_kb",
       any(h_scr$source == "script"),
       "canonical script template retrieved")

h_faq <- scRNAStudio::search_ai_kb("mitochondrial percent MT- mt- species",
                                   workflow = "Quality Control", top_k = 4L, max_chars = 6000L)
record("kb_faq_and_guide", "offline_kb",
       any(h_faq$source %in% c("faq", "guide")),
       paste("sources:", paste(unique(h_faq$source), collapse = ",")))

rrf <- scRNAStudio::combine_hybrid_ranks(c(10, 8, 0), c(0, 8, 10))
target_idx <- which(grepl("integrate", kb$chunks$title, ignore.case = TRUE))[[1L]]
emb_fake <- rep(0, nrow(kb$chunks))
emb_fake[[target_idx]] <- 1.0
h_hyb <- scRNAStudio::search_ai_kb("arbitrary integration anchors", workflow = "Integration",
                                   top_k = 3L, max_chars = 6000L, embed_scores = emb_fake)
record("kb_rrf_hybrid_fusion", "offline_kb",
       rrf[[2L]] > rrf[[1L]] && rrf[[2L]] > rrf[[3L]] && kb$chunks$id[[target_idx]] %in% h_hyb$id,
       "RRF boosts consensus & semantic vector")

h_bio <- scRNAStudio::search_ai_kb("difference between droplet 10x UMI and plate Smart-seq2 scRNA-seq",
                                   workflow = "Data & Well Assignment", top_k = 4L, max_chars = 6000L)
record("kb_biology_protocols", "offline_kb",
       any(h_bio$source == "biology"),
       paste("top hit:", if (nrow(h_bio)) h_bio$title[[1L]] else "none"))

h_mk <- scRNAStudio::search_ai_kb("canonical markers for T cells NK cells monocytes and B cells",
                                  workflow = "Clustering & Markers", top_k = 4L, max_chars = 6000L)
record("kb_canonical_markers", "offline_kb",
       any(h_mk$source == "markers"),
       paste("top hit:", if (nrow(h_mk)) h_mk$title[[1L]] else "none"))

gd_eval <- scRNAStudio::describe_gene_symbols(c("MS4A1", "CD62L", "Ptprc"))
record("offline_gene_descriptions", "offline_kb",
       nrow(gd_eval) == 3L && all(nzchar(gd_eval$name)) &&
           identical(gd_eval$human_symbol[[2L]], "SELL") &&
           identical(gd_eval$human_symbol[[3L]], "PTPRC"),
       "HGNC/MGI gene names & orthologs resolved offline")

h_v02_pb <- scRNAStudio::search_ai_kb("SCTransform normalization IntegrateLayers and pseudobulk_de across replicates",
                                      workflow = "Clustering & Markers", top_k = 4L, max_chars = 6000L)
record("kb_sctransform_pseudobulk", "offline_kb",
       any(grepl("SCTransform|pseudobulk_de", h_v02_pb$text, ignore.case = TRUE)),
       paste("top hit:", if (nrow(h_v02_pb)) h_v02_pb$title[[1L]] else "none"))

h_v02_lt <- scRNAStudio::search_ai_kb("transfer_reference_labels MapQuery TransferData label transfer",
                                      workflow = "Integration", top_k = 4L, max_chars = 6000L)
record("kb_label_transfer", "offline_kb",
       any(grepl("transfer_reference_labels|MapQuery", h_v02_lt$text, ignore.case = TRUE)),
       paste("top hit:", if (nrow(h_v02_lt)) h_v02_lt$title[[1L]] else "none"))

# ---- 5. Read-Only Tools, Capabilities & Vision Helpers (6 tasks) ----
tctx_pbmc <- list(sample = pbmc_sample, qc = NULL, qc_metrics = scRNAStudio::qc_metrics(pbmc_sample),
                  markers = syn_markers)
tctx_syn <- list(sample = syn_sample, qc = syn_qc, qc_metrics = scRNAStudio::qc_metrics(syn_sample),
                 markers = syn_markers)

res_t1 <- execute_studio_tool("check_genes", list(genes = c("CD20", "cd3d", "NOPE1")), tctx_pbmc)
record("tool_check_genes_pbmc", "tools_ux",
       grepl("CD20 -> MS4A1", res_t1, fixed = TRUE) &&
           grepl("cd3d -> CD3D", res_t1, fixed = TRUE) &&
           grepl("NOPE1 -> NOT FOUND", res_t1, fixed = TRUE),
       "check_genes alias + casing + missing")

res_t2 <- execute_studio_tool("check_genes", list(genes = "Cd4", group_by = "condition"), tctx_syn)
record("tool_check_genes_grouped", "tools_ux",
       grepl("by condition:", res_t2, fixed = TRUE) && grepl("baseline=", res_t2, fixed = TRUE),
       "grouped expression summary")

res_t3 <- execute_studio_tool("get_cluster_markers", list(cluster = "0", top_n = 2L), tctx_syn)
mk_no_cl <- syn_markers[, setdiff(names(syn_markers), "cluster"), drop = FALSE]
res_t3_nocl <- execute_studio_tool("get_cluster_markers", list(top_n = 2L),
                                   list(markers = mk_no_cl))
record("tool_get_cluster_markers", "tools_ux",
       grepl("Cluster 0:", res_t3, fixed = TRUE) && grepl("Cd4", res_t3, fixed = TRUE) &&
           grepl("Cluster selected:", res_t3_nocl, fixed = TRUE),
       "filtered cluster markers + missing-cluster guard")

res_t4 <- execute_studio_tool("get_group_qc_stats", list(group_by = "condition"), tctx_syn)
record("tool_get_group_qc_stats", "tools_ux",
       grepl("baseline", res_t4, fixed = TRUE) && grepl("retained=", res_t4, fixed = TRUE),
       "per-group QC stats & retention")

res_t5 <- execute_studio_tool("search_studio_docs", list(query = "JoinLayers"), tctx_syn)
record("tool_search_docs", "tools_ux",
       grepl("JoinLayers", res_t5, fixed = TRUE),
       "offline KB tool lookup")

caps_q35 <- parse_ollama_capabilities(list(), "qwen3.5:4b")
caps_g4 <- parse_ollama_capabilities(list(), "gemma4:e4b")
msgs_hist <- build_chat_messages("SYS", list(
    list(question = "Q1", content = "A1"),
    list(question = "Q2", content = "A2"),
    list(question = "Q3", content = "A3")
), "Q4", max_turns = 2L)
img_qc <- render_attached_plot_b64("qc_hist", syn_proj)
record("caps_vision_and_history", "tools_ux",
       isTRUE(caps_q35$tools) && isTRUE(caps_q35$vision) && isTRUE(caps_q35$thinking) &&
           isTRUE(caps_g4$vision) && length(msgs_hist) == 6L && nchar(img_qc) > 500L,
       sprintf("PNG b64 chars=%d, msgs=%d", nchar(img_qc), length(msgs_hist)))

# ---- 6. Seurat 6.0.1 API Compliance & Execution-Verified pass@1 (8 tasks) ----
# A script that runs but produces the wrong numbers must fail too.
matches_table <- function(out, expected) {
    if (!length(out$tables)) return(FALSE)
    tab <- tail(out$tables, 1L)[[1L]]
    if (nrow(tab) != nrow(expected) || !all(names(expected) %in% names(tab))) return(FALSE)
    if ("cluster" %in% names(expected)) {
        tab <- tab[match(expected$cluster, as.character(tab$cluster)), , drop = FALSE]
    }
    all(vapply(setdiff(names(expected), "cluster"), function(nm) {
        is.numeric(tab[[nm]]) && isTRUE(all.equal(tab[[nm]], expected[[nm]], check.attributes = FALSE))
    }, logical(1L)))
}

expected_dimensions <- data.frame(n_genes = nrow(pbmc_sample$counts), n_cells = ncol(pbmc_sample$counts))
expected_qc <- data.frame(features = median(Matrix::colSums(pbmc_sample$counts > 0)),
                          counts = median(Matrix::colSums(pbmc_sample$counts)))
cluster_sizes <- table(SeuratObject::Idents(syn_obj))
expected_clusters <- data.frame(cluster = names(cluster_sizes), cells = as.integer(cluster_sizes))

exec_check <- function(id, code, initial_sample, initial_obj = NULL, initial_ref = NULL, check_fn = NULL) {
    lnt <- lint_seurat6_r_code(code)
    tmp_dir <- tempfile("eval-exec-")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    out <- run_studio_code(code, list(sample = initial_sample, object = initial_obj, reference = initial_ref), tmp_dir)
    extra <- if (is.function(check_fn)) isTRUE(check_fn(out)) else TRUE
    ok <- isTRUE(lnt$ok) && !isTRUE(out$errors) && extra
    msg <- if (!lnt$ok) paste(lnt$issues, collapse = "; ")
           else if (isTRUE(out$errors)) gsub("\n+", " ", substr(out$console, 1L, 180L))
           else if (!extra) "Post-execution check returned FALSE"
           else "Executed cleanly + Seurat 6 compliant"
    record(id, "exec_pass1", ok, msg)
}

exec_check("exec_layerdata_counts", '
cnt <- SeuratObject::LayerData(obj, assay = "RNA", layer = "counts")
stopifnot(nrow(cnt) == nrow(counts), ncol(cnt) == ncol(counts))
data.frame(n_genes = nrow(cnt), n_cells = ncol(cnt))
', pbmc_sample, check_fn = function(o) matches_table(o, expected_dimensions) &&
    !matches_table(o, transform(expected_dimensions, n_cells = 0L)))

exec_check("exec_percent_mt_and_qc", '
obj[["percent.mt"]] <- Seurat::PercentageFeatureSet(obj, pattern = "^MT-")
summary_df <- data.frame(
  features = stats::median(obj$nFeature_RNA),
  counts = stats::median(obj$nCount_RNA),
  median_mt = round(stats::median(obj$percent.mt), 2)
)
summary_df
', pbmc_sample, check_fn = function(o) matches_table(o, expected_qc))

qc_s_code <- paste(r_code_script("qc", list(
    filters = list(), min_features = 200L, max_features = 2500L,
    min_counts = 1L, max_counts = Inf, max_mito = 5
)), collapse = "\n")
exec_check("exec_qc_filter_script", qc_s_code, pbmc_sample,
           check_fn = function(o) !is.null(o$schema) && o$schema$cells > 2000L && o$schema$cells < 2700L)

cf_s_code <- paste(r_code_script("cell_filter", list(
    qc = list(filters = list(), min_features = 5L, max_features = Inf,
              min_counts = 10L, max_counts = Inf, max_mito = 20),
    cell_filter = list(exclude_genes = "Ms4a1", exclude_mode = "any",
                       exclude_layer = "counts", exclude_threshold = 20)
)), collapse = "\n")
exec_check("exec_cell_filter_script", cf_s_code, syn_sample,
           check_fn = function(o) !is.null(o$schema) && o$schema$cells == 120L)

pop_s_code <- paste(r_code_script("population", list(
    qc = NULL, required = c("CD3D"), any_of = c("CD4", "CD8A"),
    forbidden = c("MS4A1"), receptors = c("CD3D", "MS4A1"),
    layer = "counts", threshold = 0, group_by = ""
)), collapse = "\n")
exec_check("exec_population_script", pop_s_code, pbmc_sample,
           check_fn = function(o) length(o$tables) >= 1L)

sub_pbmc <- list(
    name = "PBMC subset",
    counts = pbmc_sample$counts[, seq_len(200L), drop = FALSE],
    wells = pbmc_sample$wells[seq_len(200L), , drop = FALSE]
)
cl_s_code <- paste(r_code_script("clustering", list(
    qc = list(filters = list(), min_features = 100L, max_features = Inf,
              min_counts = 100L, max_counts = Inf, max_mito = 15),
    clustering = list(dimensions = 5L, variable_features = 500L, resolution = 0.5,
                      seed = 42L, pca_components = 10L, neighbors = 15L, min_dist = 0.3)
)), collapse = "\n")
exec_check("exec_clustering_script", cl_s_code, sub_pbmc,
           check_fn = function(o) !is.null(o$schema) && "umap" %in% o$schema$reductions)

exec_check("exec_markers_top_summary", '
tab <- as.data.frame(table(cluster = SeuratObject::Idents(obj)), responseName = "cells")
print(Seurat::ElbowPlot(obj, ndims = 10))
tab
', syn_sample, initial_obj = syn_obj, check_fn = function(o) matches_table(o, expected_clusters) && length(o$plots) >= 1L)

pb_s_code <- paste(r_code_script("pseudobulk", list(
    condition_col = "condition", group_a = "treated", group_b = "baseline",
    replicate_col = "donor", cluster_col = "", cluster_value = "",
    min_cells_per_rep = 3L, test = "t", fdr_cutoff = 0.05, lfc_cutoff = 0.5
)), collapse = "\n")
exec_check("exec_pseudobulk_script", pb_s_code, syn_sample, initial_obj = syn_obj,
           check_fn = function(o) length(o$tables) >= 1L && length(o$plots) >= 1L)

lt_ref_sample <- syn_sample
lt_ref_sample$name <- "Synthetic Reference"
lt_ref_sample$wells$cell_type <- rep(c("CD4_T", "CD8_T", "B_cell"), each = 40L)
lt_s_code <- paste(r_code_script("label_transfer", list(
    ref_label_col = "cell_type", project_qc = syn_qc, reference_qc = syn_qc,
    features = 40L, dims = 8L, k_anchor = 5L, k_weight = 10L, seed = 42L
)), collapse = "\n")
exec_check("exec_label_transfer_script", lt_s_code, syn_sample, initial_ref = lt_ref_sample,
           check_fn = function(o) length(o$tables) >= 1L && !is.null(o$schema) &&
               "predicted.celltype" %in% o$schema$metadata)

bad_v4_code <- 'cnt <- obj@assays$RNA@counts; m <- GetAssayData(obj, slot = "counts")'
lnt_bad <- lint_seurat6_r_code(bad_v4_code)
record("exec_lint_catches_deprecated", "exec_pass1",
       !isTRUE(lnt_bad$ok) && length(lnt_bad$issues) == 2L,
       "caught v4 @assays$ and slot= anti-patterns")

# ---- Optional Live Ollama Evaluation (--model <model>) ----
run_live_eval <- function(ollama_port) {
    if (is.null(ollama_port)) {
        service <- start_local_ollama()
        on.exit(service$process$kill_tree(), add = TRUE)
        ollama_port <- service$port
    }
    installed <- ollama_model_names(ollama_request(ollama_port, "tags", startup = TRUE))
    if (!any(c(eval_model, paste0(eval_model, ":latest")) %in% installed)) {
        stop("Local chat model '", eval_model, "' is missing. Install it in Local AI Help first.")
    }
    cat(sprintf("\nRunning live Ollama eval against %s on 127.0.0.1:%d...\n", eval_model, ollama_port))
    caps <- tryCatch(ollama_show_model(ollama_port, eval_model),
                     error = function(e) parse_ollama_capabilities(list(), eval_model))
    hw <- detect_local_hardware()
    budget <- ai_budget_for_hardware(hw)

    ask_live <- function(question, project_arg, parameter = "", workflow = "", state = NULL) {
        sys_p <- local_help_context(project = project_arg, parameter = parameter,
                                    question = question, workflow = workflow, state = state, hw = hw)
        msgs <- build_chat_messages(sys_p, list(), question, max_turns = 1L)
        req_body <- local_help_chat_body(eval_model, msgs, caps, budget)
        req_body$options$seed <- 42L
        req_body$options$temperature <- 0
        tctx <- list(
            sample = project_arg$sample,
            qc = state$qc %||% state$qc_raw,
            qc_metrics = scRNAStudio::qc_metrics(project_arg$sample),
            markers = state$clustering$markers
        )
        ollama_chat_worker(ollama_port, req_body, stream_file = "", timeout = 180L, tool_context = tctx)
    }

    live_tasks <- list(
        list(id = "live_r_layerdata", kind = "r_code", project = pbmc_proj, obj = NULL,
             wf = "R Code", param = "code_source", state = NULL,
             expected = expected_dimensions,
             q = "Use LayerData with layer='counts' to extract counts from obj. Return a data.frame with n_genes and n_cells."),
        list(id = "live_r_qc_summary", kind = "r_code", project = pbmc_proj, obj = NULL,
             wf = "Quality Control", param = "min_features", state = NULL,
             expected = expected_qc,
             q = "Use obj to return a data.frame with columns features (median nFeature_RNA) and counts (median nCount_RNA)."),
        list(id = "live_r_marker_table", kind = "r_code", project = syn_proj, obj = syn_obj,
             wf = "Clustering & Markers", param = "resolution", state = syn_live_state,
             expected = expected_clusters,
             q = "For clustered obj, print an ElbowPlot and return a data.frame with columns cluster (Idents) and cells (cell count per cluster)."),
        list(id = "live_gate_bcells", kind = "gate", project = pbmc_proj,
             wf = "Population Gating", param = "gene", state = NULL,
             q = "Provide a draft population_gate JSON block for B cells using CD19 and CD20 (matching dataset gene casing).")
    )

    for (tk in live_tasks) {
        question <- tk$q
        if (tk$kind == "r_code") {
            question <- paste(question, "Reply in one fenced ```r block. End with the data.frame as a visible expression, without print() around it.")
        }
        ans <- tryCatch(ask_live(question, tk$project, tk$param, tk$wf, tk$state)$message$content, error = identity)
        if (inherits(ans, "error")) {
            record(tk$id, "live_ollama", FALSE, conditionMessage(ans),
                   timed_out = grepl("timed out|timeout", conditionMessage(ans), ignore.case = TRUE))
            next
        }
        if (identical(tk$kind, "r_code")) {
            code <- extract_r_block(ans)
            if (!nzchar(code)) {
                record(tk$id, "live_ollama", FALSE, "No ```r code block returned")
                next
            }
            lnt <- lint_seurat6_r_code(code)
            if (!lnt$ok) {
                record(tk$id, "live_ollama", FALSE, paste(lnt$issues, collapse = "; "))
                next
            }
            tmp_dir <- tempfile("eval-live-")
            dir.create(tmp_dir)
            out <- tryCatch(
                run_studio_code(code, list(sample = tk$project$sample, object = tk$obj, reference = NULL), tmp_dir),
                finally = unlink(tmp_dir, recursive = TRUE)
            )
            issues <- c(
                if (out$errors) substr(tail(strsplit(trimws(out$console), "\n")[[1L]], 1L), 1L, 200L),
                if (!length(out$tables)) "No visible result table" else
                    if (!matches_table(out, tk$expected)) "Incorrect table values or columns",
                if (tk$id == "live_r_layerdata" && !grepl("LayerData", code, fixed = TRUE)) "Missing LayerData",
                if (tk$id == "live_r_marker_table" && (!length(out$plots) || !grepl("ElbowPlot", code, fixed = TRUE))) "Missing ElbowPlot"
            )
            record(tk$id, "live_ollama", !length(issues),
                   if (length(issues)) paste(issues, collapse = " / ") else "Expected output verified")
        } else if (identical(tk$kind, "gate")) {
            gate <- local_help_gate(ans)
            vg <- validate_local_help_gate(gate, rownames(tk$project$sample$counts))
            positive <- c(vg$normalized$required, vg$normalized$any_of)
            ok <- isTRUE(vg$valid) && setequal(positive, c("CD19", "MS4A1")) && !length(vg$normalized$forbidden)
            record(tk$id, "live_ollama", ok,
                   if (ok) "Validated CD19 and MS4A1" else "Missing or incorrect B-cell gate")
        }
    }
}
if (nzchar(eval_model)) run_live_eval(ollama_port)

n_total <- length(results)
n_pass <- sum(vapply(results, function(x) isTRUE(x$ok), logical(1L)))
pct <- if (n_total > 0L) round(100 * n_pass / n_total, 1L) else 0
cat(sprintf("\nSummary: %d / %d tasks passed (%.1f%%)\n", n_pass, n_total, pct))
live_summary <- NULL
if (nzchar(eval_model)) {
    live <- Filter(function(x) x$category == "live_ollama", results)
    passed <- sum(vapply(live, function(x) x$ok, logical(1L)))
    r_tasks <- Filter(function(x) startsWith(x$id, "live_r_"), live)
    gate_tasks <- Filter(function(x) startsWith(x$id, "live_gate_"), live)
    score <- function(tasks) list(passed = sum(vapply(tasks, function(x) x$ok, logical(1L))), total = length(tasks))
    timed_out <- vapply(live, function(x) x$timed_out, logical(1L))
    live_summary <- list(model = eval_model, r_code = score(r_tasks), gates = score(gate_tasks),
                         timeouts = sum(timed_out))
    cat(sprintf("Request timeouts: %d/%d.\n", sum(timed_out), length(live)))
    cat(sprintf("Verified R outputs %d/%d, valid gates %d/%d.\n", live_summary$r_code$passed,
                length(r_tasks), live_summary$gates$passed, length(gate_tasks)))
    cat(sprintf("Live model: %d / %d tasks passed. %s the 85%% threshold.\n",
                passed, length(live), if (passed >= 0.85 * length(live)) "Met" else "Below"))
}

if (nzchar(json_out)) {
    jsonlite::write_json(list(total = n_total, passed = n_pass, pass_rate = pct, live = live_summary, results = results),
                         json_out, auto_unbox = TRUE, pretty = TRUE)
}

if (n_pass < n_total) quit(status = 1L)
