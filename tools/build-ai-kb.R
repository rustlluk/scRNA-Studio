#!/usr/bin/env Rscript

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

root <- if (file.exists("analysis/DESCRIPTION")) "." else stop("Run from the scRNA Studio repository root.", call. = FALSE)
suppressPackageStartupMessages(library(shiny))
source(file.path(root, "analysis/R/ai-kb.R"))
source(file.path(root, "ui/parameter-catalog.R"))
source(file.path(root, "ui/r-code-scripts.R"))

rd_text <- function(node) {
    if (is.null(node)) return("")
    if (is.character(node)) return(paste(node, collapse = ""))
    if (!is.list(node)) return("")
    tag <- attr(node, "Rd_tag") %||% ""
    if (identical(tag, "\\dots")) return("...")
    if (identical(tag, "\\method")) {
        parts <- vapply(node, rd_text, character(1L))
        return(paste(parts, collapse = "."))
    }
    if (identical(tag, "\\link") || identical(tag, "\\code") || identical(tag, "\\emph")) {
        return(paste(vapply(node, rd_text, character(1L)), collapse = ""))
    }
    paste(vapply(node, rd_text, character(1L)), collapse = "")
}

clean_ws <- function(x) {
    txt <- paste(as.character(x %||% ""), collapse = " ")
    txt <- gsub("[\r\n\t ]+", " ", txt)
    trimws(txt)
}

workflow_for_api <- function(fn) {
    map <- list(
        qc_metrics = "Quality Control",
        evaluate_qc = "Quality Control",
        filter_qc = "Quality Control",
        compare_qc = "Quality Control",
        combine_qc_filter = "Well & Cell Filtering",
        evaluate_cell_filter = "Well & Cell Filtering",
        cell_filter_presets = "Well & Cell Filtering",
        cluster_sample = "Clustering & Markers",
        cell_cycle_gene_sets = "Cell Cycle",
        pseudobulk_de = "Clustering & Markers",
        plot_pseudobulk_volcano = "Clustering & Markers",
        integrate_reference = "Integration",
        transfer_reference_labels = "Integration",
        integration_qc = "Integration",
        query_gene_counts = "Gene Counts",
        resolve_gene_aliases = "Gene Counts",
        gene_alias_hints = "Gene Counts",
        is_gene_alias_phrase = "Gene Counts",
        describe_gene_symbols = "Gene Counts",
        query_population = "Population Gating",
        population_presets = "Population Gating",
        bubble_plot_data = "Plots & Dot Plots",
        plot_expression_bubbles = "Plots & Dot Plots",
        build_cell_plot = "Plots & Dot Plots",
        cell_plot_fields = "Plots & Dot Plots",
        read_count_sample = "Data & Well Assignment",
        read_count_folder = "Data & Well Assignment",
        read_integration_reference = "Integration",
        open_count_project = "Data & Well Assignment",
        save_count_project = "Data & Well Assignment",
        attach_count_metadata = "Data & Well Assignment",
        set_count_metadata = "Data & Well Assignment",
        is_plate_dataset = "Data & Well Assignment",
        find_barcode_label_tables = "Data & Well Assignment",
        rename_count_cells = "Data & Well Assignment",
        count_sample_from_seurat = "Data & Well Assignment",
        seurat_rna_counts = "R Code",
        ai_kb_chunks = "General",
        search_ai_kb = "General",
        combine_hybrid_ranks = "General"
    )
    map[[fn]] %||% "General"
}

extract_rd_chunks <- function(man_dir) {
    files <- sort(list.files(man_dir, pattern = "\\.Rd$", full.names = TRUE))
    rows <- list()
    for (f in files) {
        rd <- tools::parse_Rd(f)
        tags <- vapply(rd, function(x) attr(x, "Rd_tag") %||% "", character(1L))
        name <- clean_ws(rd_text(rd[[which(tags == "\\name")[[1L]]]]))
        if (name %in% c("ai_kb_chunks", "search_ai_kb", "combine_hybrid_ranks")) next
        title <- if ("\\title" %in% tags) clean_ws(rd_text(rd[[which(tags == "\\title")[[1L]]]])) else name
        usage <- if ("\\usage" %in% tags) trimws(rd_text(rd[[which(tags == "\\usage")[[1L]]]])) else ""
        usage <- gsub("[ \t]*\n[ \t]*", " ", usage)
        value <- if ("\\value" %in% tags) clean_ws(rd_text(rd[[which(tags == "\\value")[[1L]]]])) else ""
        args_text <- ""
        if ("\\arguments" %in% tags) {
            arg_node <- rd[[which(tags == "\\arguments")[[1L]]]]
            items <- Filter(function(el) identical(attr(el, "Rd_tag"), "\\item"), arg_node)
            arg_strs <- vapply(items, function(it) {
                if (length(it) >= 2L) {
                    paste0(clean_ws(rd_text(it[[1L]])), ": ", clean_ws(rd_text(it[[2L]])))
                } else ""
            }, character(1L))
            arg_strs <- arg_strs[nzchar(arg_strs)]
            if (length(arg_strs)) args_text <- paste(arg_strs, collapse = "; ")
        }
        wf <- workflow_for_api(name)
        body_parts <- c(
            sprintf("scRNAStudio::%s - %s.", name, title),
            if (nzchar(usage)) paste("Signature:", usage),
            if (nzchar(args_text)) paste("Arguments:", args_text),
            if (nzchar(value)) paste("Returns:", value)
        )
        rows[[length(rows) + 1L]] <- list(
            id = paste0("api:", name),
            source = "api",
            workflow = wf,
            title = paste0("scRNAStudio::", name, "()"),
            url = "",
            keywords = paste(c(name, paste0("scRNAStudio::", name), gsub("_", " ", name)), collapse = ", "),
            text = paste(body_parts, collapse = "\n")
        )
    }
    rows
}

extract_script_chunks <- function() {
    specs <- list(
        qc = list(
            wf = "Quality Control",
            title = "Canonical R Script: Quality Control & CreateSeuratObject",
            kw = "qc, evaluate_qc, CreateSeuratObject, min_features, max_features, max_mito",
            settings = list(min_features = 200L, max_features = 2500L, min_counts = 1L, max_counts = Inf, max_mito = 5)
        ),
        cell_filter = list(
            wf = "Well & Cell Filtering",
            title = "Canonical R Script: Post-QC Well & Cell Filtering",
            kw = "cell_filter, evaluate_cell_filter, exclude, require_genes, exclude_genes",
            settings = list(
                qc = list(min_features = 200L, max_features = 2500L, min_counts = 1L, max_counts = Inf, max_mito = 5),
                cell_filter = list(use_qc = TRUE, exclude_genes = character(), require_genes = character())
            )
        ),
        counts = list(
            wf = "Gene Counts",
            title = "Canonical R Script: Summarizing Gene Counts by Group",
            kw = "counts, query_gene_counts, layer, group_by, threshold",
            settings = list(genes = c("CD3D", "MS4A1"), layer = "counts", threshold = 0, group_by = "condition")
        ),
        population = list(
            wf = "Population Gating",
            title = "Canonical R Script: Rule-Based Population Gating (AND / OR / NOT)",
            kw = "population, query_population, required, any_of, forbidden, targets",
            settings = list(required = c("CD3D"), any_of = character(), forbidden = c("CD8A"), targets = c("CCR7"), layer = "counts", threshold = 0)
        ),
        bubble = list(
            wf = "Plots & Dot Plots",
            title = "Canonical R Script: Multi-Gene Dot Plot & Bubble Table",
            kw = "bubble, dot plot, bubble_plot_data, ggplot2, scale_color_viridis_c, z-score, customize",
            settings = list(
                query = list(genes = c("CD3D", "MS4A1", "LYZ"), layer = "data", group_by = "cluster_label"),
                figure = list(palette = "D", dot_size = 8, scale_mode = "raw", theme_name = "minimal")
            )
        ),
        cell_plot = list(
            wf = "Plots & Dot Plots",
            title = "Canonical R Script: Customizable ggplot2 Violin, Box, Scatter, Histogram & Bar Plots",
            kw = "plot, violin, box, scatter, histogram, bar, build_cell_plot, ggplot2, customize, theme",
            settings = list(
                type = "violin", source = "expression", x = "CD3D", layer = "data", group = "condition",
                theme_name = "classic", palette = "okabe_ito", show_points = TRUE, show_box = TRUE
            )
        ),
        clustering = list(
            wf = "Clustering & Markers",
            title = "Canonical R Script: PCA, Clustering (LogNormalize / SCTransform / IntegrateLayers), UMAP & Cell Cycle",
            kw = "clustering, cluster_sample, NormalizeData, SCTransform, IntegrateLayers, FindVariableFeatures, ScaleData, RunPCA, FindNeighbors, FindClusters, RunUMAP, dimensions, resolution",
            settings = list(
                qc = list(min_features = 200L, max_features = 2500L, min_counts = 1L, max_counts = Inf, max_mito = 5),
                clustering = list(normalization = "LogNormalize", batch_column = "", integration_method = "None", dimensions = 10L, variable_features = 2000L, resolution = 0.5, seed = 42L, neighbors = 30L, min_dist = 0.3, pca_components = 30L)
            )
        ),
        pseudobulk = list(
            wf = "Clustering & Markers",
            title = "Canonical R Script: Pseudobulk Differential Expression & Volcano Plot",
            kw = "pseudobulk, pseudobulk_de, plot_pseudobulk_volcano, AggregateExpression, biological replicates, volcano, condition, log2FC, FDR",
            settings = list(
                condition_col = "condition", group_a = "Treated", group_b = "Control",
                replicate_col = "subject_id", cluster_col = "", cluster_value = "",
                min_cells_per_rep = 3L, test = "t", fdr_cutoff = 0.05, lfc_cutoff = 0.5
            )
        ),
        integration = list(
            wf = "Integration",
            title = "Canonical R Script: CCA / RPCA Reference Integration",
            kw = "integration, integrate_reference, rpca, cca, SelectIntegrationFeatures, FindIntegrationAnchors, IntegrateData",
            settings = list(method = "cca", features = 2000L, dimensions = 20L, resolution = 0.5, k_weight = 75L)
        ),
        label_transfer = list(
            wf = "Integration",
            title = "Canonical R Script: Reference Label Transfer & Query Projection (MapQuery)",
            kw = "label transfer, transfer_reference_labels, FindTransferAnchors, MapQuery, TransferData, ref.umap, predicted.celltype",
            settings = list(ref_label_col = "cell_type", features = 2000L, dims = 20L, k_anchor = 5L, k_weight = 50L, seed = 42L)
        )
    )
    lapply(names(specs), function(key) {
        sp <- specs[[key]]
        code_txt <- r_code_script(key, sp$settings, standalone = FALSE)
        list(
            id = paste0("script:", key),
            source = "script",
            workflow = sp$wf,
            title = sp$title,
            url = "",
            keywords = sp$kw,
            text = paste0("Studio script template for ", sp$wf, " (assumes obj, studio_sample, counts, metadata are loaded in R Code):\n```r\n", trimws(code_txt), "\n```")
        )
    })
}

extract_guide_chunks <- function(guide_path) {
    lines <- readLines(guide_path, encoding = "UTF-8", warn = FALSE)
    starts <- grep("^### Slide [0-9]+\\.", lines)
    if (!length(starts)) return(list())
    ends <- c(starts[-1L] - 1L, length(lines))
    wf_for_slide <- function(title) {
        if (grepl("Step 1|Pre-Flight|Load Your Count", title)) return("Data & Well Assignment")
        if (grepl("Step 2|Quality Control", title)) return("Quality Control")
        if (grepl("Step 3|Post-QC Filtering", title)) return("Well & Cell Filtering")
        if (grepl("Population Gating|Gene Counts", title)) return("Population Gating")
        if (grepl("Cell-Cycle", title)) return("Cell Cycle")
        if (grepl("Step 4|Marker Discovery", title)) return("Clustering & Markers")
        if (grepl("Publication Figures", title)) return("Plots & Dot Plots")
        if (grepl("Integration", title)) return("Integration")
        if (grepl("Saving Work|Transitioning to R", title)) return("R Code")
        "General"
    }
    rows <- list()
    for (i in seq_along(starts)) {
        block <- lines[starts[[i]]:ends[[i]]]
        title <- sub("^###\\s+", "", block[[1L]])
        body <- paste(trimws(block[-1L]), collapse = "\n")
        body <- gsub("\n{3,}", "\n\n", trimws(body))
        rows[[length(rows) + 1L]] <- list(
            id = sprintf("guide:slide_%02d", i),
            source = "guide",
            workflow = wf_for_slide(title),
            title = title,
            url = "",
            keywords = paste(c(title, wf_for_slide(title)), collapse = ", "),
            text = body
        )
    }
    rows
}

extract_faq_chunks <- function(ws_path) {
    expr <- parse(ws_path, keep.source = FALSE)
    find_faq <- function(node) {
        if (missing(node) || is.null(node) || (is.symbol(node) && !nzchar(as.character(node)))) return(NULL)
        if (is.call(node) && identical(node[[1L]], as.name("<-")) && identical(as.character(node[[2L]]), "faq_items")) {
            return(eval(node[[3L]], envir = baseenv()))
        }
        if (is.recursive(node)) {
            lst <- as.list(node)
            for (i in seq_along(lst)) {
                res <- tryCatch(find_faq(lst[[i]]), error = function(e) NULL)
                if (!is.null(res)) return(res)
            }
        }
        NULL
    }
    items <- find_faq(expr)
    if (is.null(items)) stop("Could not extract faq_items from ui/workspace.R", call. = FALSE)
    wf_for_faq <- function(q, a) {
        txt <- paste(q, a)
        if (grepl("Mitochondrial|QC filters", txt, ignore.case = TRUE)) return("Quality Control")
        if (grepl("Population Gating", txt, ignore.case = TRUE)) return("Population Gating")
        if (grepl("cell-cycle|MKI67", txt, ignore.case = TRUE)) return("Cell Cycle")
        if (grepl("Reference Integration|batch", txt, ignore.case = TRUE)) return("Integration")
        if (grepl("UMAP|clusters|Resolution", txt, ignore.case = TRUE)) return("Clustering & Markers")
        if (grepl("gene symbols|Raw counts vs", txt, ignore.case = TRUE)) return("Gene Counts")
        "General"
    }
    lapply(seq_along(items), function(i) {
        it <- items[[i]]
        wf <- wf_for_faq(it$q, it$a)
        list(
            id = sprintf("faq:%02d", i),
            source = "faq",
            workflow = wf,
            title = paste("FAQ:", it$q),
            url = "",
            keywords = paste(c("faq", "troubleshooting", wf, it$q), collapse = ", "),
            text = paste0("Question: ", it$q, "\nAnswer: ", it$a)
        )
    })
}

curated_seurat_chunks <- function() {
    list(
        list(
            id = "seurat:layers_v5_v6",
            source = "seurat",
            workflow = "R Code",
            title = "Seurat 6.0.1 / Assay5 Layers & Accessing Expression Matrices",
            url = seurat_tutorials[["commands"]],
            keywords = "LayerData, Layers, JoinLayers, slot, counts, data, scale.data, Assay5, Seurat 6",
            text = paste(
                "scRNA Studio uses Seurat 6.0.1 (SeuratObject Assay5).",
                "- ALWAYS use SeuratObject::LayerData(obj, assay = \"RNA\", layer = \"counts\") or layer = \"data\" to access matrices (or helper scRNAStudio::seurat_rna_counts(obj)).",
                "- NEVER use deprecated slot = \"counts\" or obj@assays$RNA@counts in Seurat v5/6 code — they fail on Assay5 objects.",
                "- If an Assay5 object has split layers (counts.1, counts.2), run obj[[\"RNA\"]] <- SeuratObject::JoinLayers(obj[[\"RNA\"]]) before differential expression across samples.",
                "- Per-cell metadata is returned by obj[[]] and cell cluster identities by SeuratObject::Idents(obj).",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:qc_filtering",
            source = "seurat",
            workflow = "Quality Control",
            title = "Seurat 6.0.1 Quality Control (nFeature_RNA, nCount_RNA, percent.mt)",
            url = seurat_tutorials[["qc"]],
            keywords = "PercentageFeatureSet, nFeature_RNA, nCount_RNA, percent.mt, subset, VlnPlot, FeatureScatter, QC",
            text = paste(
                "Standard Seurat QC metrics & filtering:",
                "- Compute mitochondrial fraction with PercentageFeatureSet(obj, pattern = \"^MT-\") for Human or \"^mt-\" for Mouse.",
                "- Low nFeature_RNA / nCount_RNA suggests empty droplets or damaged cells; extreme high upper tail suggests doublets.",
                "- High percent.mt suggests lysed/apoptotic cells losing cytoplasmic mRNA.",
                "- Subset in R: subset(obj, subset = nFeature_RNA >= 200 & nFeature_RNA <= 2500 & percent.mt <= 5).",
                "- Avoid hard-coded cutoffs without inspecting dataset quantiles and per-sample/donor retention (never drop a fragile lineage silently).",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:normalization_pca",
            source = "seurat",
            workflow = "Clustering & Markers",
            title = "Seurat Normalization, Variable Features, Scaling & PCA / ElbowPlot",
            url = seurat_tutorials[["pca"]],
            keywords = "NormalizeData, FindVariableFeatures, ScaleData, RunPCA, ElbowPlot, Stdev, VariableFeatures, nfeatures, dims",
            text = paste(
                "Core dimensionality reduction sequence in Seurat 6.0.1:",
                "- obj <- NormalizeData(obj, normalization.method = \"LogNormalize\", scale.factor = 10000)",
                "- obj <- FindVariableFeatures(obj, selection.method = \"vst\", nfeatures = 2000)",
                "- obj <- ScaleData(obj, features = VariableFeatures(obj))",
                "- obj <- RunPCA(obj, features = VariableFeatures(obj), npcs = 30)",
                "- Inspect standard deviations via ElbowPlot(obj, ndims = 30) or Stdev(obj, reduction = \"pca\"). Choose dims just past where marginal PC standard deviation flattens out (the elbow bend).",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:clustering_umap",
            source = "seurat",
            workflow = "Clustering & Markers",
            title = "Seurat Graph Clustering & UMAP (FindNeighbors, FindClusters, RunUMAP)",
            url = seurat_tutorials[["clustering"]],
            keywords = "FindNeighbors, FindClusters, RunUMAP, resolution, dims, n.neighbors, min.dist, Idents",
            text = paste(
                "Graph-based clustering and UMAP embedding:",
                "- obj <- FindNeighbors(obj, dims = 1:10)",
                "- obj <- FindClusters(obj, resolution = 0.5)  # Lower resolution (0.2-0.4) = broader classes; higher (0.8-1.2+) = finer subclusters.",
                "- obj <- RunUMAP(obj, dims = 1:10, n.neighbors = 30L, min.dist = 0.3)",
                "- UMAP n.neighbors and min.dist alter 2D layout only and do NOT change cluster assignments (determined by FindNeighbors + FindClusters).",
                "- Inspect DimPlot(obj, reduction = \"umap\", group.by = \"subject_id\") to check for batch/donor separation.",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:markers_presto",
            source = "seurat",
            workflow = "Clustering & Markers",
            title = "Seurat Differential Expression & Marker Discovery with presto",
            url = seurat_tutorials[["markers"]],
            keywords = "FindMarkers, FindAllMarkers, presto, wilcox, wilcoxauc, avg_log2FC, pct.1, pct.2, p_val_adj, only.pos, min.pct",
            text = paste(
                "Fast marker discovery in scRNA Studio (presto 1.1.0 installed):",
                "- FindMarkers(obj, ident.1 = \"0\", only.pos = TRUE, min.pct = 0.1, logfc.threshold = 0.25, test.use = \"wilcox\") automatically accelerates Wilcoxon tests using presto.",
                "- FindAllMarkers(obj, only.pos = TRUE, min.pct = 0.25, logfc.threshold = 0.25) summarizes markers across all clusters.",
                "- Key columns: avg_log2FC (log2 fold change), pct.1 (fraction expressing in target cluster), pct.2 (fraction in comparison), p_val_adj (Bonferroni adjusted p-value).",
                "- Combine multiple canonical markers alongside pct.1 vs. pct.2 specificity rather than relying on a single top gene.",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:cell_cycle",
            source = "seurat",
            workflow = "Cell Cycle",
            title = "Seurat Cell-Cycle Scoring & Phase Regression",
            url = seurat_tutorials[["cycle"]],
            keywords = "CellCycleScoring, S.Score, G2M.Score, Phase, CC.Difference, cc.genes.updated.2019, vars.to.regress",
            text = paste(
                "Cell-cycle scoring and optional regression:",
                "- scRNA Studio uses scRNAStudio::cell_cycle_gene_sets(species) or Seurat::cc.genes.updated.2019.",
                "- Score phases without modifying expression: CellCycleScoring(obj, s.features = s_genes, g2m.features = g2m_genes, set.ident = FALSE).",
                "- Score first to check if clusters correspond purely to S/G2M vs G1.",
                "- To preserve differentiation between cycling vs resting while removing G1/S/G2M sub-clustering: compute obj$CC.Difference <- obj$S.Score - obj$G2M.Score and run ScaleData(obj, vars.to.regress = \"CC.Difference\").",
                "- To remove all cell-cycle signal: ScaleData(obj, vars.to.regress = c(\"S.Score\", \"G2M.Score\")).",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:integration",
            source = "seurat",
            workflow = "Integration",
            title = "Seurat CCA / RPCA Reference Integration, IntegrateLayers & Label Transfer (MapQuery)",
            url = seurat_tutorials[["integration"]],
            keywords = "SelectIntegrationFeatures, FindIntegrationAnchors, IntegrateData, IntegrateLayers, CCAIntegration, RPCAIntegration, FindTransferAnchors, MapQuery, TransferData, DefaultAssay, integrated, RNA, batch",
            text = paste(
                "Multi-dataset integration & reference mapping in scRNA Studio:",
                "- Reference Integration supports both CCA (default, bridges stronger batch effects) and RPCA (reciprocal PCA, faster and more conservative on large 10x datasets) via FindIntegrationAnchors(..., reduction = 'cca' | 'rpca').",
                "- Within Step 4 Clustering, multi-sample datasets with a batch/sample column can run Seurat v5 IntegrateLayers(method = CCAIntegration | RPCAIntegration) directly without loading an external reference.",
                "- Reference Label Transfer runs FindTransferAnchors() + MapQuery() (with TransferData() fallback) to predict cell-type labels and project project cells onto the reference UMAP, and can attach predicted_label + prediction_score directly to project metadata.",
                "- DefaultAssay(obj) <- \"integrated\" is used for RunPCA, FindNeighbors, FindClusters, and RunUMAP.",
                "- Switch back to DefaultAssay(obj) <- \"RNA\" when plotting raw/log-normalized marker gene expression or running FindMarkers differential expression.",
                "- Ensure project and reference share gene symbol casing (e.g. Human CD4 vs Mouse Cd4) before integrating.",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:sctransform_pseudobulk",
            source = "seurat",
            workflow = "Clustering & Markers",
            title = "Seurat SCTransform Normalization & Replicate-Level Pseudobulk DE (AggregateExpression)",
            url = seurat_tutorials[["markers"]],
            keywords = "SCTransform, SCT, PrepSCTFindMarkers, AggregateExpression, pseudobulk, pseudobulk_de, pseudoreplication, volcano, biological replicates",
            text = paste(
                "SCTransform and Pseudobulk DE in scRNA Studio v0.2:",
                "- SCTransform fits regularized negative-binomial residuals per gene to stabilize variance across sequencing depths (especially useful on 10x droplet datasets). scRNA Studio keeps a log-normalized RNA layer populated alongside SCT so cell-cycle scoring and RNA visualizations work seamlessly.",
                "- Pseudobulk DE aggregates raw RNA counts per biological replicate (e.g. subject_id or donor) using Seurat::AggregateExpression(), transforms replicate profiles to log2-CPM, and compares two conditions with Welch t-test or Wilcoxon rank-sum plus Benjamini-Hochberg FDR.",
                "- Always use pseudobulk DE rather than single-cell FindMarkers when comparing experimental conditions (e.g. Treated vs Control) across multiple donors/samples to avoid inflated p-values from single-cell pseudoreplication.",
                sep = "\n"
            )
        ),
        list(
            id = "seurat:visualization",
            source = "seurat",
            workflow = "Plots & Dot Plots",
            title = "Seurat Visualization Commands (DimPlot, FeaturePlot, VlnPlot, DotPlot, DoHeatmap)",
            url = seurat_tutorials[["visualization"]],
            keywords = "DimPlot, FeaturePlot, VlnPlot, DotPlot, DoHeatmap, layer, group.by, reduction",
            text = paste(
                "Visualization in Seurat 6.0.1:",
                "- DimPlot(obj, reduction = \"umap\", group.by = \"cluster_label\", label = TRUE, repel = TRUE)",
                "- FeaturePlot(obj, features = c(\"CD3D\", \"MS4A1\"), reduction = \"umap\")",
                "- VlnPlot(obj, features = c(\"CD3D\", \"NKG7\"), layer = \"data\", group.by = \"cluster_label\", pt.size = 0)",
                "- DotPlot(obj, features = c(\"CD3D\", \"CD4\", \"CD8A\", \"MS4A1\", \"LYZ\"), group.by = \"cluster_label\")",
                "- DoHeatmap(obj, features = top_genes, group.by = \"cluster_label\")",
                sep = "\n"
            )
        )
    )
}

curated_biology_chunks <- function() {
    list(
        list(
            id = "biology:protocols_droplet_vs_plate",
            source = "biology",
            workflow = "Data & Well Assignment",
            title = "scRNA-seq Protocols: Droplet-Based (10x Chromium) vs. Plate-Based (Smart-seq2 / SORT-seq)",
            url = "",
            keywords = "droplet, 10x, chromium, plate, smart-seq2, sort-seq, cel-seq2, umi, full-length, protocol, chemistry",
            text = paste(
                "Single-cell RNA-seq datasets come from two main protocol families, and both work in scRNA Studio:",
                "- Droplet-based (10x Chromium 3'/5', Drop-seq, inDrop): profiles thousands to tens of thousands of cells per library using unique molecular identifiers (UMIs). Typical median detected genes are ~500-3,500 per cell with ~1,000-15,000 UMI counts; empty droplets and doublets are the main QC artifacts.",
                "- Plate-based (Smart-seq2, SORT-seq, CEL-Seq2, MARS-seq): sorts single cells into 96- or 384-well plates (often with FACS index sorting). Smart-seq2 uses full-length read counts (not UMIs), yielding higher sensitivity (~3,000-8,000+ genes/cell and 50,000-1,000,000 reads/cell), whereas SORT-seq/CEL-Seq2 use plate-based UMIs. Plate datasets include physical well coordinates and explicit Empty/Control wells.",
                "- QC thresholds must match the protocol: never apply 10x UMI cutoffs blindly to full-length Smart-seq2 read counts or vice versa.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:qc_artifacts",
            source = "biology",
            workflow = "Quality Control",
            title = "scRNA-seq Quality Control Biology: Empty Droplets, Mitochondrial %, Doublets & Ambient RNA",
            url = "",
            keywords = "empty droplets, lysed cells, dying cells, percent.mt, mitochondrial, doublets, multiplets, ambient rna, soup, qc",
            text = paste(
                "Biological meaning behind the three core scRNA-seq QC metrics:",
                "- Low detected genes (nFeature_RNA) / low counts (nCount_RNA): usually empty droplets capturing ambient RNA, cell debris, or severely degraded cells. Exception: naturally low-RNA cells such as quiescent lymphocytes, platelets, or neutrophils have fewer detected genes than epithelial or myeloid cells.",
                "- High mitochondrial percentage (percent.mt): when a cell's plasma membrane ruptures during dissociation, cytoplasmic mRNA leaks out while mitochondria remain trapped, raising percent.mt. Baseline varies strongly by tissue: PBMCs typically <5-10%, whereas metabolically active tissues (cardiomyocytes, hepatocytes, kidney proximal tubules, tumors) legitimately tolerate 10-25%.",
                "- High upper tail of genes/counts: often homotypic or heterotypic doublets (two cells captured in one droplet/well). Heterotypic doublets also co-express mutually exclusive lineage markers (e.g. CD3D + MS4A1 or CD3D + LYZ).",
                "- Ambient RNA (cell-free RNA from lysed cells in suspension): causes low-level background expression of abundant transcripts (e.g. HBB, LYZ, S100A8, IG genes) across all droplets.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:sparsity_normalization",
            source = "biology",
            workflow = "Gene Counts",
            title = "scRNA-seq Sparsity, Dropout, Raw Counts vs. Log-Normalization",
            url = "",
            keywords = "sparsity, dropout, zeros, normalization, LogNormalize, scale.factor, raw counts, data layer, library size",
            text = paste(
                "Understanding zeros and normalization in scRNA-seq count matrices:",
                "- Dropout / sparsity: typical droplet scRNA-seq captures ~5-15% of mRNA molecules in a cell, so 80-95% of matrix entries are zero. A zero count for a low-abundance transcription factor (e.g. FOXP3, TBX21, IL4) does not prove the protein is absent—only that transcripts were not captured.",
                "- Raw counts (layer = 'counts'): integer UMI or read counts. Best for strict presence/absence detection (> 0) in Gene Counts and Population Gating.",
                "- Log-normalized expression (layer = 'data'): Seurat LogNormalize computes log1p(10000 * count / total_cell_counts). This removes sequencing-depth differences across cells and stabilizes variance, making it appropriate for Violin plots, Dot Plots, PCA, and Wilcoxon differential expression.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:hvg_pca_elbow",
            source = "biology",
            workflow = "Clustering & Markers",
            title = "Highly Variable Genes (HVGs), Scaling, PCA & Reading an Elbow Plot",
            url = "",
            keywords = "hvg, highly variable genes, vst, ScaleData, pca, principal components, elbow plot, dims, variance",
            text = paste(
                "Why Seurat runs FindVariableFeatures -> ScaleData -> RunPCA before clustering:",
                "- Highly Variable Genes (typically 2,000 via 'vst'): focuses PCA on genes with genuine biological cell-to-cell variation rather than technical noise from ~20,000 flat housekeeping or near-zero genes.",
                "- Scaling (ScaleData): centers each gene to mean 0 and variance 1 so ultra-abundant genes (e.g. ribosomal/MALAT1) do not dominate PCA solely by magnitude.",
                "- Principal Components (PCA) & Elbow Plot: each PC captures an orthogonal axis of correlated gene expression. Pick dims just past where the curve flattens into the noise floor (commonly 10-20 PCs for PBMCs, 20-30 for complex organs). Slightly too many PCs is usually safer than too few, which can merge rare cell types.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:clustering_umap_caveats",
            source = "biology",
            workflow = "Clustering & Markers",
            title = "Graph Clustering & UMAP Interpretation Pitfalls",
            url = "",
            keywords = "umap, tsne, louvain, leiden, resolution, graph clustering, distance, topology, overclustering, interpretation",
            text = paste(
                "Key biological & statistical rules when reading UMAPs and clusters:",
                "- Clusters are computed on the kNN/SNN graph in PCA space (FindNeighbors + FindClusters), NOT on the 2D UMAP coordinates. Changing UMAP n.neighbors or min.dist never changes cluster membership.",
                "- UMAP preserves local neighborhoods well, but global distances between separated islands and the visual area of a cluster are NOT metric. Never claim two clusters are transcriptionally closer based purely on 2D UMAP distance—verify with PCA/correlation or marker Dot Plots.",
                "- Resolution is a granularity dial, not ground truth: validate every cluster biologically using canonical markers, pct.1 vs. pct.2 specificity, and QC/donor balance. Subclusters driven solely by ribosomal %, mitochondrial %, or heat-shock genes are usually technical states rather than new cell types.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:batch_vs_biology",
            source = "biology",
            workflow = "Integration",
            title = "Batch Effects vs. Biological Variation & When to Integrate",
            url = "",
            keywords = "batch effect, donor effect, plate effect, integration, confounding, over-integration, harmony, cca",
            text = paste(
                "Diagnosing and handling batch effects in multi-sample scRNA-seq:",
                "- Always color your UMAP by donor/subject_id, sample, plate_id, chemistry, and condition. If the same known cell type (e.g. B cells expressing MS4A1) splits into separate islands per donor or plate, a technical batch effect is present.",
                "- Use Reference Integration (CCA) to align shared cell types into a joint embedding for cluster discovery and annotation.",
                "- Caution against over-integration: if one condition truly contains a unique cell state (e.g. tumor cells or activated effector T cells) absent from controls, overly aggressive integration can force distinct biology to overlap. Always verify expression on the uncorrected 'RNA' assay after integration.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:de_pseudoreplication",
            source = "biology",
            workflow = "Clustering & Markers",
            title = "Differential Expression Interpretation & Pseudoreplication Caveats",
            url = "",
            keywords = "differential expression, FindMarkers, wilcoxon, pseudoreplication, p_val_adj, log2fc, pct.1, pct.2, pseudobulk, replicates",
            text = paste(
                "How to interpret Wilcoxon marker statistics responsibly:",
                "- For cluster annotation (Cluster A vs. all other clusters), Wilcoxon tests via presto are fast and reliable when you check effect size (avg_log2FC), detection specificity (high pct.1, low pct.2), and biological coherence across multiple markers.",
                "- For condition comparisons (Treated vs. Control across donors/mice), cell-level tests treat each cell as an independent replicate (pseudoreplication), inflating tiny p-values (p_val_adj ~ 0) even when driven by a single donor. Always verify that differential genes are consistent across biological replicates (subject_id) via Dot Plots, Gene Counts grouped by subject_id, or pseudobulk aggregation in R Code.",
                sep = "\n"
            )
        ),
        list(
            id = "biology:gene_naming_conventions",
            source = "biology",
            workflow = "General",
            title = "Human vs. Mouse Gene Nomenclature, CD Markers & Protein Aliases",
            url = "",
            keywords = "hgnc, mgi, human, mouse, casing, cd nomenclature, facs, protein name, alias, ensembl, symbol",
            text = paste(
                "Standard gene symbol conventions in scRNA-seq matrices:",
                "- Human (HGNC): ALL UPPERCASE symbols (e.g. CD3D, MS4A1, PTPRC, SELL, ITGA4) with mitochondrial prefix 'MT-' (MT-CO1, MT-ND1).",
                "- Mouse (MGI): Title Case symbols (e.g. Cd3d, Ms4a1, Ptprc, Sell, Itga4) with mitochondrial prefix 'mt-' (mt-Co1, mt-Nd1).",
                "- FACS/CD protein names often differ from official gene symbols: CD45/B220 = PTPRC/Ptprc, CD20 = MS4A1/Ms4a1, CD62L/L-selectin = SELL/Sell, CD127 = IL7R/Il7r, CD25 = IL2RA/Il2ra, CD11b = ITGAM/Itgam, CD11c = ITGAX/Itgax, CD49d/VLA-4 = ITGA4/Itga4, PD-1 = PDCD1/Pdcd1, PD-L1 = CD274/Cd274, F4/80 = ADGRE1/Adgre1, CD56 = NCAM1/Ncam1, CD16 = FCGR3A.",
                "- scRNA Studio includes an offline HGNC/MGI resolver that recognizes these aliases automatically in gene selectors and Local AI.",
                sep = "\n"
            )
        )
    )
}

curated_marker_chunks <- function() {
    list(
        list(
            id = "markers:t_nk_cells",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical Lineage Markers: T Cells, Subsets & NK Cells (Human / Mouse)",
            url = "",
            keywords = "t cell, cd4, cd8, treg, naive, memory, cytotoxic, exhausted, nk cell, CD3D, CD3E, CD4, CD8A, CCR7, SELL, IL7R, FOXP3, GZMB, NKG7, GNLY, NCAM1, KLRD1",
            text = paste(
                "Canonical T-cell and NK-cell marker genes (Human UPPERCASE; Mouse TitleCase e.g. Cd3d, Foxp3):",
                "- Pan-T cells: CD3D, CD3E, CD3G, TRAC, CD2.",
                "- CD4+ T cells: CD4, IL7R (CD127), CD40LG; Naive/Central Memory: CCR7, SELL (CD62L), TCF7, LEF1, S100A4 (memory).",
                "- Regulatory T cells (Treg): FOXP3, IL2RA (CD25), CTLA4, IKZF2, TIGIT, RTKN2.",
                "- CD8+ Cytotoxic T cells: CD8A, CD8B, GZMB, GZMA, GZMK, PRF1, NKG7, CCL5, IFNG.",
                "- Exhausted / Activated T cells: PDCD1 (PD-1), LAG3, HAVCR2 (TIM-3), TOX, CTLA4, CXCL13.",
                "- NK / ILC cells (CD3D- negative): NKG7, GNLY (human), KLRD1, KLRB1, NCAM1 (CD56), FCGR3A (CD16), PRF1, GZMB, NCR1 (Mouse: Ncr1, Klrb1c/NK1.1).",
                sep = "\n"
            )
        ),
        list(
            id = "markers:b_plasma_cells",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical Lineage Markers: B Cells & Plasma Cells (Human / Mouse)",
            url = "",
            keywords = "b cell, plasma cell, plasmablast, MS4A1, CD79A, CD79B, CD19, PAX5, MZB1, SDC1, JCHAIN, XBP1, TCL1A, IGHM, IGHD",
            text = paste(
                "Canonical B-cell and Plasma-cell marker genes (Human UPPERCASE; Mouse TitleCase e.g. Ms4a1, Cd79a):",
                "- Pan-B cells: MS4A1 (CD20), CD79A, CD79B, CD19, PAX5, BANK1, HLA-DRA / H2-Aa.",
                "- Naive B cells: TCL1A, IGHD, IGHM, FCER2 (CD23).",
                "- Memory B cells: CD27, AIM2, TNFRSF13B (TACI).",
                "- Germinal center B cells: BCL6, AICDA, MKI67, RGS13.",
                "- Plasma cells / Plasmablasts (often MS4A1-low/negative): MZB1, SDC1 (CD138), XBP1, JCHAIN, PRDM1, DERL3, high IGHG/IGHA/IGHM transcripts.",
                sep = "\n"
            )
        ),
        list(
            id = "markers:myeloid_dc",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical Lineage Markers: Monocytes, Macrophages, Dendritic Cells & Granulocytes",
            url = "",
            keywords = "monocyte, macrophage, dendritic cell, dc, pdc, neutrophil, mast cell, LYZ, CST3, CD14, FCGR3A, S100A8, S100A9, CD68, MRC1, FCER1A, CD1C, CLEC9A, LILRA4, CSF3R, KIT",
            text = paste(
                "Canonical myeloid and antigen-presenting cell markers (Human UPPERCASE; Mouse TitleCase):",
                "- Pan-myeloid: LYZ (Mouse: Lyz2), CST3, TYROBP, FCER1G, ITGAM (CD11b), AIF1.",
                "- Classical Monocytes: CD14, S100A8, S100A9, VCAN, FCN1 (Mouse: Ly6c2, Ccr2).",
                "- Non-classical / Patrolling Monocytes: FCGR3A (CD16), MS4A7, CX3CR1, LST1, CDKN1C (Mouse: Fcgr4, Cx3cr1).",
                "- Tissue Macrophages: CD68, CD163, MRC1 (CD206), C1QA, C1QB, C1QC, APOE, MARCO (Mouse: Adgre1/F4/80).",
                "- Dendritic cells: cDC1 (CLEC9A, XCR1, BATF3, IRF8); cDC2 (FCER1A, CD1C, CLEC10A, ITGAX/CD11c); pDC (LILRA4, IL3RA/CD123, IRF7, TCF4, GZMB; Mouse: Siglech, Bst2).",
                "- Neutrophils: CSF3R, CXCR2, S100A8, S100A9, FCGR3B (Mouse: Ly6g, S100a8, Retnlg) — note neutrophils have low total RNA/gene counts.",
                "- Mast cells / Basophils: KIT (c-Kit), TPSAB1, TPSB2, CPA3, MS4A2, HDC.",
                sep = "\n"
            )
        ),
        list(
            id = "markers:platelets_erythroid_hsc",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical Lineage Markers: Platelets, Erythroid (RBC) & Stem/Progenitor Cells",
            url = "",
            keywords = "platelet, megakaryocyte, erythroid, rbc, red blood cell, hemoglobin, hsc, progenitor, PPBP, PF4, HBB, HBA1, CD34, KIT, SPINK2",
            text = paste(
                "Platelet, erythroid, and hematopoietic progenitor markers (Human / Mouse):",
                "- Platelets / Megakaryocytes: PPBP, PF4, ITGA2B (CD41), GP9, TUBB1, TREML1 (very low RNA counts in platelets).",
                "- Erythroid / Red blood cell contamination: HBB, HBA1, HBA2, ALAS2, GYPA, AHSP (Mouse: Hbb-bs, Hbb-bt, Hba-a1, Hba-a2). High HBB/HBA across non-erythroid clusters indicates ambient RBC lysis contamination.",
                "- Hematopoietic Stem & Progenitors (HSPC/HSC): CD34, PROM1 (CD133), KIT, SPINK2, AVP, CRHBP, HLF (Mouse: Kit, Ly6a/Sca-1, Hlf, Procr).",
                sep = "\n"
            )
        ),
        list(
            id = "markers:epithelial_stromal_endothelial",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical Tissue Markers: Epithelial, Fibroblast/Stromal, Endothelial & Pericyte",
            url = "",
            keywords = "epithelial, fibroblast, stromal, endothelial, pericyte, smooth muscle, EPCAM, KRT8, KRT18, CDH1, COL1A1, DCN, PDGFRA, PECAM1, CDH5, VWF, RGS5, ACTA2",
            text = paste(
                "Major non-immune parenchymal and stromal tissue markers (Human UPPERCASE; Mouse TitleCase):",
                "- Epithelial cells: EPCAM, CDH1 (E-cadherin), KRT8, KRT18, KRT19, KRT7, CLDN4, CLDN7.",
                "- Fibroblasts / Stromal cells: COL1A1, COL1A2, COL3A1, DCN, LUM, PDGFRA, VIM, FAP; Myofibroblasts: ACTA2, TAGLN, POSTN.",
                "- Vascular Endothelial cells: PECAM1 (CD31), CDH5 (VE-cadherin), VWF, KDR, CLDN5, PLVAP, FLT1.",
                "- Lymphatic Endothelial cells: PROX1, LYVE1, PDPN, FLT4, CCL21.",
                "- Pericytes / Vascular Smooth Muscle: RGS5, PDGFRB, NOTCH3, MYH11, ACTA2, TAGLN.",
                sep = "\n"
            )
        ),
        list(
            id = "markers:neural_glial",
            source = "markers",
            workflow = "Clustering & Markers",
            title = "Canonical CNS Markers: Neurons, Astrocytes, Oligodendrocytes & Microglia",
            url = "",
            keywords = "neuron, excitatory, inhibitory, astrocyte, oligodendrocyte, opc, microglia, brain, cns, RBFOX3, SNAP25, SYT1, SLC17A7, GAD1, GFAP, AQP4, MBP, PLP1, P2RY12, TMEM119",
            text = paste(
                "Central nervous system lineage markers (Human UPPERCASE; Mouse TitleCase):",
                "- Pan-neuronal: RBFOX3 (NeuN), SNAP25, SYT1, MAP2, TUBB3, STMN2.",
                "- Excitatory (glutamatergic) neurons: SLC17A7 (VGLUT1), SLC17A6 (VGLUT2), CAMK2A, SATB2.",
                "- Inhibitory (GABAergic) neurons: GAD1, GAD2, SLC32A1, PVALB, SST, VIP, LAMP5.",
                "- Astrocytes: GFAP, AQP4, SLC1A3 (GLAST), SLC1A2 (GLT-1), ALDH1L1, SOX9.",
                "- Oligodendrocytes & OPCs: mature (MBP, PLP1, MOG, MAG, MOBP); OPCs (PDGFRA, CSPG4/NG2, OLIG1, OLIG2).",
                "- Microglia: P2RY12, TMEM119, CX3CR1, AIF1 (IBA1), C1QA, TREM2 (Mouse: Hexb, Sall1).",
                sep = "\n"
            )
        ),
        list(
            id = "markers:technical_confounders",
            source = "markers",
            workflow = "Quality Control",
            title = "Technical, Stress, Proliferation, Sex & Confounder Gene Signatures",
            url = "",
            keywords = "proliferation, cell cycle, stress, dissociation, heat shock, ribosomal, mitochondrial, hemoglobin, sex, malat1, MKI67, TOP2A, FOS, JUN, HSPA1A, RPL, RPS, XIST, DDX3Y, MALAT1",
            text = paste(
                "Recognizing common technical or non-lineage gene signatures driving clusters:",
                "- Proliferation / Cell cycle: MKI67 (Ki-67), TOP2A, PCNA, CDK1, UBE2C, BIRC5, TYMS, HMGB2. Check Cell-Cycle Scoring before calling a cycling cluster a distinct lineage.",
                "- Dissociation / Warm enzymatic stress (immediate-early & heat-shock genes): FOS, FOSB, JUN, JUNB, EGR1, ATF3, DUSP1, HSPA1A, HSPA1B, HSP90AA1, DNAJB1. Often enriched by tissue digestion rather than true in-vivo stimulation.",
                "- Ribosomal genes (RPL*, RPS*): very abundant in actively translating cells (e.g. naive lymphocytes, stem cells) or low-complexity cells; high ribosomal % alone is rarely a reason to discard cells without inspecting biology.",
                "- Mitochondrial genes (MT-* / mt-*): elevated in lysed/apoptotic cells; filter via Quality Control.",
                "- Nuclear / ambient marker MALAT1: abundant nuclear lncRNA; unusually high MALAT1 with very low total genes can flag damaged/nuclear-only droplets.",
                "- Sex-linked genes (can split pooled male/female donors on UMAP): Female XIST (Mouse: Xist, Tsix); Male DDX3Y, RPS4Y1, KDM5D, EIF1AY, UTY.",
                "- Clonal IG/TCR variable genes (IGHV*, IGKV*, IGLV*, TRAV*, TRBV*): can cause individual B/T cell clones to form separate subclusters.",
                sep = "\n"
            )
        )
    )
}

all_records <- c(
    extract_rd_chunks(file.path(root, "analysis/man")),
    extract_script_chunks(),
    extract_guide_chunks(file.path(root, "ANALYSIS_GUIDE.md")),
    extract_faq_chunks(file.path(root, "ui/workspace.R")),
    curated_seurat_chunks(),
    curated_biology_chunks(),
    curated_marker_chunks()
)

chunks_df <- data.frame(
    id = vapply(all_records, function(r) r$id, character(1L)),
    source = vapply(all_records, function(r) r$source, character(1L)),
    workflow = vapply(all_records, function(r) r$workflow, character(1L)),
    title = vapply(all_records, function(r) r$title, character(1L)),
    url = vapply(all_records, function(r) r$url %||% "", character(1L)),
    keywords = vapply(all_records, function(r) r$keywords %||% "", character(1L)),
    text = vapply(all_records, function(r) r$text, character(1L)),
    stringsAsFactors = FALSE
)

kb <- build_ai_kb_index(chunks_df)
out_dir <- file.path(root, "analysis/inst/extdata")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_path <- file.path(out_dir, "ai-kb.rds")
saveRDS(kb, out_path, compress = "xz")

message(sprintf("Built offline AI KB: %d chunks across %d sources (%s)",
                nrow(chunks_df), length(unique(chunks_df$source)), out_path))
