# scRNA Studio — Project Plan & Roadmap

scRNA Studio is a local, privacy-preserving R Shiny desktop and workstation workspace for single-cell and plate-based RNA-seq analysis powered by standard `Seurat` (`6.0.1`), `presto` (`1.1.0`), and `Shiny` (`1.15.0`) on pinned R `4.6.2`.

> This document supersedes the earlier `SEURAT_STUDIO_PLAN.md` and `SEURAT_STUDIO_UX_PLAN.md`.

---

## Core Design Rules

1. **General-purpose only — never ship or depend on local inspiration files.** `example_data/` and `example_scripts/` are strictly local reference material. They must remain excluded from Git (`.gitignore`), Docker images (`.dockerignore`), desktop installers (`packaging/`), `scRNAStudio` (`analysis/`), and tests (`tests/`). Never hardcode study-specific plate counts, organ lists, or dataset-specific rules.
2. **Transparent Seurat underneath.** Every screen documents its parameters (184 entries in `ui/parameter-catalog.R`), shows underlying Seurat functions, links to official Satija Lab tutorials, and exports reproducible R code (`Edit as R`).
3. **Strict environment isolation.**
   - Development & routine tests run inside the locked Docker image (`./dev app`, `./dev test`, `./dev benchmark`) using `renv.lock`.
   - Desktop installers bundle a private R `4.6.2` runtime and package library and ignore host `R_LIBS_USER`, `.Rprofile`, and system R on `PATH`.
   - Optional local AI help runs Ollama strictly on loopback with cloud/telemetry disabled.

---

## Licensing & Third-Party Distribution

- **scRNA Studio source code license:** **MIT License** (`LICENSE` at repo root, plus `License: MIT + file LICENSE` in `analysis/DESCRIPTION` and CRAN-format `analysis/LICENSE`). Chosen to align with `Seurat`, `SeuratObject`, `Shiny`, `bslib`, `ggplot2`, and `Ollama`, and remain one-way compatible with all copyleft dependencies in the installer bundle.
- **Bundled third-party components (verified against locked library of 127 R packages):**
  - **R runtime (`4.6.2`):** `GPL-2 | GPL-3`
  - **Core permissive R packages (MIT, Apache-2.0, BSD, Artistic-2.0, BSL-1.0):** includes `Seurat`, `SeuratObject`, `shiny`, `bslib`, `DT`, `ggplot2`, `purrr`, `tidyr`, `hdf5r` (Apache-2.0), `stringi` (BSD/ICU), and `Rtsne` (**4-clause BSD** — preserve attribution notice)
  - **Weak copyleft R packages:** `globals`, `parallelly` (`LGPL >= 2.1`); `data.table`, `RSpectra` (`MPL-2.0`); `spam` (`LGPL-2 | BSD-3-Clause`)
  - **Strong copyleft R packages:** includes `Matrix`, `shinyFiles`, `igraph`, `Rcpp`, `httpuv`, `htmltools` (`GPL >= 2`); `cowplot`, `pls`, `ggridges` (`GPL-2`); `presto`, `uwot`, `irlba`, `sctransform`, `RANN`, `RcppHNSW`, `scattermore` (`GPL-3` / `GPL >= 3`)
  - **Network copyleft R package:** `dqrng` (**AGPL-3**, transitive dependency of `Seurat` via `uwot`). For local desktop use, AGPL-3 adds no duties beyond standard GPL-3 source availability; keeping this repository public satisfies AGPL-3's network-interaction source requirement if anyone deploys scRNA Studio as a hosted web service.
  - **Ollama (`v0.40.21`) & `llama.cpp`:** `MIT` (installer scripts already fetch Ollama's `LICENSE` and extract `*_LICENSE`/`*_NOTICE` files)
  - **PBMC 3k demo dataset (`demo/pbmc3k/`):** `CC BY 4.0` (10x Genomics attribution in `demo/README.md`)
  - **Linux AppImage and Debian package bundled system libraries (Ubuntu 22.04):** standard FOSS (`GPL`/`LGPL`/`MIT`/`BSD`/`Apache`)
- **Distribution obligations for compiled desktop installers (`.deb`, `.AppImage`, `.pkg`, `.exe`):**
  1. Bundle both the root `LICENSE` (MIT) and a `THIRD_PARTY_LICENSES.md` notices file into **all** installers (Linux `/usr/share/doc/scrna-studio/` & AppImage root, macOS `.app/Contents/Resources/`, Windows install dir).
  2. Preserve per-package `DESCRIPTION`/`LICENSE` files inside the private R library (already retained by `packaging/restore.R`) and `demo/README.md` (`CC BY 4.0` attribution).
  3. Document corresponding-source pointers inside `THIRD_PARTY_LICENSES.md` for all bundled copyleft binaries: this GitHub repository + `renv.lock`, CRAN snapshot `2026-12-10` (`p3m.dev` / CRAN archive), Posit/CRAN R `4.6.2` source tarball, Ollama `v0.40.21` tag, and Ubuntu `22.04` source packages.

---

## Current Baseline (Implemented)

- **Analysis engine (`analysis/` — `scRNAStudio` v0.1.0):** 40 exported functions, all with `.Rd` manuals in `analysis/man/`. Supports 10x folders, multi-sample parent folders, `.h5`, CSV/TSV count tables, and matrix/Seurat `.rds`; barcode-to-well renaming; QC metrics & side-by-side filter comparison; post-QC Cell & Metadata Filtering (with Human/Mouse gene presets); Gene Counts; Population Gating (`AND`/`OR`/`NOT` + target panels); Plots & custom `N × M` Dot Plots; PCA/UMAP/Clustering + Cell Cycle + Markers (with fast Wilcoxon via `presto`) + Cluster Labeling; CCA/RPCA integration, reference label transfer, pseudobulk differential expression; atomic `.rds` project checkpoints.
- **Guided Studio UI (`ui/`, `www/`, `app.R`):**
  - Persistent top project bar (live cell/gene counts, active QC/filter pills, LAN/Local toggle, Save/Export, Light/Dark theme, Quit in desktop mode).
  - Numbered core pipeline sidebar (`1. Data & Metadata` → `2. Quality Control` → `3. Cell & Metadata Filtering` → `4. Clustering & Markers`), Quick Exploration (`Gene Counts`, `Population Gating`, `Plots & Dot Plots`), Add-ons (`Reference Integration`), `R Code`, and 5-tab `Guide & Reference` (including 16-slide interactive onboarding deck and printable handout).
  - Interactive Plate Designer (`ui/plate-editor.R`): click/drag/Shift-click/row-col selection, linear & rectangular range syntax (`A1:D6`, `H13:P20`), color-coded plate map (categorical, numeric, completeness, QC preview), multi-attribute assignment, Sample Profiles ("paintbrushes"), 25 suggested metadata chips, undo/redo, and downstream-reset confirmation.
  - Persistent local `R Code` worker, `Edit as R` round-tripping, and optional hardware-aware local Ollama AI assistant.
- **Verification & Linux packaging:**
  - The Docker development image includes pinned Ollama 0.40.21. `./dev app` starts it on demand in **Local AI Help**. `./dev r` shares the same models. `./dev test` verifies startup with networking disabled, cloud disabled and an empty model directory.
  - Offline smoke suite (`./dev test`), PBMC 3k benchmark (`./dev benchmark`), and PBMC 1k integration benchmark (`./dev benchmark-integration`) pass.
  - GitHub Actions CI workflow (`.github/workflows/development.yml`) runs `./dev test` on push/PR.
  - Both x86-64 Linux packages build on Ubuntu 22.04. The same `.deb` and `.AppImage` passed offline checks on Ubuntu 22.04 and 24.04, including plot text and bundled Ollama startup (`packaging/linux/Dockerfile`). Windows x64 and macOS (arm64/x86-64) installer workflows are configured in `.github/workflows/installers.yml` and `.github/workflows/native-installer.yml`. macOS 14 is the deployment target. The workflow tests on macOS 15.

---

## Phase 1 — Pre-Release Bug Fixes & Polish

Fix concrete bugs discovered in the pre-release audit before tagging `v0.1.0`:

- [x] **Critical — Add `use_pop_exclude` to parameter catalog:** `inherited_population_exclude_ui()` (`ui/query-controls.R:80`) calls `guided_checkbox(ns("use_pop_exclude"), ...)` without an entry in `ui/parameter-catalog.R`, causing a crash on 5 screens whenever Population Gating has any well/metadata discard rule. Add catalog entry + regression test in `tests/smoke.R`.
- [x] **High — Render QC status alert:** `ui/quality-control.R:150` outputs `status_alert` in the UI, but `output$status_alert` is never defined while `output$status` is hidden. Wire `output$status_alert` as a styled Bootstrap alert banner.
- [x] **Medium — Scope Help search & improve Parameter Reference labels:**
  - Restrict `#studio-help-search` in `www/studio.js:432-446` to `.studio-help-parameters .studio-help-entry` so searching parameters does not hide items in the *Troubleshooting & FAQ* tab.
  - Display human-friendly parameter labels instead of raw internal keys (`gsub("_", " ", key)`) in `ui/workspace.R:243`.
- [x] **Medium — Plate Designer fixes (`ui/plate-editor.R`):**
  - Replace the 500-cell truncation (`head(..., 500L)` at `:488`) with server-side `selectizeInput` for non-plate datasets, and sync the selected count on the assign button (`:839`).
  - Fix Sample Profile loading when the profile adds new metadata fields (`:995-1007`) so values aren't dropped during re-render; persist profiles in project checkpoints and clear on project switch; allow deleting/renaming profiles.
  - Avoid `make.names()` ID collisions (`"Plate 1"` vs `"Plate-1"`).
- [x] **Medium — Home & PBMC Demo Step 5 completion:** Include `!is.null(bubble_plot())` alongside `!is.null(plot())` in `app.R:101, 143` so creating a Dot Plot marks Step 5 complete.
- [x] **Medium — Local AI modal speed & prompt-chip race:** Reuse cached hardware detection instead of calling `detect_local_hardware()` synchronously inside `local_help_ui()` (`ui/local-help.R:3`), and pass starter prompt text cleanly via Shiny rather than a `180ms` `setTimeout` (`www/studio.js:164-177`).
- [x] **Low — Consistency & cleanup:**
  - Add linear tick labels to log10 QC histograms in `ui/reference-integration.R:236-259` (matching `ui/quality-control.R`).
  - Fix `cell-filter.R:416` gene preview table when `exclude_layer` and `require_layer` differ; show `output$status` cleanly.
  - Call `exclusions$reset()` in `reset_clustering` (`ui/clustering.R:90-97`) and `reset_integration` (`ui/reference-integration.R:131-141`).
  - Style remaining plain-text status/error outputs (`ui/gene-counts.R:35`, `ui/r-code.R:13-16, 39`, `ui/qc-comparison.R:21`).
  - Clean up `ui/network.R:205` tautology (`if (...) TRUE else TRUE`) and `analysis/man/*.Rd` backticks (`\code{}`).
  - Add `stats`, `utils`, `methods`, `tools` to `analysis/DESCRIPTION` `Imports` so `R CMD check` passes cleanly.

---

## Phase 2 — Better README & Synchronized Documentation

- [x] **Rewrite `README.md`** into a clear, visual, scannable landing page:
  - Concise overview, feature highlights, and screenshots (Home pipeline, Plate Designer, QC comparison, UMAP/Markers, Dot Plot).
  - **Quick Start** comparison: Desktop Installers (Windows / macOS / Linux) vs. Docker (`./dev app`) vs. Native R (`Rscript run-app.R`).
  - **Workflow Guide** matching current UI labels (`1. Data & Metadata`, `2. Quality Control`, `3. Cell & Metadata Filtering`, `4. Clustering & Markers`, `Gene Counts`, `Population Gating`, `Plots & Dot Plots`, `Reference Integration` add-on, `R Code`, `Guide & Reference`).
  - Dedicated sections for **Interactive Plate Designer**, **Local Network (LAN) Access** (GUI toggle, `--lan`, firewall & restart notes), **Local AI Help**, **Onboarding Slides & Analysis Guide**, **Development / Benchmarks / Architecture**, and **License & Third-Party Notices**.
- [x] **Sync `ANALYSIS_GUIDE.md`, `www/analysis-guide.md`, and `www/guide-slides.html`:**
  - Remove inaccurate claims of unimplemented Integration features (`TransferData` label projection and automatic case-folding toggle in `ANALYSIS_GUIDE.md:133` & `www/guide-slides.html:789, 795`) until implemented in v0.2.
  - Fix slide count references (`15-slide` → `16-slide`), deduplicate "Step 5" headings (Publication Figures vs. Integration), and fix inverted QC wording in `ANALYSIS_GUIDE.md:153`.

---

## Phase 3 — Licensing (MIT), Git & Cross-Platform CI Release

- [x] **Apply MIT license & third-party notices:**
  - Add root `LICENSE` (MIT).
  - Replace placeholder `analysis/LICENSE` (CRAN `YEAR` / `COPYRIGHT HOLDER` format) and update `analysis/DESCRIPTION` (`License: MIT + file LICENSE` + real author/maintainer email).
  - Create `THIRD_PARTY_LICENSES.md` covering R (`GPL-2 | GPL-3`), bundled CRAN packages (including `Rtsne` 4-clause BSD, `presto` GPL-3, GPL/LGPL/MPL packages, and `dqrng` AGPL-3), Ollama (`MIT`), PBMC 3k (`CC BY 4.0`), Ubuntu 22.04 shared libraries, and corresponding-source links.
  - Update `packaging/linux/Dockerfile`, `packaging/macos/build`, `packaging/windows/build.ps1`, and `.dockerignore` to bundle both `LICENSE` and `THIRD_PARTY_LICENSES.md` into all desktop installers (replacing the placeholder copyright copy in `packaging/linux/Dockerfile`).
- [ ] **Harden installer CI (`.github/workflows/installers.yml`, `packaging/`):**
  - [x] [Desktop installers run 48869657595](https://github.com/rustlluk/scRNA-Studio/actions/runs/48869657595) passed on `00f926a` with the rename and `presto` 1.1.0. Ubuntu and fresh-runner Windows x64, macOS Apple Silicon and Intel verification passed. Publication was skipped.
  - [x] Check the five expected versioned filenames and reject empty or missing packages on both manual and tag runs. Exclude intermediate candidates and save `installer-checksums`. The local workflow check passed valid branch and tag fixtures and rejected mismatches.
  - [ ] Run **Desktop installers** on the updated release commit and verify the checksum artifact with the five installers.
  - [x] Derive version from `analysis/DESCRIPTION` instead of hardcoding `0.1.0` across 8+ files.
  - [x] Add a GitHub Release creation/upload job on `v*` tags.
  - [x] Upgrade macOS R installer checksum in `packaging/macos/build` from SHA-1 to SHA-256 (plus fixed CRAN `sonoma-arm64/base` and `big-sur-x86_64/base` URLs) and clean up `$stage` in `packaging/windows/build.ps1`.
  - [x] Document unsigned installer verification, Gatekeeper and SmartScreen in the README, website and pilot checklist.

---

## Phase 3.5 — Gene Alias & CD-Nomenclature Suggestions (Before Phase 4)

- [x] **Offline gene alias / CD-marker & protein-name resolver (`ui/query-controls.R`, `analysis/`):**
  - Bundled lightweight, offline HGNC/MGI alias mapping (`analysis/inst/extdata/gene-aliases.tsv.gz`, reproducible via `tools/build-gene-aliases.R`, zero runtime network calls) covering:
    - **CD nomenclature & FACS markers:** e.g., `CD62L` → `SELL`/`Sell`, `CD45` / `CD45RA` / `B220` → `PTPRC`/`Ptprc`, `CD127` → `IL7R`/`Il7r`, `CD25` → `IL2RA`/`Il2ra`, `CD11b` → `ITGAM`/`Itgam`, `CD11c` → `ITGAX`/`Itgax`, `CD49d` → `ITGA4`/`Itga4`, `CD29` → `ITGB1`/`Itgb1`, `PD-1` → `PDCD1`/`Pdcd1`, `PD-L1` → `CD274`/`Cd274`.
    - **Common protein / receptor names:** e.g., `Integrin alpha4` / `Integrin alpha-4` / `VLA-4` → `ITGA4`/`Itga4`, `L-selectin` → `SELL`/`Sell`, `E-cadherin` → `CDH1`/`Cdh1`, `EpCAM` → `EPCAM`/`Epcam`, etc.
  - Surfaced alias matches directly inside **Selectize autocomplete hints** (showing `symbol — aliases` when present in `rownames(counts)`) and in `gene_selector_feedback()` (one-click **Use matching gene symbols**, e.g. `cd62L → Sell`, `Integrin alpha4 → Itga4`, plus `"Possible matches:"` for ambiguous groups like `CD3`), matching detected dataset species casing (`Human` vs. `Mouse`).
  - Handled multi-word protein names (e.g., `Integrin alpha4` vs. whitespace splitting in `parse_gene_list()` and Selectize `splitOn`) cleanly via `scRNAStudio::is_gene_alias_phrase()` without splitting `"Integrin"` and `"alpha4"` into two missing tokens.
  - Added unit and `testServer` regression tests in `tests/smoke.R` (plus automatic Plate Designer range selection as you type and pre-filling editor fields when selecting already-assigned wells).

---

## Phase 3.6 — Local AI Assistant Improvements (Before Phase 4)

Upgrade the offline Ollama assistant (`ui/local-help.R`, `app.R`, `analysis/`) with a **laptop-first, workstation-scalable** architecture: keep prompts tight and fast on CPU / 8–16 GB laptops while scaling smoothly to 16–32+ GB GPU workstations. Treat fine-tuning strictly as a last resort only if dynamic context + offline RAG + modern models fail automated benchmarks.

### 3.6.1 — Dynamic Context Budget & Live Analysis State (`ui/local-help.R`, `app.R`)
- [x] **Fix the 8K context-window overflow & slow CPU prefill in `local_help_context()`:**
  - Stop dumping the entire `studio_parameters` catalog (~30–35 KB / ~7.5K–9K tokens) into every system prompt.
  - Enforce a tight, laptop-friendly context budget (~2,000–3,000 tokens for compact/CPU tiers): send full fields (`label`, `argument`, `default`, `hint`, `detail`, `low_high`, `typical_range`, `when_to_change`) for the active parameter plus only the top 8–12 parameters matching the active workflow and user question.
  - Scale `num_ctx` by hardware tier (`8192` compact/CPU, `16384` standard, `32768` capable/workstation GPU) and raise `num_predict` from `512L` to `1536L`–`2048L` so R scripts and multi-cluster marker explanations are not truncated.
- [x] **Wire live app state from `app.R` into `local_help_server()` (compact, aggregated summaries only):**
  - Accept optional reactive getters (`workspace`, `qc_raw`, `cell_filter`, `qc`, `population`, `clustering`, `integration`, `code_state`, `code_result`) with `NULL` defaults for backward compatibility with `tests/smoke.R`.
  - Inject concise, relevant summaries based on current workflow & state:
    - **Dataset & species:** cell/gene counts, detected species casing (`Human MT-` vs. `Mouse mt-`), and key metadata column category counts (not just column names).
    - **QC & Well/Cell Filtering:** active cutoffs, retained vs. dropped cells/%, and active metadata/gene exclusion rules.
    - **Clustering, Elbow & Markers:** active settings (`nfeatures`, `dims`, `resolution`, cell-cycle mode), top 20 PCA standard deviations (so the assistant can actually interpret the Elbow plot), cluster sizes/labels, and top 8–10 markers per cluster (`gene`, `avg_log2FC`, `pct.1`, `pct.2`, `p_val_adj`).
    - **Integration:** shared-gene count, project vs. reference cell counts, assays & reductions.
    - **R Code session:** live `obj` schema (assays, layers, reductions, metadata columns from `run_studio_code()`) plus the latest R console error/warning when present.
- [x] **Gene-symbol grounding & output validation:**
  - Extract candidate gene/alias tokens from the user's question, resolve them against `rownames(sample$counts)` via `scRNAStudio::resolve_gene_aliases()`, and inject exact verified symbols and `% detected` into the prompt.
  - Validate gene lists parsed by `local_help_gate()` against `rownames(sample$counts)` before applying, flagging any missing or wrong-cased symbols.
  - Check each draft against a loaded dataset. Reject malformed gate fields and conflicting rules after resolving aliases. Shiny tests cover a conflict between CD20 and MS4A1 and the corrected handoff.
- [x] **Focused draft requests.** Limit the system prompt for explicit R and gate drafts to 3,500 characters. Prioritize the R schema or verified symbols and one reference excerpt. Use the same request builder and R block parser in the application and live evaluation. Fast drafts skip tool calls. General questions and deep reasoning retain tools on supported models.
- [x] **Review R drafts before execution.** Parse the first fenced R block, flag syntax errors and older Seurat slot access, and remind users which packages supply `%>%`. Keep the script editable and leave execution to the user.

### 3.6.2 — Offline Curated Knowledge Base & Lightweight Local RAG (`tools/build-ai-kb.R`, `analysis/`)
- [x] **Build a reproducible, zero-network offline knowledge base (`analysis/inst/extdata/ai-kb.rds`):**
  - **`scRNAStudio` API reference:** auto-extracted from `analysis/man/*.Rd` (exact function signatures, arguments, return structures) plus canonical pipeline scripts from `ui/r-code-scripts.R`.
  - **Studio handbook & FAQ:** chunked sections from `ANALYSIS_GUIDE.md` and `ui/workspace.R` FAQ items.
  - **Curated Seurat `6.0.1` (v5/v6) reference & tutorial summaries:** concise, MIT-safe cheatsheets linked to official Satija Lab URLs covering v5/v6 breaking changes (`LayerData(..., layer = "counts"|"data")` vs. deprecated `slot =`, `JoinLayers()`, `FindMarkers` with `presto`, `CellCycleScoring`, `FindIntegrationAnchors`/`IntegrateData`, visualization).
- [x] **Two-tier retrieval:**
  - **Default (laptop-first, zero extra models, pure R):** fast BM25 / TF-IDF lexical retriever with workflow/function-name boosting, injecting the top 4–6 relevant chunks (~1,200–1,800 tokens).
  - **Optional workstation upgrade:** opt-in hybrid search combining BM25 with Ollama `/api/embed` (e.g., `qwen3-embedding:0.6b` or `nomic-embed-text`) via Reciprocal Rank Fusion (RRF).

### 3.6.3 — Modern Model Catalog, Streaming UX, Multi-Turn & Workstation Features (`ui/local-help.R`, `ui/r-code.R`, `ui/clustering.R`)
- [x] **Update `curated_ollama_models()` for modern laptop & workstation tiers:**
  - **Laptop / CPU / 8 GB:** `qwen3.5:4b`, `gemma4:e4b`, `qwen2.5:1.5b` (ultra-light fallback).
  - **12–16 GB laptops / mid-range GPUs:** `qwen3.5:9b`, `gemma4:12b`, `qwen2.5-coder:7b` / `qwen2.5-coder:14b` (fast non-thinking R coding).
  - **Workstations (24–32+ GB VRAM / unified RAM):** `qwen3.8:27b`, `qwen3-coder:30b` (MoE, fast even on 32 GB CPU hosts), `gemma4:26b`.
  - Add a **Fast vs. Deep reasoning** toggle (`think: false` / `true` on hybrid reasoning models) so quick Q&A stays responsive on laptops while R debugging / marker synthesis can use deeper reasoning.
- [x] **Interactive UX & workflow entry points:**
  - **Multi-turn chat** (sliding window of recent turns + Clear/New chat) and **streaming responses** with a Stop/Cancel button instead of blocking silently for up to 120s.
  - Contextual 1-click AI triggers: *"Ask AI to explain/fix R error"* in `ui/r-code.R`, *"Suggest cluster labels from markers"* in `ui/clustering.R`, and *"Suggest QC cutoffs"* in `ui/quality-control.R`.
- [x] **Workstation / capable-model extensions (auto-detected via `/api/show`, graceful fallback on small models):**
  - Read-only Ollama `/api/chat` **tool calling** (`check_genes`, `get_cluster_markers`, `get_group_qc_stats`, `search_studio_docs`) for tool-capable models.
  - Optional **multimodal plot inspection** (attach current Elbow plot, QC histogram, or UMAP PNG to vision-capable models such as `qwen3.5` / `gemma4`).

### 3.6.4 — Automated Local Eval Harness & Last-Resort Fine-Tuning Gate (`tools/eval-local-ai.R`)
- [x] **Build an offline evaluation suite (`tools/eval-local-ai.R`)** covering 30–50 tasks against PBMC 3k and synthetic fixtures:
  - Execution-verified R code `pass@1` (run generated `r` blocks inside `run_studio_code()`), Seurat `6.0.1` API compliance (no deprecated `slot =` hallucinations), population gate JSON/gene-casing validity, and faithfulness to measured dataset stats.
- [x] **Separate offline checks from live evaluation.** The 45 deterministic checks cover fixtures and predefined scripts. Only the four live tasks count toward the model threshold. The harness launches a loopback server unless given an explicit `--port`.
- [x] **Evaluate structured output with recommended models.** On 2026-12-13, `qwen3.5:4b` passed 0/3 R tasks and 1/1 gates. `qwen3.5:9b` passed 1/3 R tasks and 0/1 gates. The 9B dimensions and gate requests both timed out after 180 seconds. Each model scored 1/4 on this CPU host. The earlier `qwen2.5:1.5b` browser chat worked but scored 0/4 with the earlier checks. See [test conditions and scoring](website/src/content/docs/guides/verification.md#local-model-checks).
- [x] **Repeat the live checks with focused prompts.** On 2026-12-13, run the two models sequentially with the same 97-chunk index, fixtures, seed, temperature and 180-second request limit. Both returned the dimensions, cluster sizes, elbow plot and B-cell gate. The 9B model also returned the correct QC medians (4/4). The 4B model used `%>%` without loading its package (3/4). Neither timed out. The evaluator reports timeouts separately from incorrect outputs.
- [ ] **Improve small-model R output.** Test fresh-session package imports and base R alternatives on more examples, including grouped summaries with nonstandard metadata names. Keep the 85% threshold and record timeouts. Four tasks are too few to establish general reliability.
- [x] **Fine-tuning strictly as a last resort (deferred gate; run `./dev eval MODEL` when testing live Ollama weights):**
  - Only pursue a fine-tune if small laptop models (e.g., 4B–9B) still fail the eval harness after 3.6.1–3.6.3 (context + offline RAG + modern models).
  - *Ollama `v0.40.21` packaging constraint:* Ollama removed `ADAPTER` (LoRA) support in `v0.34.1`, so any fine-tune cannot be shipped as a small adapter—it would require training QLoRA on execution-verified `(context + RAG + question) → answer` data, merging into a standalone quantized GGUF (`Q4_K_M`), hosting externally (e.g., `hf.co/...`), and exposing as an optional download.

---

## Phase 3.7 — Expanded Offline scRNA-seq Biology & Gene RAG (Before Phase 4)

Expand the offline RAG knowledge base (`analysis/inst/extdata/ai-kb.rds`, currently 73 chunks covering only Studio API, scripts, guide, FAQ, and Seurat syntax) with curated, MIT-safe single-cell biology and gene knowledge—keeping prompt budgets tight via top-K retrieval.

- [x] **Add curated scRNA-seq conceptual primers (`source = "biology"`) in `tools/build-ai-kb.R`:**
  - Protocol differences: droplet-based (10x Chromium, Drop-seq; UMI counts, 3'/5' bias, empty droplets, doublets) vs. plate-based (Smart-seq2, SORT-seq, CEL-Seq2; full-length vs. UMI, higher gene counts per cell, plate/well effects, empty/control wells) and why QC cutoffs differ.
  - Statistical & analytical fundamentals: count sparsity / dropout, ambient RNA contamination, doublet artifacts, log-normalization vs. library-size variance, highly variable feature selection, PCA variance & Elbow interpretation, UMAP caveats (local topology preserved, global inter-cluster distances not metric), batch effects vs. true biology, and single-cell differential expression pseudoreplication across donors/replicates.
- [x] **Add canonical lineage markers & confounder gene-family guides (`source = "markers"`) in `tools/build-ai-kb.R`:**
  - Human (`UPPERCASE`) and Mouse (`TitleCase`) marker panels across major compartments: Immune / PBMC (CD4/CD8/Treg/naive/memory/exhausted T cells, B cells & plasma cells, NK/ILC, classical/non-classical monocytes, macrophages, cDC1/cDC2/pDC, neutrophils, platelets/megakaryocytes, erythroid/RBC), Epithelial, Fibroblast / Stromal, Endothelial, Neural / Glial, and Proliferating / Cell-cycle states.
  - Technical & confounder gene families: mitochondrial (`MT-`/`mt-`), ribosomal (`RPL`/`RPS`), hemoglobin (`HBB`/`HBA`), dissociation/immediate-early stress (`FOS`, `JUN`, `JUNB`, `HSPA1A`, `ATF3`), sex-linked (`XIST`/`Xist`, `DDX3Y`, `RPS4Y1`, `KDM5D`), IG/TCR variable genes (`IGH`/`IGK`/`IGL`, `TRAC`/`TRBC`), and `MALAT1`.
- [x] **Offline gene-name & description lookup (`tools/build-gene-aliases.R`, `analysis/R/gene-aliases.R`, `ui/local-help.R`):**
  - Extend the compact HGNC/MGI table (built offline from public-domain HGNC/MGI tables) to include concise official full gene names and gene-group labels alongside aliases, keeping the compressed file lightweight.
  - Surface official gene names & descriptions in `check_genes` tool calls and automatic prompt gene-grounding so users can ask *"What is MS4A1?"* or *"What does Sell encode?"* completely offline without inflating BM25 chunk count.
- [x] **Retrieval balancing & verification (`analysis/R/ai-kb.R`, `tests/smoke.R`, `tools/eval-local-ai.R`):**
  - Tune source/intent weighting so R-code questions still prioritize `api`/`script`/`seurat` chunks while biological interpretation questions retrieve `biology`/`markers` chunks.
  - Rebuild `analysis/inst/extdata/ai-kb.rds` and add retrieval & gene-lookup regression tests to `tests/smoke.R` and `tools/eval-local-ai.R`.

---

## Phase 3.8 — First-Class Non-Plate (Droplet / 10x) Workflow & Adaptive UX (Before Phase 4)

The core analysis engine already works natively on non-plate droplet datasets (such as the bundled 10x PBMC 3k demo, `.h5` files, multi-sample 10x parent folders, CSV/TSV, and Seurat `.rds`). Make non-plate workflows feel first-class rather than plate-centric, while keeping 100% compatibility with plate protocols and existing `.rds` checkpoints.

- [x] **Dataset layout detection (`analysis/R/metadata.R`, `ui/import.R`):**
  - Add a lightweight helper (e.g., `is_plate_dataset(sample)`) detecting whether plate coordinates (`well_row`/`well_column` or barcode-to-well mapping) are present.
  - Keep internal `sample$wells` structure and `.rds` checkpoints unchanged for full backward compatibility.
- [x] **Adaptive / plate-neutral UI copy & navigation (`ui/workspace.R`, `app.R`, `ui/import.R`, `ui/cell-filter.R`, `ui/quality-control.R`):**
  - Use clean, universal sidebar & pipeline labels that fit both droplet and plate datasets (e.g., `1. Data & Metadata` instead of `1. Data & Well Assignment`, `3. Cell & Metadata Filtering` instead of `3. Well & Cell Filtering`, `Filter Cells` step card, and adaptive pill text `"Cells filtered"` vs. `"Wells filtered"`).
  - Adapt contextual screen guides, empty states, and button labels (`"Discard cells containing selected genes"`, `"Apply cell filter"`) so droplet users are never prompted to map barcodes to wells unless a barcode mapping table is present or plate mode is chosen.
- [x] **First-class Sample & Batch Metadata Manager for non-plate datasets (`ui/plate-editor.R`, `ui/import.R`):**
  - Replace the `"No plate coordinates detected yet"` fallback banner with a clean **Sample & Batch Metadata** workspace when no plate coordinates exist:
    - Interactive per-`sample` summary table showing cell count and metadata completeness across loaded 10x libraries/samples.
    - One-click selection of one or more samples to assign `subject_id`, `condition`, `tissue`, `treatment`, `timepoint`, `batch`, etc. in bulk (with reusable Sample Profiles and Undo/Redo).
    - Add a **Download sample-sheet CSV template** (`sample, subject_id, condition, tissue, batch`) alongside the per-cell metadata CSV template so multi-sample 10x users don't have to edit 50,000-row spreadsheets.
    - Keep an explicit expandable/switchable link to **Map barcodes to plate wells** for users who have not yet applied a plate barcode table.
- [x] **Tests (`tests/smoke.R`):**
  - Add regression tests verifying multi-sample non-plate 10x folder import, sample-sheet metadata attachment, adaptive UI rendering, and end-to-end QC → Cell Filter → Clustering → Plots without any plate coordinates.

---

## Phase 3.9 — Brand Identity & Cross-Platform App Icon (Before Phase 4)

Replace the placeholder 6-dot SVG (`packaging/linux/scrna-studio.svg`) and missing macOS/Windows/web icons with a cohesive, recognizable icon across every platform.

- [x] **Design master vector icon (`assets/icon/scrna-studio.svg`):**
  - Create a crisp, distinctive scientific app icon representing single-cell RNA-seq (e.g., stylized clustered single-cell UMAP constellation & subtle RNA wave/droplet motif in scRNA Studio's `#5946ce` indigo-violet + teal accent palette) engineered for legibility from `16×16` favicons up to `1024×1024` desktop icons.
- [x] **Reproducible multi-format icon build (`tools/build-icons.py`):**
  - Generate platform assets cleanly from the single master SVG:
    - **Web UI & Onboarding Slides (`www/`, `ui/workspace.R`, `www/guide-slides.html`):** add `www/favicon.svg`, `www/favicon-32.png`, `www/apple-touch-icon.png`, wire `<link rel="icon">` into `studio_ui()` and `guide-slides.html`, and replace the Font Awesome `braille` navbar brand mark with the crisp inline SVG icon.
    - **Linux (`.deb` & `.AppImage`):** update `packaging/linux/scrna-studio.svg`, add `256×256` / `512×512` PNG icons in hicolor icon theme for `.deb`, and ensure `.AppImage` ships `.DirIcon` + `scrna-studio.svg`.
    - **macOS (`.pkg` / `.app`):** generate `packaging/macos/scrna-studio.icns`, copy into `scRNA Studio.app/Contents/Resources/` in `packaging/macos/build`, and register `CFBundleIconFile` in `packaging/macos/Info.plist`.
    - **Windows (`.exe` installer & Start Menu shortcut):** generate multi-resolution `packaging/windows/scrna-studio.ico` (`16`–`256px`), bundle in `packaging/windows/build.ps1`, and wire `SetupIconFile` + shortcut `IconFilename` in `packaging/windows/scrna-studio.iss`.
    - **Website & README:** export clean SVG/PNG logo and OpenGraph social card assets for the Astro site.

---

## Phase 3.10 — Modifiable Plots & Editable Pure-`ggplot2` R Code (Before Phase 4)

Make plots genuinely publication-ready and easy to modify both directly in the GUI and via transparent, editable `ggplot2` R code (superseding the deferred `v0.2` non-dot plot bullet).

- [x] **Transparent, editable pure-`ggplot2` code in `Edit as R` (`ui/r-code-scripts.R`, `ui/bubble-plots.R`, `ui/plots.R`):**
  - Upgrade Dot Plot **Edit as R** so it computes `result <- scRNAStudio::bubble_plot_data(...)` and then emits **explicit, readable `ggplot2` code** (`ggplot(plot_df, aes(...)) + geom_point(...) + scale_color_...() + scale_size_...() + theme_...() + labs(...)`) instead of calling the opaque `scRNAStudio::plot_expression_bubbles()` wrapper—making every aesthetic, font, annotation, facet, and color scale directly editable in `R Code` (or via Local AI).
  - Wire **Edit as R** onto all 5 non-dot chart types in `ui/plots.R` (Histogram, Violin, Box, Scatter, Cell-count Bar), generating self-contained, editable `ggplot2` scripts from the prepared cell table.
- [x] **Rich interactive customization for Dot / Bubble Plots (`ui/bubble-plots.R`, `analysis/R/bubble-figure.R`):**
  - Keep data aggregation (`bubble_plot_data()`) decoupled from figure styling so visual tweaks update immediately without recomputing expression matrices.
  - **Expression scaling & ordering:** add optional **Z-score scaling per gene** (alongside raw mean expression), plus independent gene/group ordering (input order, hierarchical clustering of groups and/or genes).
  - **Expanded color palettes:** add publication palettes beyond 3 Viridis options—Viridis/Plasma/Magma/Cividis/Mako/Rocket, sequential scRNA classics (LightGrey → Blue, LightGrey → Red), diverging Blue–White–Red (paired with Z-score / midpoint controls), and optional custom low/mid/high hex colors.
  - **Typography, geometry & export:** add editable plot title, subtitle, X/Y/color/size legend titles, theme selector (`Minimal`, `Classic`, `BW`, `Linedraw`), dot stroke/outline toggle, x-axis label angle (`0°` / `45°` / `90°`), legend position (`right`, `bottom`, `top`, `none`), and explicit **Export Width / Height (in) & DPI** inputs.
- [x] **Interactive customization for non-dot plots (`ui/plots.R`, `analysis/R/cell-plots.R`):**
  - Add a collapsible **Appearance & Export** panel for Histogram, Violin, Box, Scatter, and Bar charts: title/subtitle/axis labels, theme, fill/palette selector, legend position, export width/height/DPI, plus chart-specific options (histogram bins & log10 axis toggle; violin/box jitter points & inner boxplot toggle; scatter point size, transparency/alpha, and optional continuous color-by-gene; bar counts vs. percentage/proportion).
- [x] **Catalog & tests (`ui/parameter-catalog.R`, `tests/bubble-plots.R`, `tests/smoke.R`):**
  - Document all new plot controls in `ui/parameter-catalog.R`, verify exported `Edit as R` `ggplot2` scripts execute cleanly in `run_studio_code()`, and add regression tests for Z-scoring, custom palettes, themes, and non-dot plot customization.

---

## Phase 3.11 — Project Website with Free Astro Template on GitHub Pages (Before Phase 4)

Build a fast, modern, zero-backend static project website hosted directly from GitHub Pages (`https://rustlluk.github.io/scRNA-Studio/`).

- [x] **Select & scaffold free MIT Astro template (`website/`):**
  - Use **Astro + Starlight** (`withastro/starlight`, MIT) with a custom product landing page (`src/pages/index.astro`) and optional **Starlight Nova** theme (`ocavue/starlight-theme-nova`, MIT)—or **ScrewFast** (`mearashadowfax/ScrewFast`, MIT, `monolingual-site` branch)—providing both a high-impact landing page and searchable documentation in one static repo aligned with scRNA Studio's MIT license and `#5946ce` indigo-violet palette.
  - Keep the website isolated in `website/` and exclude `website/` from `.dockerignore` and desktop installer packaging scripts so it adds zero weight to the R runtime or installers.
- [x] **Configure GitHub Pages CI/CD (`.github/workflows/pages.yml`, `website/astro.config.mjs`):**
  - Set `site: 'https://rustlluk.github.io'` and `base: '/scRNA-Studio'` in `astro.config.mjs` so all routes, icons, and screenshot assets resolve cleanly on GitHub Pages and local `npm run dev`.
  - Add `.github/workflows/pages.yml` using `withastro/action` + `actions/deploy-pages` to build and deploy automatically on push to `main` (plus `workflow_dispatch`).
- [ ] **Verify public deployment.** Include `website/` and `.github/workflows/pages.yml` in the release branch. Confirm the Pages source, custom-domain redirect, home page, installation guide and platform tabs on the public site. On 2026-12-13 both Pages URLs redirected to `lukasrustler.cz/scRNA-Studio/` and its installation path, returning HTTP 404. The repository is private and no published release was listed. The local build and unsigned installer tabs passed.
- [x] **Build landing page, documentation, examples & screenshot gallery:**
  - **Home / Landing page (`/`):** Hero with the new scRNA Studio icon/logo, clear value proposition, platform cards linking to installation instructions and release access (Windows `.exe`, macOS Apple Silicon/Intel `.pkg`, Ubuntu `.deb`, Linux `.AppImage`) + Docker/Native R quick-start, interactive screenshot showcase (`home-pipeline.png`, `plate-designer.png`, `qc-comparison.png`, `umap-markers.png`, `dot-plot.png`, refreshed after Phases 3.8–3.10), feature highlights (*Droplet & Plate Ready*, *Transparent Seurat & Editable ggplot2*, *100% Local & Private + Offline Ollama AI*, *LAN Workstation Mode*), and MIT license / attribution footer.
  - **Examples & Guides (Starlight docs with built-in Pagefind search & Light/Dark mode):**
    - *Installation & Quick Start* (Windows SmartScreen & macOS Gatekeeper notes, Docker, LAN setup).
    - *Example 1 — PBMC 3k Droplet Walkthrough* (10x import → QC comparison → UMAP & markers → editable Dot Plot).
    - *Example 2 — Plate-Based scRNA-seq Walkthrough* (barcode-to-well mapping → Interactive Plate Designer → QC plate maps → well filtering).
    - *Example 3 — Customizing Figures & R Code* (appearance controls, pure `ggplot2` export, persistent `R Code` workspace, Local AI help).
    - *Analysis Handbook & FAQ* (synced from `ANALYSIS_GUIDE.md` and `README.md`).
    - [Verification & Release Checks](website/src/content/docs/guides/verification.md) covers reproducibility, local model checks, browser tests and installer hashes.

---

## Phase 3.12 — On-demand CUDA for Local AI Help

**Implemented (Linux verified offline; pending Windows/macOS CI run and live NVIDIA hardware acceptance checks).** Keep Ollama, CPU support and Vulkan in the Linux and Windows installers. Offer one matching CUDA download when a user first enables **Local AI Help**. Launching Studio and running Seurat analyses work offline without downloading GPU files. Keep the existing macOS behavior, with Metal on Apple Silicon and CPU on Intel.

### What stays on the computer

Studio downloads and unpacks the libraries into a private folder for the user running Studio. It combines them there with a copy of the bundled Ollama runtime and preserves Ollama's expected library layout. The original AppImage and installed application files stay unchanged.

| Platform | Per-user location |
| --- | --- |
| Linux AppImage and Ubuntu package | `$XDG_DATA_HOME/scRNAStudio/ollama/` (default `~/.local/share/scRNAStudio/ollama/`) |
| Windows x64 | `%LOCALAPPDATA%\scRNAStudio\ollama\` |
| macOS | No CUDA download |

The optional download needs no administrator privileges, system-wide CUDA toolkit, driver installation, permanent `PATH` changes or system service. NVIDIA acceleration still requires an existing compatible driver. Studio starts its own loopback-only Ollama process and leaves any separate Ollama installation alone.

These files persist across restarts and can remain after deleting the AppImage. Moving the AppImage alone to another computer leaves the downloaded libraries behind. In LAN mode, the files and GPU belong to the machine running Studio. AI models remain separate, so removing GPU support preserves models and projects.

### User experience

1. When the user selects **Enable local AI help**, check for a compatible private runtime first. Reuse it offline without contacting GitHub.
2. If GPU support is missing, check each NVIDIA GPU's compute capability and driver version. Prefer CUDA 13 when supported and offer CUDA 12 for compatible older configurations. Skip the prompt if neither applies. Keep bundled Vulkan available where supported and retain CPU fallback.
3. Show the detected GPU, download size and required free space. Offer **Download and enable GPU** and **Continue with CPU**, with an option to remember the choice. Keep the model download separate.
4. Download in the background with progress, cancel and retry controls. Keep the rest of Studio usable. On failure, explain the issue and offer CPU mode.
5. After a reply, show the model placement reported by Ollama. Add controls to retry setup, change the remembered preference and **Remove GPU acceleration files**.

### Implementation order

- [x] **Prove the private runtime works first.** Assembled a versioned directory (`v0.40.21-cuda13`) with the bundled executable, helpers, private Linux `lib/` dependencies (`libstdc++.so.6`, `libgcc_s.so.1`, `libgomp.so.1`), and one CUDA backend. Verified library discovery on Linux in paths with spaces, confirmed the runtime starts cleanly after restarting the AppImage at a fresh extract point (`--appimage-extract-and-run`), and preserved explicit `SCRNA_STUDIO_OLLAMA` overrides.
- [x] **Split the release packages.** Updated `packaging/bundle-ollama`, `packaging/linux/Dockerfile`, `packaging/linux/build-packages`, `packaging/windows/build.ps1`, `packaging/CUDA_NOTICE.txt`, and `.github/workflows/{installers,native-installer}.yml` to keep CPU + Vulkan in the base installers and produce four optional CUDA 12/13 archives preserving Linux symlinks, Windows DLL dependencies, and third-party notices.
- [x] **Verify and publish the downloads.** Embedded build-time `ollama/cuda-manifest.json` (version, platform, filename, byte size, unpacked size, SHA-256 digest, driver/compute-cap rules) into Linux and Windows installers. Updated `packaging/smoke.R`, `packaging/linux/verify`, `packaging/windows/verify.ps1`, and `.github/workflows/installers.yml` to validate all five installers and four CUDA archives, include all nine in `SHA256SUMS.txt`, and keep the website's main download list limited to the five installers.
- [x] **Implement setup in Local AI Help.** Extended `nvidia-smi` detection (`compute_cap`, `driver_version`), eligibility selection (`select_cuda_backend`), disk-space checks, atomic locking (`setup.lock`), background download with progress/cancel/retry, pinned SHA-256 verification before extraction, traversal-safe extraction, and runtime validation in `ui/local-help.R`, with regression tests in `tests/smoke.R`.
- [x] **Handle updates and removal.** Reuses matching private runtimes across compatible Studio upgrades, prompts before downloading a replacement when Ollama version or archive digest changes, cleans up stale staging directories and obsolete versions when unused, and removes GPU files while preserving AI models and projects.
- [x] **Update documentation.** Updated `README.md`, `THIRD_PARTY_LICENSES.md`, `docs/releases/v0.1.0.md`, `packaging/ACCEPTANCE.md`, and website docs (`installation.mdx`, `local-ai.mdx`, `verification.md`).

### Measured sizes & targets

Linux split packages built and verified on Ubuntu 22.04 and 24.04 measure **274 MiB** for the AppImage (down from 2.11 GB) and **263 MiB** for the `.deb` (down from 1.99 GB). Measure the Windows installer after the next **Desktop installers** CI run.

| Optional download | Linux x86-64 (measured) | Windows x64 (estimate) |
| --- | ---: | ---: |
| CUDA 12 | 1.05 GiB (1,128,782,057 B) | ~1.03 GB |
| CUDA 13 | 792 MiB (830,300,316 B) | ~670 MB |

### Acceptance checks

- [ ] Verify offline startup on Ubuntu 22.04 and 24.04 with both Linux formats (**verified**), and on Windows without a separate Ollama installation (**pending Windows run**). Confirm CPU-only machines skip CUDA setup (**verified on Linux**).
- [x] On `icub_ws` (`2x Quadro RTX 5000`, CC `7.5`, driver `580.196.07`), downloaded only CUDA 13 into a path with spaces and reproduced the bundled build's exact result with `gemma4:12b` at a 32,768-token context (`49/49` layers offloaded to GPU, `9,594 MiB` in `nvidia-smi`, `/api/ps` reported `GPU`, reply in 5.5s, and `/proc/<pid>/maps` confirmed `libggml-cuda.so`, `libcudart.so.13.0.96`, `libcublas.so.13.1.1.3`, and `libcublasLt.so.13.1.1.3` loaded from Studio's private directory).
- [ ] Test CUDA 12 on compatible older hardware and run a real NVIDIA chat on Windows. Verify macOS Metal and Intel CPU behavior remain unchanged.
- [x] Restarted the AppImage offline at a fresh extract point with existing `gemma4:12b`. Verified cancellation, interrupted/truncated download, insufficient disk space, bad SHA-256 checksum, incompatible Ollama version update (`needs_update = TRUE`), CPU/Vulkan fallback, and retry on `icub_ws`.
- [x] Removed GPU support on `icub_ws` and verified `~/.ollama/models` (`9 blobs`), projects, NVIDIA drivers, system settings, and the live separate `/usr/lib/ollama/llama-server` (`PID 5187`) remained completely intact while Studio fell back to its bundled CPU/Vulkan Ollama.

---

## Phase 4 — Clean-Machine Usability Pilot & `v0.1.0` Release

- [x] **Local release checks (2026-12-16).** The R package check, Docker smoke suite, both Seurat benchmarks, app and website Chromium checks, and offline Ubuntu package and AppImage verification passed. The release script passed local fixtures for new and existing tags, manual runs and invalid artifacts. Publication was simulated. All 45 offline AI checks passed. The optional [Gemma evaluation](website/src/content/docs/guides/verification.md#results-on-2026-12-16) improved from 3/4 to 4/4 after the system prompt update. The original run missed the requested column name for cluster counts.
- [x] **Local release checks (2026-12-13).** `R CMD check --no-manual` returned OK. Studio smoke tests, all 45 offline AI checks, the Chromium app and website checks, and offline installation tests for the Ubuntu package and AppImage passed. Both installers started the bundled Ollama runtime.
- [x] **Integration repeatability.** Seurat 6.0.1 used an unseeded `future_mapply` when mapping a single query quietly. Run the serial mapping path inside the seeded scope. With undeclared future RNG treated as an error, the PBMC benchmark passed two runs from different initial random states, restored the caller’s state, and matched direct Seurat (3,190 cells and 11 clusters).
- [ ] Execute [`packaging/ACCEPTANCE.md`](packaging/ACCEPTANCE.md) with a non-coding researcher on clean Windows, macOS 14/15, and Ubuntu 22.04/24.04 machines (no preinstalled R/RStudio, offline after install, plus AppImage path-with-spaces and `--appimage-extract-and-run` checks).
- [ ] Address pilot feedback and tag `v0.1.0`.
- [ ] After publication, check the website’s GitHub Releases link and verify all five downloads against `SHA256SUMS.txt`. The public latest-release URL returned 404 during the pre-release check.

**Release criterion:** A researcher without R experience can install scRNA Studio on a clean computer, follow the built-in pipeline, tooltips, and guide to load count matrices and plate/sample metadata, compare and apply QC and well/cell filters, explore gene counts, population gates, and dot plots, run clustering and marker annotation, integrate datasets, and export publication figures and reproducible R scripts—with optional offline Ollama assistance.

---

## Phase 5 — Post-`v0.1.0` Roadmap (`v0.2+`)

Prioritize based on researcher feedback after `v0.1.0`:

### `v0.2` — Next Guided Seurat Workflows
- [x] **SCTransform normalization** (`Seurat::SCTransform`) alongside `LogNormalize` (with retained log-normalized RNA layer for cell-cycle scoring and RNA visualizations).
- [x] **Multi-batch layer integration & RPCA anchors** via `Seurat::IntegrateLayers` (`CCAIntegration` / `RPCAIntegration`) in Clustering and `CCA` / `RPCA` anchor selector in Reference Integration (Harmony remains optional if added to `renv.lock` later).
- [x] **Reference label transfer & query mapping** (`Seurat::FindTransferAnchors`, `MapQuery`, fallback `TransferData`) with projected UMAP, confidence summary, CSV export, and 1-click **Attach predicted labels to project metadata**.
- [x] **Pseudobulk differential expression across conditions** (`Seurat::AggregateExpression` + per-replicate log2-CPM Welch t-test / Wilcoxon + BH FDR + interactive volcano plot & `Edit as R`).
- [x] **Declarative workflow catalog** driving Home's *Choose an analysis* cards (including `1. Data & Metadata`, `3. Cell & Metadata Filtering`, and `Pseudobulk DE` cards) with live `Needs data` / `Needs clustering` / `Ready` / `Planned` states.
- [ ] **Cell hashing / demultiplexing** (`Seurat::HTODemux`).

### `v0.2` — Power-User & Testing Enhancements
- [x] **Headless Chromium smoke tests** in `tests/browser/` cover barcode mapping, plate brushing, Shift-click, both range modes, help search and FAQ isolation, plot cards and the Docker network modal. Run them in development CI and check the Markdown handbook copies match.
- [x] Include `bslib`, `future`, `curl`, `commonmark`, `evaluate`, `processx`, `withr`, `httpuv`, `later`, `jsonlite` explicitly in `tools/lock.R`. All ten were already in the 127-package lockfile.

### `v0.3+` — Specialist Workflows
- Multimodal assays (CITE-seq RNA + protein WNN, chromatin/ATAC).
- Spatial transcriptomics (Visium / tissue coordinates & image overlays).
- Perturbation screens (`Mixscape`).
- Large-scale datasets (`SketchData` / on-disk `BPCells` matrices).
