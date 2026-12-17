<p align="center">
  <img src="assets/icon/scrna-studio.svg" alt="scRNA Studio icon" width="96" height="96" />
</p>

<h1 align="center">scRNA Studio</h1>

<p align="center">
  <strong>Local, privacy-preserving single-cell &amp; plate-based RNA-seq analysis — powered by standard Seurat, editable ggplot2, and offline AI help.</strong><br/>
  <a href="https://github.com/rustlluk/scRNA-Studio/releases/latest"><strong>Download latest release</strong></a> ·
  <a href="https://rustlluk.github.io/scRNA-Studio/"><strong>Documentation</strong></a> ·
  <a href="website/src/content/docs/guides/verification.md"><strong>Verification guide</strong></a> ·
  <a href="#1-desktop-installers-windows-macos-linux"><strong>Installation</strong></a> ·
  <a href="ANALYSIS_GUIDE.md"><strong>Analysis Handbook</strong></a> ·
  <a href="packaging/ACCEPTANCE.md"><strong>Desktop checklist</strong></a>
</p>

> **scRNA Studio is in beta.** To report a bug or share feedback, [open a GitHub issue](https://github.com/rustlluk/scRNA-Studio/issues/new) or email the admin at [lukas.rustler@fel.cvut.cz](mailto:lukas.rustler@fel.cvut.cz).

**scRNA Studio** is a local, point-and-click R Shiny desktop and workstation workspace for **both droplet-based (10x Chromium, Drop-seq, `.h5`, multi-sample directories) and plate-based (SORT-seq, Smart-seq2, MARS-seq) scRNA-seq**, built on standard [`Seurat`](https://satijalab.org/seurat/) (`6.0.1`), `sctransform`, `presto` (`1.1.0`), `ggplot2`, and `Shiny` (`1.15.0`) on pinned `R 4.6.2`.

![scRNA Studio Home and Guided Analysis Pipeline](docs/screenshots/home-pipeline.png)

## Highlights

- **Droplet & plate first-class support** — Load single or multi-sample 10x folders, `.h5`, `.csv`/`.tsv`, or Seurat `.rds`. Automatically adapts between **Sample & Cell Metadata** (sample-sheet CSV templates & per-library annotation) for droplet datasets and the **Interactive Plate Designer** (brush, Shift+Click, linear/rectangular ranges `A1:A12`, `H13:P20`, reusable Sample Profiles) for 96/384-well plates.
- **Seurat discovery & comparison workflows** — Run `LogNormalize` or **`SCTransform`**, align multi-sample datasets with Seurat v5 **`IntegrateLayers()` (`CCA` / `RPCA`)**, discover fast `presto` cluster markers, and run replicate-level **Pseudobulk DE** (`AggregateExpression()` + Welch t-test / Wilcoxon + BH FDR + volcano plot) to avoid single-cell pseudoreplication.
- **Reference integration & label transfer** — Compare project vs. reference QC side-by-side, align with **CCA or faster RPCA anchors**, or project query cells onto a labeled reference with **`FindTransferAnchors()` + `MapQuery()` / `TransferData()`** and attach `predicted_label` & `prediction_score` directly to project metadata in one click.
- **Modifiable publication figures & pure-`ggplot2` R export** — Customize **Dot Plots** (per-gene Z-scores, diverging/custom hex palettes, dot borders, gene & group clustering, themes, axis angles, legend placement) and **Violin / Box / Scatter / Histogram / Bar** charts live, export PNG (`150`/`300`/`600` DPI) & vector PDF/SVG, or click **Edit as R** for clean, self-contained `ggplot2` scripts.
- **Private by default + offline scRNA-seq AI help** — Runs 100% locally with bundled PBMC 3k demo data, optional loopback-only Ollama AI (`OLLAMA_NO_CLOUD=1`) backed by an offline **98-chunk** knowledge base (Seurat APIs, scRNA-seq biology, canonical Human/Mouse lineage markers, offline HGNC/MGI gene lookup, and live session tools), plus optional [workstation access](#local-network-lan-access) from your laptop’s browser.

---

## Screenshots

| Interactive Plate & Sample Metadata | Quality Control, Presets & Histograms |
|---|---|
| ![Plate Designer](docs/screenshots/plate-designer.png) | ![Quality Control and Histograms](docs/screenshots/qc-comparison.png) |

| Clustering, SCTransform & UMAP Embedding | Customizable Population & Gene Dot Plot |
|---|---|
| ![UMAP and Clustering](docs/screenshots/umap-markers.png) | ![Dot Plot](docs/screenshots/dot-plot.png) |

---

## Quick Start

**First time?** Download the [installer for your computer](#1-desktop-installers-windows-macos-linux) and open **scRNA Studio**. Studio opens in its own desktop window on Windows, macOS and Linux. You can work offline. Your data stays on this computer.

On **Home**, choose **Try the PBMC 3k demo** to explore the included sample data. When you finish, use **Save project** and then **Quit**. To connect from another computer, see [desktop and browser access](#desktop-and-browser-access).

| Option | Best for | Prereqs | Launch / Install |
|---|---|---|---|
| **Desktop Installers** | Wet-lab & non-coding users on Windows, macOS, or Ubuntu | None (bundles private `R 4.6.2`, `scRNAStudio`, locked libs, and Ollama runtime) | Install `.exe` / `.dmg` / `.deb` or run `.AppImage` |
| **Docker (Recommended dev)** | Contributors, workstation servers, & isolated reproducible runs | Docker Engine / Docker Desktop | `./dev test && ./dev app` → `http://127.0.0.1:3838` |
| **Native R** | Developers with an existing `R 4.6.2` + `renv` library | `R`, `scRNAStudio` (`analysis/`), packages in `renv.lock` | `Rscript --vanilla run-app.R` |

### 1. Desktop Installers (Windows, macOS, Linux)

Open the [latest release](https://github.com/rustlluk/scRNA-Studio/releases/latest) and download the installer for your system and [SHA256SUMS.txt](https://github.com/rustlluk/scRNA-Studio/releases/latest/download/SHA256SUMS.txt). [Verify the checksum](website/src/content/docs/guides/verification.md#installer-checks) before opening the installer. Public downloads begin with the first published release.

Prebuilt packages target **Windows x64** (`scrna-studio-*-windows-x64.exe`), **macOS 14 Sonoma or newer, Apple Silicon & Intel** (`scrna-studio-*-macos-arm64.dmg`, `scrna-studio-*-macos-x86_64.dmg`), **Ubuntu 22.04 and 24.04 x86-64** (`scrna-studio_*_amd64.deb`), and **portable Linux x86-64 with glibc 2.35 or newer** (`scRNA-Studio-*-x86_64.AppImage`).

- **Install on macOS** — Open the `.dmg` for your Mac (`arm64` for Apple Silicon or `x86_64` for Intel). Drag **scRNA Studio.app** to the **Applications** shortcut, eject the disk image, then launch **scRNA Studio** from **Applications**.
- **Testing a development build** — Sign in with repository access, open [Actions → Desktop installers](https://github.com/rustlluk/scRNA-Studio/actions/workflows/installers.yml) and select a successful run. Download the `scrna-studio-*` artifact for your platform and `installer-checksums` from the same run. Extract both ZIPs. [Check the hash](website/src/content/docs/guides/verification.md#installer-checks) before opening the installer.
- **Release process** — Before tagging, commit the new `Version` in [analysis/DESCRIPTION](analysis/DESCRIPTION) and the matching release notes in [docs/releases](docs/releases). For example, tag `v0.2.0` must point to a commit with `Version: 0.2.0`. The workflow checks this before building. Manual runs verify the five installers and four optional Linux/Windows CUDA archives and produce `SHA256SUMS.txt`. Only a matching tag push publishes to [GitHub Releases](https://github.com/rustlluk/scRNA-Studio/releases). See [desktop acceptance](packaging/ACCEPTANCE.md).
- **Build the Linux `.deb` & `.AppImage` locally with Docker.** The build uses Ubuntu 22.04 and runs offline checks of both packages on Ubuntu 22.04 and 24.04 before exporting them.

```bash
docker build --platform linux/amd64 --file packaging/linux/Dockerfile --output type=local,dest=dist .
```

- **Run the Linux AppImage or Debian package:**

```bash
chmod +x ./dist/scRNA-Studio-*-x86_64.AppImage
./dist/scRNA-Studio-*-x86_64.AppImage
# If FUSE is unavailable (e.g. inside containers or restricted hosts):
./dist/scRNA-Studio-*-x86_64.AppImage --appimage-extract-and-run

# Or install system-wide on Ubuntu 22.04 or 24.04:
sudo apt install ./dist/scrna-studio_*_amd64.deb
```

The installers use a private R environment and ignore host `R_LIBS_USER`, `.Rprofile`, and system `R` on `PATH`. See [desktop acceptance](packaging/ACCEPTANCE.md) for the clean-machine checklist.

#### Desktop and browser access

Open **scRNA Studio** from the Start menu on Windows or Applications on macOS and Ubuntu. If you downloaded the Linux AppImage, run it directly. The desktop window always runs locally, even if you previously enabled sharing in the browser.

![scRNA Studio desktop window on Ubuntu with the File, Edit, View and Help menus](docs/screenshots/desktop-window.png)

Use **Ctrl+O** to open a project and **Ctrl+S** to save an `.rds` file (**Cmd** on Mac). Closing the window prompts you to save a loaded project. A cancelled or failed save keeps the window open.

**Optional browser access.** Choose **File → Start web app** to open a separate session in a tab in your usual browser, such as Chrome, Edge, Firefox or Safari. The address `127.0.0.1` means Studio is running on this computer. Opening the tab doesn’t upload your data or enable network sharing.

**Working from a laptop.** On the workstation, save your desktop project, start the web app, then follow [LAN access](#local-network-lan-access) to enable sharing. Open the LAN URL on your laptop and resume the saved project from the workstation’s files. Browser downloads go to the laptop. Changes in one session reach the other when you save and reopen the project.

![Desktop sharing dialog with the Start web app option](docs/screenshots/desktop-sharing.png)

Closing the desktop window leaves the web app running. Use **Quit** in the browser tab to stop it. Stop a headless Docker or native R server with **Ctrl+C** in its terminal.

<details>
<summary>Open the browser directly if the desktop window won’t start</summary>

| Platform | How to start the web app |
|---|---|
| Windows | Start → **scRNA Studio (Browser)** |
| macOS | In Terminal, run `open -na "scRNA Studio" --args --browser` |
| Ubuntu | Right-click the launcher and choose **Open in browser** or run `scrna-studio --browser` |
| Linux AppImage | Add `--browser` to the launch command |

</details>

<details>
<summary>Run the desktop window from source</summary>

Use Node.js 22.12+ and a restored native R environment as described below, or set `SCRNA_STUDIO_RUNTIME` to an extracted installer directory containing `runtime/` and `library/`. For a Debian installation, that directory is `/opt/scrna-studio`.

```bash
npm --prefix desktop ci
npm --prefix desktop start
```

The first start downloads the pinned Electron runtime. Installer builds already include it. For the Linux window test, install the browser test dependencies, install Playwright Chromium and run `xvfb-run -a node tests/browser/desktop.cjs` with the same R environment.

</details>

> **Opening unsigned pre-release installers (Windows & macOS)**
> Only open a trusted download. Compare its SHA-256 hash with the entry in `SHA256SUMS.txt`. Stop if it differs or your system reports malware or a damaged file.
> - **Windows SmartScreen** — If *Windows protected your PC* appears, select **More info** → **Run anyway** if available.
> - **macOS Gatekeeper** — If macOS cannot verify the developer when you open **scRNA Studio** from **Applications**, go to **System Settings → Privacy & Security → Open Anyway** and confirm **Open**. See [Apple’s instructions](https://support.apple.com/en-us/102445).

### 2. Docker Development Workspace

```bash
./dev test                 # Run offline smoke suite against synthetic fixtures
./dev app                  # Start scRNA Studio on http://127.0.0.1:3838
./dev app 4040             # Use a custom local port
./dev app --lan            # Expose on local network (0.0.0.0:3838)
```

The first run builds the Docker image (`rocker/r-ver:4.6.2`), restores packages pinned in [`renv.lock`](renv.lock) (including `Seurat 6.0.1`, `sctransform`, `presto 1.1.0`, and `Shiny 1.15.0`), and installs the local [`scRNAStudio`](analysis/DESCRIPTION) R package.

The image includes Ollama 0.40.21. The first Linux x64 build downloads about 3.4 GB for Ollama. Docker may keep about 8 GB in its build cache even on CPU hosts. The final image includes CUDA libraries only when `/dev/nvidia0` is present.

Open **Guide & Reference → Local AI Help → Enable local AI help**. The server starts on demand inside the container. No host Ollama service is needed. Only Shiny's port is published, even with `--lan`.

`./dev app` and `./dev r` share the host's `~/.ollama/models` directory read/write, without mounting Ollama keys or history. To use a separate model directory, set `OLLAMA_MODELS` before running either command. If the list is empty, choose a model in the app to download while online. Downloads survive container removal. `./dev test` uses an empty temporary directory. If a chat request times out, retry when the machine is less busy or choose a smaller model.

### 3. Native R Launch

When running directly against an R environment with [`renv.lock`](renv.lock) restored and `analysis/` installed:

```bash
Rscript --vanilla run-app.R --local         # Local only (127.0.0.1:3838)
Rscript --vanilla run-app.R --desktop --local # Auto-open browser on loopback + enable Quit button
Rscript --vanilla run-app.R --lan --port 4040
```

Once open, click **Try the PBMC 3k demo** on **Home** to explore the bundled 2,700-cell dataset offline.

---

## Workflow Guide

Sidebar sections mirror the analysis lifecycle from raw counts to figures, integration, pseudobulk DE, and scripts:

| Workspace Screen | Underlying Engine | What You Do There |
|---|---|---|
| **Home** | Declarative workflow catalog | Launch **Load data**, **Resume a project** (`.rds`), or **Try the PBMC 3k demo**; track the 5-step Guided Analysis Pipeline; search all workflows with live `Needs data` / `Needs clustering` / `Ready` / `Planned` badges; open **Onboarding slides** or **Printable handout**. |
| **1. Data & Metadata** | `read_count_folder`, `read_count_sample`, `rename_count_cells`, `attach_count_metadata`, `is_plate_dataset` | Open 10x folders (single or multi-sample parent directories), `.h5`, `.csv`/`.tsv`, or count/Seurat `.rds`. Inspect detected layout (*Droplet / cell barcodes* vs. *Plate coordinates*) and species casing (`MT-` Human vs. `mt-` Mouse). Bulk-annotate libraries in **Sample & Cell Metadata** (or sample-sheet CSV) or visually map 96/384-well layouts in the **Interactive Plate Designer**. |
| **2. Quality Control** | `qc_metrics`, `filter_qc`, `compare_qc` | Apply starter presets (*Standard 10x starter*, *Plate / Full-length starter*, *5th–95th*, *±3 MAD*), inspect log-scale histograms with shaded cutoffs, compare **Filter A** vs. **Filter B** retention/overlap/plate maps, and export HTML/CSV reports. |
| **3. Cell & Metadata Filtering** | `evaluate_cell_filter`, `cell_filter_presets` | Refine the post-QC pool by removing or keeping specific cells/wells, metadata categories (e.g., `Empty`, `Control`, `subject_id`), or marker-positive cells (`Any` or `All` on `counts` / `data`), with Human & Mouse presets (*Y RNAs*, *hemoglobin/RBCs*, *XIST/TSIX*, *stress*, *ribosomal*). |
| **4. Clustering & Markers** | `cluster_sample`, `SCTransform`, `IntegrateLayers`, `FindMarkers` (+ `presto`), `CellCycleScoring`, `pseudobulk_de`, `plot_pseudobulk_volcano` | Run `LogNormalize` or **`SCTransform`**, optionally align multi-batch layers via **`IntegrateLayers` (`CCA` / `RPCA`)**, score/regress S & G2M cell cycle (plus G0 percentile), inspect **PCA & Elbow Diagnostics**, discover cluster **Marker Genes**, label biological cell types in **Annotate Clusters**, and run replicate-level **Pseudobulk DE** with volcano plots. |
| **Reference Integration** *(Add-on)* | `read_integration_reference`, `integrate_reference` (`CCA` / `RPCA`), `transfer_reference_labels` (`FindTransferAnchors` + `MapQuery` / `TransferData`) | Load a second sample or labeled reference (10x/H5/CSV/TSV/RDS), compare project vs. reference QC distributions side-by-side, align batches with **CCA or faster RPCA anchors**, or project query cells and transfer reference cell-type labels with 1-click **Attach predicted labels to project metadata**. |
| **Gene Counts** | `query_gene_counts`, `resolve_gene_aliases` | Summarize raw counts or log-normalized expression and `% detected` for any gene list grouped by metadata (with offline CD-marker/protein alias suggestions like `CD62L` → `SELL`); click rows to inspect individual cells. |
| **Population Gating** | `query_population`, `population_presets` | Define boolean populations (`Require every gene`, `Require at least one`, `Exclude if expressed`) with Human/Mouse starter templates, inspect target gene panels within the gate, and sync unwanted-cell discard rules back to QC / Step 3. |
| **Plots & Dot Plots** | `build_cell_plot`, `bubble_plot_data`, `plot_expression_bubbles`, pure `ggplot2` export | Create customizable **Histograms**, **Violin plots**, **Box plots**, **Scatter plots**, **Cell-count bar charts**, and `N × M` **Dot plots** (Z-scores, diverging/custom hex palettes, dot borders, hierarchical gene & group ordering, themes, axis angles, titles). Export PNG (`150`/`300`/`600` DPI), PDF, SVG, CSV, and clean `ggplot2` R code. |
| **R Code** | Persistent `callr` / worker R session | Inspect/edit scripts exported via **Edit as R** from any guided workflow (including pure-`ggplot2` figures, pseudobulk DE, and label transfer), run full scripts or selections against `obj`, `counts`, and `metadata`, and save modified `obj` states as named checkpoints. |
| **Guide & Reference** | Searchable catalog (`184` parameters) | Read the **Workflow Roadmap**, view the **Presentation & Handout**, search the **Parameter Reference** (`Seurat` argument names, defaults, biological trade-offs), browse **Troubleshooting & FAQ**, or open **Local AI Help**. |

---

## Droplet Sample Manager & Interactive Plate Designer

Built for both **non-plate droplet experiments** (10x Chromium, Drop-seq, Parse) and **plate-based protocols** (SORT-seq, Smart-seq2, MARS-seq):

- **Automatic layout detection (`is_plate_dataset`):** Non-plate barcode datasets open directly in **Sample & Cell Metadata**, showing a per-library summary table, multi-library bulk annotation, and 1-click **Download sample-sheet CSV** (`sample, subject_id, condition, tissue, batch`) for spreadsheet round-trips without per-cell spreadsheets.
- **Interactive Plate Designer (96/384-well & multi-plate):** Renaming raw barcodes with well IDs (`A1`–`P24`) automatically populates `well_row` and `well_column`. Select wells via click, **click-and-drag** brush, **Shift+Click**, **row/column headers**, or ranges (`A1, B4, A1:A12, H13:P20`) in **Linear** or **Rectangular** mode, and overlay metadata, completeness, or QC metrics directly on the plate map.
- **Reusable Sample Profiles & safety:** Assign multiple covariates together, save reusable color-coded **Sample Profiles** ("paintbrushes"), undo/redo edits with an **Annotation history** log, and receive a confirmation prompt before overwriting downstream QC/clustering/integration checkpoints.

---

## Local Network (LAN) Access

You can run scRNA Studio on a lab workstation or server and connect from a laptop on the same local network:

- **Desktop window** — Save your project and choose **File → Start web app**. Continue in the browser tab on the workstation.
- **Browser sessions from installers and native R (`run-app.R`):** Click **Local only** (or **LAN :`<port>`**) in the top project bar to open **Network & Local Sharing**:
  - Switch between **Local only (`127.0.0.1`)** and **Local network (`0.0.0.0`)**, pick a port (default `3838`), and optionally **Remember this setting for future launches** (stored in `tools::R_user_dir("scRNAStudio", "config")/network.json`, or `SCRNA_STUDIO_NET_CONFIG`).
  - Copy any detected `http://<LAN-IP>:<port>` URL straight from the dialog, or start from CLI with `Rscript --vanilla run-app.R --lan --port 3838` (or `--local`).
- **Docker Dev Mode:** Live GUI switching is disabled inside containers (`SCRNA_STUDIO_CONTAINER=1`); pass `--lan` when starting `./dev app`:

```bash
./dev app --lan            # Binds 0.0.0.0:3838 and prints detected LAN IPv4 URLs
./dev app 4040 --lan       # Custom host port on LAN
```

> **Important notes before enabling LAN access:**
> - **Server restart clears unsaved memory:** Clicking **Apply & restart server** in the GUI restarts the Shiny process and clears unsaved in-memory results — click **Save project** (`.rds`) first if you have active analyses.
> - **LAN mode has no sign-in.** Anyone who can reach Studio can browse files and run R code with the app’s permissions. Limit access to trusted devices, never expose the port to the internet, and switch back to **Local only** when finished.

---

## Local AI Help & Offline scRNA-seq Knowledge Base

Every parameter help card includes an **Ask local AI** link, and **Guide & Reference → Local AI Help** provides a full drawer with starter prompt chips:

- **Private loopback execution:** Launches Ollama strictly on `127.0.0.1:<random-port>` with `OLLAMA_NO_CLOUD=1` and `OLLAMA_ORIGINS=""`. Studio sends prompts and dataset summaries to this local server.
- **Expanded offline RAG (`98` chunks across 7 sources):** Retrieves grounded context across Seurat 6 / Assay5 best practices, `scRNAStudio` APIs, canonical R scripts, onboarding handbook & FAQs, **general scRNA-seq biology** (droplet vs. plate protocols, QC artifacts, sparsity/SCTransform, pseudobulk vs. single-cell DE, integration & label transfer), **canonical Human & Mouse lineage markers** (PBMC/immune, myeloid, endothelial, stromal, epithelial, neural), and **offline HGNC/MGI gene lookup** (`describe_gene_symbols` + alias resolution).
- **Hardware-aware model sizing & live tools:** Detects CPU cores, system RAM, Apple Silicon unified memory, or NVIDIA GPU VRAM (`--gpus all` in `./dev app` when available) to size starter models, inspects live dataset metrics/markers via read-only tools, and lets you review AI-suggested R snippets or population gates before applying them.

**Desktop GPU support (on-demand CUDA).** The Linux and Windows base installers stay compact by bundling Ollama with CPU and Vulkan backends (no CUDA pre-bundled), so launching Studio and running Seurat analyses work completely offline. When you first click **Enable local AI help** on a machine with a compatible NVIDIA GPU, Studio detects your GPU compute capability and driver version and offers one matching verified download — **CUDA 13** (~790 MB on Linux / ~670 MB on Windows; requires compute capability ≥ 7.5 and driver ≥ 580.65) or **CUDA 12** (~1.05 GB; requires compute capability ≥ 5.0 and driver ≥ 550, or ≥ 570 for Maxwell/Pascal 5.0–6.2) — or lets you **Continue with CPU** (with an option to remember your choice). Downloads are verified against a pinned SHA-256 digest and unpacked into a private per-user folder (`$XDG_DATA_HOME/scRNAStudio/ollama/` on Linux, default `~/.local/share/scRNAStudio/ollama/`; `%LOCALAPPDATA%\scRNAStudio\ollama\` on Windows) without administrator privileges, system CUDA toolkits, or touching any separate Ollama installation. Once installed, the private runtime is reused offline across restarts and compatible Studio upgrades; clicking **Remove GPU acceleration files** deletes only the private runtime while keeping your AI models and projects intact. On macOS, Ollama uses Metal on Apple Silicon and the CPU on Intel. After a reply, the assistant shows **GPU**, **CPU + GPU**, or **CPU** when Ollama reports the model's memory allocation. This describes Local AI Help only; guided Seurat analysis runs in R.

If your metadata includes a `donor` column, try “How many cells per donor?” or “R code for cells per donor.” Studio supplies project context and asks the assistant to clarify missing details that would change the answer.

In fast mode, explicit draft requests use a shorter prompt and skip tool calls. Studio checks gene aliases against your dataset and blocks conflicting inclusion and exclusion rules. It also flags R syntax errors, older Seurat slot access and `%>%` dependencies without running the script. Review the [draft examples](website/src/content/docs/guides/local-ai.mdx#review-an-r-draft-or-gene-gate) before running code or counting cells.

---

## Website, Onboarding Slides & Analysis Guide

- **Documentation website** — Preview the [Astro + Starlight site](website/) with `cd website && npm ci && npm run dev`, then open the displayed URL with the `/scRNA-Studio/` base path. The [Pages workflow](.github/workflows/pages.yml) targets [GitHub Pages](https://rustlluk.github.io/scRNA-Studio/). Public deployment is pending verification.
- **In-app 16-slide onboarding deck & handout:** Click **Onboarding slides** or **Printable handout** from **Home** (or **Guide & Reference → Presentation & Handout**). Keyboard navigation (`Arrow` keys / `Space`) steps through slides; `?mode=handout` formats the guide for Print-to-PDF.
- **Standalone Markdown:** Read [`ANALYSIS_GUIDE.md`](ANALYSIS_GUIDE.md) directly on GitHub (`www/analysis-guide.md` is kept byte-for-byte identical).

---

## Development, Benchmarks & Architecture

### Repository Layout

```text
.
├── analysis/             # scRNAStudio R package (40 exported functions + roxygen/man/.Rd + offline AI KB)
├── desktop/              # Electron window, native menus and private R process
├── ui/                   # Modular Shiny UI & server modules (import, plate/sample metadata, QC, filtering, clustering/pseudobulk, integration/label transfer, plots, R code, AI, network)
├── assets/icon/          # Vector SVG brand icon (scrna-studio.svg) & generated multi-platform icon assets
├── www/                  # CSS, JS, brand icons, 16-slide HTML presentation/handout (guide-slides.html), synced guide copy
├── website/              # Astro + Starlight landing page, docs, walkthroughs & screenshot gallery (GitHub Pages)
├── demo/pbmc3k/          # Bundled offline 10x PBMC 3k filtered count matrix + attribution
├── tests/                # Offline R smoke suite, Playwright desktop and browser checks and direct Seurat parity benchmarks
├── packaging/            # Cross-platform desktop installer builders (Linux .deb/.AppImage, Windows .exe, macOS .dmg)
├── app.R / run-app.R     # Main Shiny entry point and supervised network/restart launcher
├── renv.lock / tools/    # Pinned R 4.6.2 / CRAN snapshot lockfile, AI KB builder/eval, and icon/lock maintenance scripts
└── dev                   # Unified Docker development CLI (build, test, benchmark, benchmark-integration, eval, app, r)
```

### Tests, AI Eval & Parity Benchmarks

```bash
./dev test                                         # Offline smoke suite (network disabled, synthetic fixtures)
./dev r tools/eval-local-ai.R --offline-only       # Offline RAG, gene lookup & R execution benchmark
./dev benchmark                                    # PBMC 3k parity benchmark vs. direct Seurat workflow
./dev benchmark-integration PATH_TO_H5             # Two-sample integration parity benchmark (PBMC 3k + PBMC 1k v3)
./dev eval qwen3.5:4b                              # Optional, requires this local model and executes generated R
(cd tests/browser && npm ci && npx playwright-core install --only-shell chromium && npm test)
(cd website && npm ci && npm run build)            # Build the Astro + Starlight website locally
node tests/browser/launchers.cjs                   # Verify Linux and macOS launch options on Linux
npm --prefix tests/browser run test:site           # Follow download, unsigned installer and checksum links
```

For `./dev benchmark-integration`, download the public 10x PBMC 1k v3 [filtered H5 matrix](https://cf.10xgenomics.com/samples/cell-exp/3.0.0/pbmc_1k_v3/pbmc_1k_v3_filtered_feature_bc_matrix.h5) ([source dataset](https://www.10xgenomics.com/datasets/1-k-pbm-cs-from-a-healthy-donor-v-3-chemistry-3-standard-3-0-0)) and pass its path as `PATH_TO_H5`.

The integration benchmark uses seed `42` twice with different initial R random states. It compares cell order, cluster labels, PCA and UMAP, checks that the original random state is restored, and compares against direct Seurat. The reference correction step maps the single query sequentially so random draws stay in the seeded process.

The browser test uses Node.js 20+, Chromium and a temporary loopback-only Studio container. It checks plate brushing, Shift-click, linear and rectangular ranges, parameter search, FAQ visibility, the plot picker and the network dialog. CI also checks that the two Markdown copies of the handbook match.

**Live AI checks** — `./dev eval MODEL` executes generated code in a disposable container with networking disabled. Only the demo, UI scripts, evaluation script and model directory are mounted read-only. It scores three R outputs against known data and one B-cell gate separately from the 45 offline checks. The interactive app still requires a user to review and run an R draft. See [verification and release checks](website/src/content/docs/guides/verification.md).

On 2026-12-13 all 45 offline checks passed. In separate CPU runs with the shorter prompts, `qwen3.5:9b` passed all four live tasks. `qwen3.5:4b` passed three, missing the QC table because its script used `%>%` without loading a pipe package. Neither run timed out. Only 9B reached 85% on these four examples. See the [results and limitations](website/src/content/docs/guides/verification.md#results-on-2026-12-13).

To refresh [`renv.lock`](renv.lock), run [`tools/lock.R`](tools/lock.R) inside the target `rocker/r-ver` image with a new CRAN snapshot date, update `Dockerfile`, and re-run `./dev test`. The lock generator explicitly lists the UI, worker and HTTP dependencies.

---

## License & Third-Party Notices

- **scRNA Studio license:** **MIT License** — see [`LICENSE`](LICENSE), [`analysis/DESCRIPTION`](analysis/DESCRIPTION), [`analysis/LICENSE`](analysis/LICENSE), and [`THIRD_PARTY_LICENSES.md`](THIRD_PARTY_LICENSES.md) for full third-party notices and corresponding-source links.
- **Bundled PBMC 3k demo dataset (`demo/pbmc3k/`):** 10x Genomics *3k PBMCs from a Healthy Donor* (2016), licensed under **CC BY 4.0** (Creative Commons Attribution 4.0 International). See [`demo/README.md`](demo/README.md) for source links and SHA-256 verification.
- **Bundled runtime & dependencies:** Pinned R `4.6.2` (`GPL-2 | GPL-3`), 127 locked CRAN/Bioconductor-ecosystem packages recorded in [`renv.lock`](renv.lock) (including `Seurat`, `sctransform`, `presto`, `Shiny`, `ggplot2`, `Rtsne`, and `dqrng`), Electron for the desktop window, and Ollama (`MIT`) for optional local AI help.

See the [desktop acceptance checklist](packaging/ACCEPTANCE.md) for cross-platform release checks.
