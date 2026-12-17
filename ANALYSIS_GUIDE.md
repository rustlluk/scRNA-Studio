# scRNA Studio — Researcher Onboarding & Step-by-Step Analysis Guide

A practical, non-coding guide to analyzing single-cell and plate-based RNA-seq data locally with **scRNA Studio**, structured as both a **16-slide workshop deck** and a **printable bench-to-UMAP handbook**.

---

## Part I — Orientation & Strategy (Slides 1–3)

### Slide 1. Welcome to scRNA Studio
- **What it is:** A local, private, point-and-click single-cell workspace powered by standard `Seurat` and the `scRNAStudio` R package.
- **Who it is for:**
  - **Wet-lab and translational researchers** who want trustworthy, publication-ready QC, UMAP clustering, marker discovery, pseudobulk DE, and customizable plots without writing code.
  - **Computational collaborators** who want rapid visual inspection alongside transparent, reproducible `Seurat` and pure-`ggplot2` R scripts (`Edit as R`).
- **First launch.** Open **scRNA Studio**. Your workspace opens in its own desktop window on Windows, macOS and Linux. You can work offline.
- **Optional browser access.** Choose **File → Start web app** to open the same tools in a new browser tab. An address starting with `127.0.0.1` points to your computer. Save your project before switching and reopen it in the tab. Click **Quit** there to stop the web app.
- **Working on one computer?** Leave **Local only** selected. To connect from a laptop, save your work, enable **Local network** in the workstation’s browser and copy the LAN address. Changing this setting restarts Studio. LAN access has no sign-in and lets anyone who can reach Studio browse files and run R code. Use it only on trusted networks.

### Slide 2. The Analysis Roadmap: What to Do First
Follow the numbered **Core Pipeline** in the sidebar from top to bottom, or branch off anytime after Step 1/2 for targeted questions:

```text
Core Discovery Pipeline
  1. Data & Metadata ─▶ 2. Quality Control ─▶ 3. Cell & Metadata Filtering ─▶ 4. Clustering & Markers ─▶ Plots & Export
                                                             │
                                                             ├──▶ Quick Exploration (Gene Counts, Population Gating, Dot Plots)
                                                             ├──▶ Pseudobulk DE (replicate-level condition testing + volcano plot)
                                                             └──▶ Add-on: Reference Integration & Label Transfer (CCA / RPCA / MapQuery)
```

- **Need unsupervised cell-type discovery?** Follow **Steps 1 → 2 → 3 → 4 → Plots**.
- **Testing a specific marker hypothesis** (*"What % of cells per donor are CD3D+ CD4+ CD8A-?"*)? Jump straight to **Gene Counts** or **Population Gating** after Step 1, Step 2, or Step 3.
- **Comparing conditions across donors/replicates?** Open **Pseudobulk DE** inside Step 4 after clustering.
- **Combining batches or aligning with a labeled reference dataset?** Use multi-batch `IntegrateLayers` in Step 4 or open the **Reference Integration** add-on after Step 2/3.

### Slide 3. Pre-Flight File Checklist
Before opening a project, gather what you need:
1. **Count matrix** (any one of):
   - 10x CellRanger folder (`matrix.mtx`, `barcodes.tsv`, `features.tsv` / `genes.tsv`)
   - Parent folder containing one subfolder per sample or plate
   - `.h5` (10x HDF5), `.csv` / `.tsv` count table, or `.rds` matrix / `SeuratObject`
2. **Optional barcode-to-well mapping CSV** *(for plate-based protocols like SORT-seq / Smart-seq2)*:
   - Columns such as `Sequence` (or `barcode`) and `wellID` (e.g., `A1`, `P24`).
3. **Sample / cell metadata** *(entered visually in Step 1 or uploaded as CSV/TSV)*:
   - Recommended fields: `subject_id`, `age`, `sex`, `tissue`, `condition`, `batch`, `well_type` (`Sample`, `Empty`, `Negative control`, etc.), `qc_exclude`.

> **Tip:** Click **Try the PBMC 3k demo** on Home to practice the entire workflow in 5 minutes before loading your own files.

---

## Part II — Step-by-Step Walkthrough (Slides 4–13)

### Slide 4. Step 1A — Load Your Count Matrix (*1. Data & Metadata*)
1. Click **Load data** (or **Resume a project** to open a saved `.rds` checkpoint).
   In the desktop window, choose **Open file** or **Open folder**. In the browser, browse the files on the machine running Studio.
2. Check the summary metrics at the top of **Overview & Barcodes**:
   - **Cells**, **Genes**, **Samples**, **Layout** (*Droplet / cell barcodes* vs. *Plate coordinates*), and **Detected species casing** (`Human (MT-)` vs. `Mouse (mt-)`).
3. **Plate protocols only:** If your column names are still raw sequences (`AAAC...`), apply your barcode-to-well mapping table first. Well IDs like `A1`–`P24` automatically create `well_row` and `well_column` coordinates for the interactive plate map.

### Slide 5. Step 1B — Assign Samples, Batches or Wells (*Sample & Cell Metadata*)
Annotating samples **before** QC lets you spot donor drop-outs, batch effects, plate edge effects, and empty/control wells immediately.

**Droplet / non-plate datasets:**
- Use the **Sample & Cell Metadata** manager to select libraries and bulk-assign covariates (`subject_id`, `condition`, `tissue`, `batch`), or open **Metadata Table & CSV** and click **Download sample-sheet CSV** to fill a compact one-row-per-sample spreadsheet and upload it back.

**Three fast ways to annotate any 96-well, 384-well, or multi-plate layout:**
- **Direct interactive plate:** Click a well, **click-and-drag** to brush, **Shift+Click** a range, or click **row headers** (`A`–`P`) and **column headers** (`1`–`24`).
- **Range box:** Enter individual wells and ranges together (e.g., `A1, B4, A1:A12, H13:P20`). Choose **Linear plate order (row-by-row)** when cells were sorted/pipetted sequentially across rows, or **Rectangular block** for square quadrants (`A1:D6`).
- **CSV round-trip:** Click **Download plate template CSV**, fill columns in a spreadsheet, and upload via **Metadata Table & CSV → Attach metadata CSV/TSV**.

**Best practices:**
- Fill multiple covariates together (`subject_id`, `age`, `sex`, `tissue`, `condition`, `well_type`)—empty inputs leave existing values untouched unless **Clear** is checked.
- Save common combinations as **Sample Profiles ("Paintbrushes")** to paint multiple libraries or plates in one click.
- Use **Color plate by** (`subject_id`, `Assignment completeness`, or `QC: Detected genes`) and hover wells to verify there are no typos or unassigned wells.
- Mark empty and control wells (`well_type = Empty` / `Control` or `qc_exclude = TRUE`) so QC can exclude them with one click.

### Slide 6. Step 2 — Quality Control (*2. Quality Control*)
**Goal:** Remove empty wells/droplets, lysed/dying cells, and likely doublets without discarding fragile biological populations.

**How to read the three histograms:**
- **Detected genes (`nFeature_RNA`):** Low tail = empty wells or low-capture droplets; extreme high tail (e.g., 99th+ percentile) = likely doublets or multi-cell wells.
- **Total counts (`nCount_RNA`):** Sequencing depth per cell.
- **Mitochondrial % (`percent.mt`):** High tail = damaged/lysed cells leaking cytoplasmic RNA while retaining mitochondrial transcripts.

**Workflow:**
1. Pick a **Starter preset** (*Standard 10x starter*, *Plate / Full-length starter*, or *Data-driven 5th–95th / MAD*) as a baseline.
2. If you annotated `Empty` or `Control` wells in Step 1, enable **Exclude wells marked Empty / Control / Exclude**.
3. Check the **retention banner** (avoid dropping `> 40%` silently or keeping `100%` unfiltered).
4. Use **Compare QC filters (Filter A vs. Filter B)** to verify retention per `subject_id` or `condition` before clicking **Apply QC filters**.

### Slide 7. Step 3 — Post-QC Filtering (*3. Cell & Metadata Filtering*)
After technical QC, remove specific cells or wells, unwanted metadata categories (`subject_id`, `tissue`, `well_type`), or cells expressing selected genes (`Any` or `All` listed genes on raw `counts` or log-normalized `data`)—including built-in Human/Mouse gene presets (Y RNAs `RNY1/3/4/5`, Y-chromosome genes, `XIST`/`TSIX`, hemoglobin/RBCs, mitochondrial, ribosomal, stress, proliferation, and `MALAT1`/`NEAT1`) auto-matched to genes in your dataset—inspect group survival, and click **Apply cell & metadata filter** so every downstream step uses the cleaned cell set.

### Slide 8. Quick Exploration — Gene Counts & Population Gating
Use **Gene Counts** and **Population Gating** anytime after Step 1 (with optional QC filtering enabled) to answer targeted questions:
- **Gene Counts:** Summarizes total expression, mean expression, and % positive cells per gene and metadata group.
- **Population Gating:** Defines rule-based cell subsets using:
  - **All required (`AND`)** — e.g., `CD3D, CD4`
  - **At least one (`OR`)** — e.g., `CCR7, SELL`
  - **Exclude (`NOT`)** — e.g., `CD8A`
- **Raw `counts` vs. Log-normalized `data`:**
  - Use **Raw `counts`** (`> 0`) for strict binary presence/absence detection.
  - Use **Log-normalized `data`** when comparing continuous intensity across cells or thresholded expression.
- **Unresolved cells:** If a rule gene is absent from your matrix, scRNA Studio flags affected denominators transparently rather than silently treating missing genes as `0`.

### Slide 9. Step 4 — Normalization, SCTransform, Multi-Batch Layers & Clustering (*4. Clustering & Markers*)
Under the hood, scRNA Studio runs either standard **`LogNormalize`** (`NormalizeData` → `FindVariableFeatures` → `ScaleData` → `RunPCA`) or **`SCTransform`** (regularized negative-binomial residuals, while retaining a log-normalized RNA layer for cell-cycle scoring and RNA plots), optionally aligns multi-batch datasets via Seurat v5 **`IntegrateLayers()` (`CCA` or `RPCA`)**, and runs `FindNeighbors` → `FindClusters` → `RunUMAP`.

**Only three settings meaningfully steer cluster results:**
1. **Variable genes (`nfeatures = 2000`):** Standard `1,000–3,000` (try `1,000–1,500` on focused plate datasets).
2. **Principal components (`dims`, start `10–20`):** After your first run, open the **PCA & Elbow Diagnostics** tab and pick `dims` just past the Elbow bend.
3. **Resolution (`0.5`):** Lower (`0.2–0.4`) for broad cell classes; higher (`0.8–1.2+`) for finer sub-clusters.

> **Important:** UMAP **Neighbors** and **Minimum distance** adjust 2D layout spacing only—they do **not** change cluster assignments. Always inspect **Color UMAP by** (`subject_id`, `batch`, `plate_id`, `condition`) to check for technical batch separation.

### Slide 10. Optional — Cell-Cycle Scoring & Regression
- **When to enable:** Dividing tissues, progenitors, tumors, or whenever top markers are proliferation genes (`MKI67`, `TOP2A`, `PCNA`).
- **Modes:**
  - **Score without regressing** *(recommended first)*: Inspect `Phase` UMAP and per-cluster counts without altering expression.
  - **Regress difference (`S - G2M`)**: Keeps cycling vs. non-cycling separation while reducing `G1/S/G2M` sub-clustering.
  - **Regress both S and G2M scores**: Removes cell-cycle variance completely when only cell lineage matters.

### Slide 11. Marker Discovery, Cluster Annotation & Pseudobulk DE
1. Open the **Marker Genes** tab inside **4. Clustering & Markers**.
2. Select **Compare each cluster with all remaining cells** and click **Find markers** (`Wilcoxon` via `presto`, **Positive markers only = On**, `min.pct = 0.10–0.25`, `logfc = 0.25`).
3. Click any row in the marker table to preview its **Violin**, **UMAP**, or **Heatmap** immediately.
4. Confirm multiple canonical markers per cluster—never assign cell identity from a single gene rank alone.
5. Open **Annotate Clusters** to label every cluster in bulk (`CD4 T cells`, `B cells`, `NK cells`, etc.) so downstream plots use biological names.
6. **Comparing experimental conditions across multiple donors/replicates?** Open the **Pseudobulk DE** tab to aggregate raw RNA counts per biological replicate (`Seurat::AggregateExpression()`), compare two conditions across replicate log2-CPM profiles (Welch t-test or Wilcoxon + BH FDR) to avoid single-cell pseudoreplication, and inspect/export the volcano plot.

### Slide 12. Publication Figures (*Plots & Dot Plots*)
Pick the right chart directly from the visual **Plot Picker**:
- **Histogram:** Single metric or gene distribution (great for QC).
- **Violin plot / Box plot:** Expression distribution across clusters, donors, or conditions.
- **Scatter plot:** Gene-vs-gene co-expression or PCA/UMAP coordinates.
- **Cell counts:** Sample or condition composition (`percent` or `counts`).
- **Dot plot:** Multi-gene × multi-group summary (dot size = `% expressing`, color = `mean expression` or per-gene `Z-score`).

Customize palettes (including diverging Z-score scales and custom hex colors), dot borders, gene & group clustering, themes (`Minimal`, `Classic`, `Black & white`, `Linedraw`), axis angles, titles, and PNG DPI (`150`/`300`/`600`), export vector **SVG / PDF** and **CSV** tables, or click **Edit as R** for clean, editable pure-`ggplot2` code.

### Slide 13. Add-on — Reference Integration & Label Transfer (*Reference Integration*)
- **When to run:** Technical batches, donors, or plates split cell types on UMAP, you want to align your dataset with a reference using **CCA or faster RPCA anchors**, or you want to predict cell-type labels from a labeled reference using **`FindTransferAnchors()` + `MapQuery()` / `TransferData()`**.
- **Pre-flight checks:**
  1. Verify **shared genes** and check the symbol-casing warning (e.g., Human uppercase `CD4` vs. Mouse title-case `Cd4`).
  2. Compare QC cutoffs for both project and reference side-by-side before integrating.
  3. Record both input files, their cell order, QC filters, anchor method, dimensions, and **Random seed** (default `42`). For a repeat run, keep the same package versions and compare cell IDs and cluster assignments before interpreting small coordinate differences.
  4. Confirm that clusters mix batches while preserving cell-type markers on the **RNA** assay, or click **Attach predicted labels to project metadata** after label transfer to use predicted cell types across all downstream tabs.

---

## Part III — Reproducibility, Cheat Sheets & Practice (Slides 14–16)

### Slide 14. Saving Work & Transitioning to R
- **Change sessions.** Save with **Ctrl+S** (**Cmd+S** on Mac) in the desktop window or **Save project** in the browser. Browser downloads go to your browsing device. Make the file available on the computer running Studio, then choose **Resume a project**. Unsaved changes stay in the original session.
- **Project checkpoints (`Save project`):** Saves counts, barcode mappings, sample/plate metadata edits, annotation history, QC filters, post-QC cell filters, clustering, markers, cluster labels, pseudobulk DE, and integration/label-transfer state into a single `.rds` file.
- **Reproducible R scripts (`Edit as R` / `R Code`):** Inspect, edit, and run the exact `scRNAStudio`, `Seurat`, and pure-`ggplot2` R code generated for your analysis.
- In **Guide & Reference → Local AI Help**, select **Enable local AI help**. Download a local model once while online if the list is empty.
- **R drafts** — Try “Write R code to summarize median counts by donor.” Check that the grouping column exists and that the code reads cell metadata from `obj[[]]`. **Append R draft to editor** leaves the code for review. Run it only after checking the steps. Leave the table name on the final line to display it in Studio.
- **Gene gates** — Try “Draft a gate requiring CD4 and excluding CD8A.” Studio checks aliases against the loaded genes. Missing, ambiguous or conflicting symbols block **Fill population gene rules**. Check the required, alternative and excluded genes before counting.

### Slide 15. One-Page Troubleshooting First-Aid

| Symptom | Likely Cause | What to Try |
|---|---|---|
| Gene marked *Unavailable* or `0%` | Case mismatch (`CD3D` vs `Cd3d`), CD alias (`CD62L` → `SELL`), or absent gene | Use autocomplete or click **Use matching gene symbols** |
| Mitochondrial % unavailable | Matrix uses Ensembl IDs or lacks `MT-` / `mt-` genes | Inspect `Genes`, skip mito cutoff during Integration if absent |
| `100%` kept or `> 40%` dropped in QC | Default no-op limits (`max_mito = 100`, `min_features = 1`) or overly strict cutoffs | Apply a **Starter preset**, compare Filter A vs B by sample |
| Clusters split by donor or plate | Technical batch effect | Color UMAP by metadata, then enable multi-batch `IntegrateLayers` in Step 4 or run **Reference Integration** |
| Merged cell types or too many clusters | `resolution` or `dims` mismatch | Check **Elbow plot** for `dims`; tune `resolution` (`0.2–1.2`) |
| `Population Gating` says *unresolved* | Rule gene missing from matrix | Fix gene typo, or switch *Missing rule genes* to *Ignore* |

### Slide 16. 5-Minute Guided Hands-On Exercise (PBMC 3k)
1. Click **Try the PBMC 3k demo** on Home (`2,700` cells).
2. Open **2. Quality Control**, test **Standard 10x starter** (`200–2,500` genes, `≤ 5%` mito for PBMC), compare Filter A vs. B, and click **Apply QC filters**.
3. Optional: open **3. Cell & Metadata Filtering** to try excluding cells by metadata or marker genes.
4. Open **4. Clustering & Markers**, run `10 PCs` and `resolution 0.5` (with `LogNormalize` or `SCTransform`).
5. Inspect **PCA & Elbow Diagnostics**, then switch to **Marker Genes** and select **Compare each cluster with all remaining cells** and click **Find markers**.
6. Click rows and open **Annotate Clusters** to label major populations (`CD3D` T cells, `MS4A1` B cells, `NKG7` NK cells, `LYZ` Monocytes), then build a **Dot Plot** and inspect **Edit as R**.
7. Save a project, reopen it in the other interface and check the retained cell count and cluster labels.
