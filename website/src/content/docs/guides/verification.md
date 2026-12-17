---
title: Verification & Release Checks
description: Repeat the Studio smoke tests, compare an integration with Seurat, check local AI outputs and verify downloaded installers.
---

## Check a development build

Run these commands from the repository root with Docker running. The initial build downloads the pinned R libraries and Ollama runtime. The smoke tests run with networking disabled and use an empty temporary model directory.

```bash
./dev test
./dev benchmark
./dev r tools/eval-local-ai.R --offline-only
```

The smoke suite checks the locked runtime, synthetic inputs and Shiny modules. The PBMC 3k benchmark compares the analysis with direct Seurat calls. The offline AI checks exercise retrieval, gene lookup and predefined scripts. They do not measure a model's answers.

## Desktop launch checks

Launch **scRNA Studio** offline with a saved web LAN preference. Verify the desktop window opens directly and says **Local only**. Save the PBMC project after QC, choose **File → Start web app**, reopen it in the browser and compare retained cells. Close the window and confirm the web session still responds. Stop it with **Quit**. Follow the [clean-machine checklist](https://github.com/rustlluk/scRNA-Studio/blob/main/packaging/ACCEPTANCE.md) for installer and network checks.

## Integration repeatability

Download the public [10x PBMC 1k v3 filtered matrix](https://cf.10xgenomics.com/samples/cell-exp/3.0.0/pbmc_1k_v3/pbmc_1k_v3_filtered_feature_bc_matrix.h5) and pass its location to the benchmark.

```bash
./dev benchmark-integration /path/to/pbmc_1k_v3_filtered_feature_bc_matrix.h5
```

Studio integrates this matrix with the bundled PBMC 3k demo twice. Each run starts from a different R random state and uses the same analysis seed, `42`. The test checks that each run restores the caller's random state and that cell order, cluster labels, PCA and UMAP agree. It then compares with direct Seurat, including a marker table. An undeclared random draw in a future fails the test.

For your own data, record both input files, cell order, QC filters, anchor method, dimensions, random seed and software versions. Compare assignments and numerical results in the same environment. Floating-point results may vary across machines.

## Local model checks

Install a local chat model in **Guide & Reference → Local AI Help**. Run the command for a model you have installed.

```bash
./dev eval qwen3.5:4b
./dev eval qwen3.5:9b
./dev eval gemma4:e4b
```

The command starts its own loopback server and **executes generated R** in a disposable container with networking disabled. Only the demo, UI code, evaluation script and model directory are mounted, all read-only. Use `OLLAMA_MODELS` to select another model directory. The regular chat UI leaves proposed code as a draft.

The model receives three R tasks and one gene-gate task. The checks compare count dimensions, median QC values and cluster sizes against the fixtures, require an elbow plot, and validate both requested positive gate genes. The report separates R results, gate results and request timeouts. With only four live tasks, the 85% threshold requires four passes. A passing run covers these examples only. Review every proposed analysis and gate.

### Results on 2026-12-13

All 45 offline checks passed. Each live run used seed `42`, temperature `0` and a 180-second limit per chat request. The R tasks require the requested data frame as the final visible expression so Studio can display and check the values.

The latest CPU runs used the same 97-chunk reference index. Each model ran separately with the fast draft settings used by the app. Both returned the correct count dimensions, cluster sizes, elbow plot and CD19/MS4A1 gate.

| Model and local ID | Verified R outputs | Valid gates | Timeouts | Live score |
| --- | --- | --- | --- | --- |
| `qwen3.5:4b` (`d8b0f5e9760c`) | 2/3 | 1/1 | 0 | 3/4 |
| `qwen3.5:9b` (`56671c2ab938`) | 3/3 | 1/1 | 0 | 4/4 |

The 4B model used `%>%` without loading its package, so the QC summary failed in a fresh R session. Studio now flags that dependency for review. The 9B model returned the expected QC medians and met the threshold.

Earlier runs with longer prompts scored 1/4 each. The 4B model passed the gate only. The 9B model passed QC only and timed out on dimensions and the gate. Timeouts count as failed tasks. Machine load and reference content also changed between the earlier runs, so these results cannot isolate the effect of the shorter prompt.

### Results on 2026-12-16

All 45 offline checks passed. On CPU, `gemma4:e4b` initially passed 3/4 live tasks. The cluster counts were correct, but the model named the requested `cells` column `cell_count`. After Studio's system prompt was updated, the model passed all three R tasks and the gene gate (4/4) with no timeouts. The questions and scoring rules stayed the same.

In a separate check on synthetic data, we asked “How many cells per donor?” and “R code for cells per donor.” Both the direct reply and the generated R returned the correct counts for D1 (27), D2 (41) and D3 (52). These two questions are outside the four-task score.

To check a generated cluster summary yourself, select **Clustered object** in **R Code** and run the following expression on the same object. Compare each cluster and its count with the generated table.

```r
as.data.frame(table(cluster = SeuratObject::Idents(obj)), responseName = "cells")
```

## Browser tests

After `./dev build`, use Node.js 20 or later and npm on a Linux Docker host.

```bash
cd tests/browser
npm ci
npx playwright-core install --only-shell chromium
npm test
```

The test opens a disposable Studio container on a random loopback port. Chromium loads the demo, applies the QC preset and checks that clustering is available. It then imports a six-cell synthetic plate, maps barcodes, drags across wells, Shift-clicks and checks both range modes. It also checks parameter search, FAQ visibility, plot cards, the network dialog, slide navigation and the printable handout.

To check the website, return to the repository root and run the following commands. Chromium simulates both an unpublished and a published release, checks all five installer links and the checksum link, and tests the mobile download layout, gallery and installation instructions. This uses the local build and does not download the installers.

```bash
npm --prefix website ci
npm --prefix website run build
npm --prefix tests/browser run test:site
```

## Installer checks

Download [SHA256SUMS.txt](https://github.com/rustlluk/scRNA-Studio/releases/latest/download/SHA256SUMS.txt) from the [latest release](https://github.com/rustlluk/scRNA-Studio/releases/latest). If you downloaded an older installer, use the checksum file from that release instead.

For a development build, open **Actions → Desktop installers**, choose a successful run and get the installer and `installer-checksums` artifacts from that same run. Extract the archives.

Compare the SHA-256 hash of the installer with the line for its filename in `SHA256SUMS.txt`.

| System | Command to run in the download folder |
| --- | --- |
| Windows PowerShell | `Get-FileHash -Algorithm SHA256 .\scrna-studio-0.2.0-windows-x64.exe` |
| macOS (Apple Silicon) | `shasum -a 256 scrna-studio-0.2.0-macos-arm64.dmg` |
| macOS (Intel) | `shasum -a 256 scrna-studio-0.2.0-macos-x86_64.dmg` |
| Ubuntu | `sha256sum scrna-studio_0.2.0_amd64.deb` |
| Linux AppImage | `sha256sum scRNA-Studio-0.2.0-x86_64.AppImage` |

Substitute the downloaded filename. Stop if the hash differs. See [installation and unsigned build instructions](/scRNA-Studio/getting-started/installation/#desktop-installers) for the next steps.

The workflow checks five nonempty, version-matched installers (Windows x64, macOS Apple Silicon and Intel, Ubuntu x64, and Linux AppImage) plus the four optional Linux and Windows CUDA 12/13 archives, and records all nine digests in `SHA256SUMS.txt`. Both Linux packages are built on Ubuntu 22.04. Each must start the bundled runtime, verify its embedded `cuda-manifest.json` against the matching CUDA archives, and pass offline checks on Ubuntu 22.04 and 24.04. The Mac apps target macOS 14 or newer. On macOS 15, the workflow copies each app from its DMG, ejects the image and tests the copy. A manual run checks the artifacts without publishing. Only a matching version tag pushed to the repository triggers publication. The clean-machine usability pilot is a separate manual check.

### Local AI acceleration

The v0.1.0 AppImage completed a short chat on Ubuntu 24.04 with a Quadro RTX 5000. Ollama 0.40.21 loaded its own CUDA 13 libraries and placed all 49 layers of `gemma4:12b` on the GPU with a 32,768-token context. Studio reported **GPU**, and `nvidia-smi` showed 9,594 MiB for the model process. The first reply took about 112 seconds including warmup. Timing and memory use depend on the machine and model.

The installer checks verify that bundled CPU/Vulkan (Linux & Windows) and Metal (Apple Silicon) files are present, base Linux/Windows installers exclude pre-bundled CUDA, and the embedded `cuda-manifest.json` matches the optional CUDA 12 and CUDA 13 archives byte-for-byte. To [check your own model](/scRNA-Studio/guides/local-ai/#check-whether-the-model-uses-your-gpu), look for its placement after a reply.
