# Third-Party Licenses & Corresponding Source Notices

scRNA Studio source code is licensed under the **MIT License** (see [`LICENSE`](LICENSE)).
Desktop installers (`.deb`, `.AppImage`, `.dmg`, `.exe`) bundle a self-contained runtime, locked R packages, demo dataset, and optional local inference binaries. Per-package `DESCRIPTION` and `LICENSE` files are preserved inside the bundled private R library.

The desktop application includes [Electron 45.8.1](https://github.com/electron/electron/tree/v45.8.1) from the upstream binary distribution. The installer preserves its MIT license in `electron/LICENSE` and Chromium and third-party notices in `electron/LICENSES.chromium.html`. The archive checksums are recorded in `packaging/bundle-desktop.py`.

---

## 1. Bundled R Runtime

- **R `4.6.2`** — Licensed under **GPL-2 | GPL-3** (with LGPL-2.1+ headers for selected components).
- **Installer sources:**
  - Linux (`ubuntu-22.04`): Posit R `4.6.2` package (`https://cdn.posit.co/r/ubuntu-2204/pkgs/r-4.6.2_1_amd64.deb`)
  - macOS (`arm64` / `x86_64`): CRAN official installers (`https://cran.r-project.org/bin/macosx/sonoma-arm64/base/R-4.6.2-arm64.pkg` and `https://cran.r-project.org/bin/macosx/big-sur-x86_64/base/R-4.6.2-x86_64.pkg`)
  - Windows (`x64`): CRAN official installer (`https://cloud.r-project.org/bin/windows/base/old/4.6.2/R-4.6.2-win.exe`)

---

## 2. Locked R Packages (`renv.lock` — 127 CRAN Snapshot Packages)

All R package dependencies are restored from the CRAN snapshot **`2026-12-10`** (`https://p3m.dev/cran/2026-12-10` / CRAN Archive).

### Special Attribution & Copyleft Notices

- **`Rtsne` (`0.17` — 4-clause BSD / BSD-style):**
  > *This product includes software developed by the Delft University of Technology.*
  > (Copyright (c) 2014, Laurens van der Maaten, Delft University of Technology; `Rtsne` R wrapper Copyright (c) 2014, Jesse Krijthe.)
- **`dqrng` (`0.4.1` — AGPL-3):** Transitive dependency of `Seurat` via `uwot`. For local desktop execution, AGPL-3 adds no restrictions beyond standard GPL-3 source availability; if you deploy scRNA Studio as a networked service, AGPL-3 requires making complete corresponding source code available to remote users (satisfied by linking to the public scRNA Studio repository).
- **Strong copyleft (`GPL-2`, `GPL-3`, `GPL (>= 2)`, `GPL (>= 3)`):** Bundled packages such as `Matrix`, `shinyFiles`, `igraph`, `Rcpp`, `httpuv`, `htmltools`, `cowplot`, `pls`, `ggridges`, `presto`, `uwot`, `irlba`, `sctransform`, `RANN`, `RcppHNSW`, `scattermore`, `ggrepel`, and `MASS` are distributed under GPL terms.
- **Weak copyleft & Mozilla copyleft:** `globals` and `parallelly` (`LGPL >= 2.1`); `data.table` and `RSpectra` (`MPL-2.0`); `spam` (`LGPL-2 | BSD-3-Clause`).

### Complete Package Inventory (`renv.lock`)

| Package | Version | License |
|---|---|---|
| `askpass` | `1.2.1` | MIT + file LICENSE |
| `base64enc` | `0.1-6` | GPL-2 \| GPL-3 |
| `BH` | `1.90.0-1` | BSL-1.0 |
| `bit` | `4.6.0` | GPL-2 \| GPL-3 |
| `bit64` | `4.8.6` | GPL-2 \| GPL-3 |
| `bslib` | `0.12.0` | MIT + file LICENSE |
| `cachem` | `1.1.0` | MIT + file LICENSE |
| `callr` | `3.8.0` | MIT + file LICENSE |
| `cli` | `3.6.6` | MIT + file LICENSE |
| `cluster` | `2.1.8.3` | GPL (>= 2) |
| `codetools` | `0.2-20` | GPL |
| `commonmark` | `2.0.0` | BSD_2_clause + file LICENSE |
| `cowplot` | `1.2.0` | GPL-2 |
| `cpp11` | `0.5.5` | MIT + file LICENSE |
| `crosstalk` | `1.2.2` | MIT + file LICENSE |
| `curl` | `8.2.0` | MIT + file LICENSE |
| `data.table` | `1.18.6.1` | MPL-2.0 \| file LICENSE |
| `digest` | `0.6.39` | GPL (>= 2) |
| `dotCall64` | `1.2` | GPL (>= 2) |
| `dplyr` | `1.2.1` | MIT + file LICENSE |
| `dqrng` | `0.4.1` | AGPL-3 |
| `DT` | `0.34.0` | MIT + file LICENSE |
| `evaluate` | `1.0.5` | MIT + file LICENSE |
| `farver` | `2.1.2` | MIT + file LICENSE |
| `fastDummies` | `1.7.6` | MIT + file LICENSE |
| `fastmap` | `1.2.0` | MIT + file LICENSE |
| `FNN` | `1.1.4.1` | GPL (>= 2) |
| `fontawesome` | `0.5.3` | MIT + file LICENSE |
| `fs` | `2.1.0` | MIT + file LICENSE |
| `future` | `1.83.0` | Apache License (>= 2) |
| `future.apply` | `1.21.0` | GPL (>= 2) |
| `generics` | `0.1.4` | MIT + file LICENSE |
| `ggplot2` | `4.0.5` | MIT + file LICENSE |
| `ggrepel` | `0.9.8` | GPL-3 \| file LICENSE |
| `ggridges` | `0.5.7` | GPL-2 \| file LICENSE |
| `globals` | `0.20.0` | LGPL (>= 2.1) |
| `glue` | `1.8.1` | MIT + file LICENSE |
| `gridExtra` | `2.3.1` | GPL (>= 2) |
| `gtable` | `0.3.6` | MIT + file LICENSE |
| `hdf5r` | `1.3.16` | Apache License 2.0 \| file LICENSE |
| `highr` | `0.12` | GPL |
| `htmltools` | `0.5.9` | GPL (>= 2) |
| `htmlwidgets` | `1.6.4` | MIT + file LICENSE |
| `httpuv` | `1.6.17` | GPL (>= 2) \| file LICENSE |
| `httr` | `1.4.9` | MIT + file LICENSE |
| `ica` | `1.0-3` | GPL (>= 2) |
| `igraph` | `2.3.4` | GPL (>= 2) |
| `irlba` | `2.4.1` | GPL-3 |
| `isoband` | `0.3.0` | MIT + file LICENSE |
| `jquerylib` | `0.1.4` | MIT + file LICENSE |
| `jsonlite` | `2.0.0` | MIT + file LICENSE |
| `KernSmooth` | `2.23-27` | Unlimited |
| `knitr` | `1.52` | GPL |
| `labeling` | `0.4.3` | MIT + file LICENSE \| Unlimited |
| `later` | `1.4.8` | MIT + file LICENSE |
| `lattice` | `0.23-1` | GPL (>= 2) |
| `lazyeval` | `0.2.3` | GPL-3 |
| `lifecycle` | `1.0.5` | MIT + file LICENSE |
| `listenv` | `1.1.0` | Apache License (>= 2) |
| `magrittr` | `2.0.5` | MIT + file LICENSE |
| `MASS` | `7.3-66` | GPL-2 \| GPL-3 |
| `Matrix` | `1.7-7` | GPL (>= 2) \| file LICENCE |
| `matrixStats` | `1.5.0` | Artistic-2.0 |
| `memoise` | `2.0.1` | MIT + file LICENSE |
| `mime` | `0.13` | GPL |
| `openssl` | `3.0.0` | MIT + file LICENSE |
| `otel` | `0.3.0` | MIT + file LICENSE |
| `parallelly` | `1.50.0` | LGPL (>= 2.1) |
| `patchwork` | `1.3.2` | MIT + file LICENSE |
| `pbapply` | `1.7-5` | GPL (>= 2) |
| `pillar` | `1.11.1` | MIT + file LICENSE |
| `pkgconfig` | `2.0.3` | MIT + file LICENSE |
| `pls` | `2.9-0` | GPL-2 |
| `plyr` | `1.8.9` | MIT + file LICENSE |
| `png` | `0.1-9` | GPL-2 \| GPL-3 |
| `presto` | `1.1.0` | GPL-3 |
| `processx` | `3.10.0` | MIT + file LICENSE |
| `progressr` | `1.1.0` | Apache License (>= 2) |
| `promises` | `1.5.0` | MIT + file LICENSE |
| `ps` | `1.9.3` | MIT + file LICENSE |
| `purrr` | `1.2.2` | MIT + file LICENSE |
| `R6` | `2.6.1` | MIT + file LICENSE |
| `RANN` | `2.6.3` | GPL (>= 3) |
| `rappdirs` | `0.3.4` | MIT + file LICENSE |
| `RColorBrewer` | `1.1-3` | Apache License 2.0 |
| `Rcpp` | `1.1.2` | GPL (>= 2) |
| `RcppAnnoy` | `0.0.23` | GPL (>= 2) |
| `RcppArmadillo` | `15.8.0-1` | GPL (>= 2) |
| `RcppEigen` | `0.5.0.1-1` | GPL (>= 2) \| file LICENSE |
| `RcppHNSW` | `0.7.0` | GPL (>= 3) |
| `RcppProgress` | `0.4.2` | GPL (>= 3) |
| `RcppThread` | `2.4.0` | MIT + file LICENSE |
| `renv` | `1.3.1` | MIT + file LICENSE |
| `reshape2` | `1.4.5` | MIT + file LICENSE |
| `rlang` | `1.3.0` | MIT + file LICENSE |
| `rmarkdown` | `2.32` | MIT + file LICENSE |
| `RSpectra` | `0.16-2` | MPL (>= 2) |
| `Rtsne` | `0.17` | file LICENSE |
| `S7` | `1.0.1` | MIT + file LICENSE |
| `sass` | `0.5.0` | MIT + file LICENSE |
| `scales` | `1.4.0` | MIT + file LICENSE |
| `scattermore` | `1.2` | GPL (>= 3) |
| `sctransform` | `0.4.3` | GPL-3 \| file LICENSE |
| `Seurat` | `6.0.1` | MIT + file LICENSE |
| `SeuratObject` | `5.4.0` | MIT + file LICENSE |
| `shiny` | `1.15.0` | MIT + file LICENSE |
| `shinyFiles` | `0.9.4` | GPL (>= 2) |
| `sitmo` | `2.0.2` | MIT + file LICENSE |
| `sourcetools` | `0.1.7-2` | MIT + file LICENSE |
| `sp` | `2.2-4` | GPL (>= 2) |
| `spam` | `2.11-4` | LGPL-2 \| BSD_3_clause + file LICENSE |
| `stringi` | `1.8.9` | file LICENSE |
| `stringr` | `1.6.0` | MIT + file LICENSE |
| `sys` | `3.4.3` | MIT + file LICENSE |
| `tibble` | `3.3.1` | MIT + file LICENSE |
| `tidyr` | `1.3.2` | MIT + file LICENSE |
| `tidyselect` | `1.2.1` | MIT + file LICENSE |
| `tinytex` | `0.62` | MIT + file LICENSE |
| `utf8` | `1.2.6` | Apache License (== 2.0) \| file LICENSE |
| `uwot` | `0.2.5` | GPL (>= 3) |
| `vctrs` | `0.7.3` | MIT + file LICENSE |
| `viridisLite` | `0.4.3` | MIT + file LICENSE |
| `watcher` | `0.2.3` | MIT + file LICENSE |
| `withr` | `3.0.3` | MIT + file LICENSE |
| `xfun` | `0.63` | MIT + file LICENSE |
| `xtable` | `1.8-8` | GPL (>= 2) |
| `yaml` | `2.3.12` | BSD_3_clause + file LICENSE |

---

## 3. Optional Local AI Runtime

- **Ollama (`v0.40.21`) & `llama.cpp` helpers** — Licensed under the **MIT License**.
- Linux and Windows desktop installers bundle the CPU and Vulkan backends from the upstream Ollama distribution along with an embedded `cuda-manifest.json`. macOS installers include the Darwin runtime with Metal support for Apple Silicon and CPU support on Intel. See the accompanying `LICENSE`, `*_LICENSE`, and `*_NOTICE` files.
- **Optional on-demand NVIDIA CUDA archives (`cuda12` / `cuda13`):** Users with compatible NVIDIA GPUs on Linux or Windows may optionally download one matching CUDA backend archive verified by its pinned SHA-256 digest into scRNA Studio's private per-user runtime directory (`$XDG_DATA_HOME/scRNAStudio/ollama/` on Linux; `%LOCALAPPDATA%\scRNAStudio\ollama\` on Windows). Each archive includes `notices/OLLAMA_LICENSE`, `notices/LLAMA_CPP_LICENSE`, `notices/CUDA_NOTICE.txt`, and `notices/THIRD_PARTY_LICENSES.md`.
- The NVIDIA CUDA runtime and math libraries (`libcudart`, `libcublas`, `libcublasLt`, and for CUDA 13 `libnvrtc`, `libnvrtc-builtins`, `libnvJitLink`, `libnvfatbin`, or their Windows DLL equivalents) are redistributed unmodified in binary form from Ollama `v0.40.21` strictly for private, application-specific installation by scRNA Studio, subject to NVIDIA's terms for [CUDA 12.8](https://docs.nvidia.com/cuda/archive/12.8.1/eula/index.html) and [CUDA 13.0](https://docs.nvidia.com/cuda/archive/13.0.2/eula/index.html) (CUDA Toolkit Supplement, Attachment A). The scRNA Studio MIT license applies only to Studio's own code. Graphics drivers are supplied by the host system.

---

## 4. Bundled Reference Data & Demo Dataset

- **Gene Alias & CD-Nomenclature Reference (`analysis/inst/extdata/gene-aliases.tsv.gz`):** Built offline via [`tools/build-gene-aliases.R`](tools/build-gene-aliases.R) from public-domain / CC0 gene nomenclature and homology tables published by the **HUGO Gene Nomenclature Committee (HGNC)** (`https://www.genenames.org/`) and **Mouse Genome Informatics (MGI)** (`https://www.informatics.jax.org/`).
- **PBMC 3k (`demo/pbmc3k/`):** 10x Genomics *3k PBMCs from a Healthy Donor* (2016), licensed under **CC BY 4.0** (Creative Commons Attribution 4.0 International). See [`demo/README.md`](demo/README.md) for dataset URLs and SHA-256 verification.

---

## 5. Linux AppImage & Debian Bundled System Libraries

- On Linux, the `.AppImage` and `.deb` bundle shared runtime libraries from **Ubuntu 22.04 LTS (`jammy`)** (standard FOSS licenses including `GPL`, `LGPL`, `MIT`, `BSD`, `Apache-2.0`, `Zlib`, and `Bitstream Vera / DejaVu` fonts for `fonts-dejavu-core`), together with each owning Debian package's `/usr/share/doc/<pkg>/copyright` notice under `usr/share/doc/` in the AppImage and `/opt/scrna-studio/share/doc/` in the Debian package.
- CA certificates in the Linux bundle include `/usr/share/doc/ca-certificates/copyright`.

---

## 6. Corresponding Source Availability

Complete corresponding source code for all scRNA Studio code and bundled copyleft binaries is available at:

- **scRNA Studio source & lockfile:** <https://github.com/rustlluk/scRNA-Studio> (and [`renv.lock`](renv.lock))
- **R `4.6.2` source tarball:** <https://cran.r-project.org/src/base/R-4/R-4.6.2.tar.gz>
- **CRAN package sources (snapshot `2026-12-10`):** <https://p3m.dev/cran/2026-12-10> and <https://cran.r-project.org/src/contrib/Archive/>
- **Ollama `v0.40.21` source:** <https://github.com/ollama/ollama/tree/v0.40.21>
- **Ubuntu `22.04` (`jammy`) system package sources:** <https://packages.ubuntu.com/jammy/> and `apt-get source <package>`
