cycle_settings <- list(s_genes = c("Gene1", "Gene2"), g2m_genes = c("Gene36", "Gene37"),
                       g0_percentile = 0.2, score_seed = 1L, regression = "difference")
reference <- Seurat::NormalizeData(Seurat::CreateSeuratObject(project$counts), verbose = FALSE)
reference <- Seurat::CellCycleScoring(reference, s.features = cycle_settings$s_genes,
                                      g2m.features = cycle_settings$g2m_genes, ctrl = 2L, nbin = 24L,
                                      seed = cycle_settings$score_seed)
actual <- cluster_sample(project, qc_settings, dimensions = 6L, variable_features = 100L,
                         cell_cycle = cycle_settings)
variable <- SeuratObject::VariableFeatures(actual)
expected_scaling <- Seurat::ScaleData(actual, features = variable, vars.to.regress = "CC.Difference", verbose = FALSE)
plain_scaling <- Seurat::ScaleData(actual, features = variable, verbose = FALSE)
scaled <- function(object) SeuratObject::LayerData(object, assay = "RNA", layer = "scale.data")
stopifnot(isTRUE(all.equal(actual$CC.Difference, actual$S.Score - actual$G2M.Score)),
          isTRUE(all.equal(scaled(actual), scaled(expected_scaling))),
          !isTRUE(all.equal(scaled(actual), scaled(plain_scaling))))
cutoffs <- c(S = stats::quantile(reference$S.Score, 0.2, names = FALSE),
             G2M = stats::quantile(reference$G2M.Score, 0.2, names = FALSE))
phase <- as.character(reference$Phase)
phase[reference$S.Score < cutoffs[["S"]] & reference$G2M.Score < cutoffs[["G2M"]]] <- "G0"
stopifnot(isTRUE(all.equal(actual$S.Score, reference$S.Score)),
          isTRUE(all.equal(actual$G2M.Score, reference$G2M.Score)),
          identical(as.character(actual$CellCyclePhase), phase),
          isTRUE(all.equal(SeuratObject::Misc(actual, slot = "studio_cell_cycle")$cutoffs, cutoffs)),
          sum(cell_cycle_table(actual)$Cells) == ncol(actual))
