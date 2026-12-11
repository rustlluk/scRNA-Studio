# Regenerate analysis/inst/extdata/gene-aliases.tsv.gz from official HGNC and MGI tables.
# Usage:
#   Rscript --vanilla tools/build-gene-aliases.R [hgnc.txt mgi_hom.rpt mgi_mrk.rpt]
# When paths are omitted, downloads the latest public-domain tables from HGNC and MGI.

args <- commandArgs(trailingOnly = TRUE)

hgnc_url <- "https://storage.googleapis.com/public-download-files/hgnc/tsv/tsv/hgnc_complete_set.txt"
mgi_hom_url <- "https://www.informatics.jax.org/downloads/reports/HOM_MouseHumanSequence.rpt"
mgi_mrk_url <- "https://www.informatics.jax.org/downloads/reports/MRK_List2.rpt"

fetch_or_use <- function(index, url, ext) {
    if (length(args) >= index && nzchar(args[[index]]) && file.exists(args[[index]])) {
        return(args[[index]])
    }
    dest <- tempfile(fileext = ext)
    utils::download.file(url, dest, mode = "wb", quiet = TRUE)
    dest
}

hgnc_path <- fetch_or_use(1L, hgnc_url, ".txt")
mgi_hom_path <- fetch_or_use(2L, mgi_hom_url, ".rpt")
mgi_mrk_path <- fetch_or_use(3L, mgi_mrk_url, ".rpt")

read_tsv <- function(path) {
    utils::read.delim(path, sep = "\t", quote = "", comment.char = "",
                      stringsAsFactors = FALSE, check.names = FALSE,
                      colClasses = "character", fill = TRUE)
}

cat("Reading MGI homology...\n")
hom <- read_tsv(mgi_hom_path)
is_human <- hom[["Common Organism Name"]] == "human" & nzchar(hom[["HGNC ID"]])
is_mouse <- startsWith(hom[["Common Organism Name"]], "mouse") & nzchar(hom[["Symbol"]])
human_by_key <- split(hom[["HGNC ID"]][is_human], hom[["DB Class Key"]][is_human])
mouse_by_key <- split(hom[["Symbol"]][is_mouse], hom[["DB Class Key"]][is_mouse])
shared_keys <- intersect(names(human_by_key), names(mouse_by_key))
hgnc_to_mgi <- list()
for (k in shared_keys) {
    mice <- unique(mouse_by_key[[k]])
    for (hid in unique(human_by_key[[k]])) {
        hgnc_to_mgi[[hid]] <- unique(c(hgnc_to_mgi[[hid]], mice))
    }
}

cat("Reading MGI marker synonyms...\n")
mrk <- read_tsv(mgi_mrk_path)
mrk <- mrk[mrk[["Marker Type"]] == "Gene" & mrk[["Status"]] == "O" &
               nzchar(mrk[["Marker Synonyms (pipe-separated)"]]), , drop = FALSE]
mgi_syns <- stats::setNames(
    strsplit(mrk[["Marker Synonyms (pipe-separated)"]], "|", fixed = TRUE),
    mrk[["Marker Symbol"]]
)

# Supplement common FACS, CD isoform, and colloquial protein names not explicitly spelled
# in HGNC/MGI symbol columns (e.g. CD45RA, Integrin alpha4, L-selectin, E-cadherin, EpCAM).
curated <- list(
    SELL = list(primary = c("CD62L", "L-selectin"), extra = c("L selectin")),
    SELP = list(primary = c("CD62P", "P-selectin"), extra = c("P selectin")),
    SELE = list(primary = c("CD62E", "E-selectin"), extra = c("E selectin")),
    PTPRC = list(primary = c("CD45", "CD45RA", "CD45RO", "CD45RB", "B220"), extra = c("LCA")),
    IL7R = list(primary = c("CD127", "IL-7R", "IL7RA"), extra = c("IL-7Ralpha")),
    IL2RA = list(primary = c("CD25", "IL-2RA"), extra = c("IL-2Ralpha")),
    ITGAM = list(primary = c("CD11b", "Mac-1"), extra = c("Integrin alphaM", "Integrin alpha-M")),
    ITGAX = list(primary = c("CD11c"), extra = c("Integrin alphaX", "Integrin alpha-X")),
    ITGA4 = list(primary = c("CD49d", "VLA-4", "Integrin alpha4", "Integrin alpha-4"),
                 extra = c("Integrin alpha 4", "VLA4")),
    ITGA5 = list(primary = c("CD49e", "VLA-5", "Integrin alpha5", "Integrin alpha-5"),
                 extra = c("Integrin alpha 5")),
    ITGA6 = list(primary = c("CD49f", "VLA-6", "Integrin alpha6", "Integrin alpha-6"),
                 extra = c("Integrin alpha 6")),
    ITGAE = list(primary = c("CD103", "Integrin alphaE", "Integrin alpha-E"),
                 extra = c("Integrin alpha E")),
    ITGAL = list(primary = c("CD11a", "LFA-1", "Integrin alphaL", "Integrin alpha-L"),
                 extra = c("Integrin alpha L")),
    ITGB1 = list(primary = c("CD29", "Integrin beta1", "Integrin beta-1"),
                 extra = c("Integrin beta 1")),
    ITGB2 = list(primary = c("CD18", "Integrin beta2", "Integrin beta-2"),
                 extra = c("Integrin beta 2")),
    PDCD1 = list(primary = c("PD-1", "PD1", "CD279"), extra = character()),
    CD274 = list(primary = c("PD-L1", "PDL1", "B7-H1"), extra = character()),
    CDH1 = list(primary = c("E-cadherin", "CD324"), extra = c("E cadherin", "Ecadherin")),
    CDH2 = list(primary = c("N-cadherin", "CD325"), extra = c("N cadherin", "Ncadherin")),
    CDH5 = list(primary = c("VE-cadherin", "CD144"), extra = c("VE cadherin")),
    EPCAM = list(primary = c("EpCAM", "Ep-CAM", "CD326"), extra = c("TROP1")),
    MS4A1 = list(primary = c("CD20"), extra = character()),
    NCAM1 = list(primary = c("CD56", "NCAM"), extra = character()),
    PECAM1 = list(primary = c("CD31", "PECAM-1"), extra = character()),
    THY1 = list(primary = c("CD90", "Thy-1", "Thy1"), extra = character()),
    KIT = list(primary = c("CD117", "c-Kit", "cKit"), extra = character()),
    SDC1 = list(primary = c("CD138", "Syndecan-1"), extra = c("Syndecan 1")),
    MRC1 = list(primary = c("CD206", "Mannose receptor"), extra = character()),
    NT5E = list(primary = c("CD73"), extra = character()),
    ENTPD1 = list(primary = c("CD39"), extra = character()),
    ADGRE1 = list(primary = c("F4/80", "F480", "EMR1"), extra = character()),
    CTLA4 = list(primary = c("CTLA-4", "CD152"), extra = character()),
    HAVCR2 = list(primary = c("TIM-3", "TIM3", "CD366"), extra = character()),
    LAG3 = list(primary = c("LAG-3", "CD223"), extra = character()),
    TNFRSF4 = list(primary = c("OX40", "CD134"), extra = character()),
    TNFRSF9 = list(primary = c("4-1BB", "CD137"), extra = character()),
    TNFRSF18 = list(primary = c("GITR", "CD357"), extra = character()),
    CD40LG = list(primary = c("CD40L", "CD154", "CD40 ligand"), extra = character()),
    TBX21 = list(primary = c("T-bet", "Tbet"), extra = character()),
    RORC = list(primary = c("RORgt", "ROR-gamma-t"), extra = character()),
    MKI67 = list(primary = c("Ki-67", "Ki67"), extra = character()),
    CD8A = list(primary = c("CD8", "CD8alpha"), extra = character()),
    CD8B = list(primary = c("CD8beta"), extra = character()),
    CD3E = list(primary = c("CD3-epsilon"), extra = c("CD3")),
    CD3D = list(primary = c("CD3-delta"), extra = c("CD3")),
    CD3G = list(primary = c("CD3-gamma"), extra = c("CD3")),
    KLRB1 = list(primary = c("CD161"), extra = character()),
    FCGR3A = list(primary = c("CD16"), extra = character()),
    VCAM1 = list(primary = c("CD106", "VCAM-1"), extra = character()),
    ICAM1 = list(primary = c("CD54", "ICAM-1"), extra = character()),
    IFNG = list(primary = c("IFN-gamma", "IFNg", "IFNgamma"), extra = character()),
    TNF = list(primary = c("TNF-alpha", "TNFa", "TNFalpha"), extra = character()),
    IL17A = list(primary = c("IL-17", "IL-17A", "IL17"), extra = character()),
    TGFB1 = list(primary = c("TGF-beta1", "TGFb1"), extra = character()),
    GZMB = list(primary = c("Granzyme B", "GzmB"), extra = character())
)

cat("Reading HGNC...\n")
hgnc <- read_tsv(hgnc_path)
keep_noncoding <- c("XIST", "MALAT1", "NEAT1", "HOTAIR", "H19", "MEG3")
keep <- hgnc$status == "Approved" & nzchar(hgnc$symbol) & (
    hgnc$locus_group == "protein-coding gene" |
    nzchar(hgnc$cd) |
    hgnc$symbol %in% c(keep_noncoding, names(curated))
)
hgnc <- hgnc[keep, , drop = FALSE]

split_pipes <- function(x) {
    if (!length(x) || is.na(x) || !nzchar(x)) return(character())
    vals <- trimws(strsplit(x, "|", fixed = TRUE)[[1L]])
    vals[nzchar(vals)]
}

clean_tab <- function(x) gsub("[\t\r\n]+", " ", trimws(x))

n <- nrow(hgnc)
out_human <- hgnc$symbol
out_mouse <- character(n)
out_cd <- clean_tab(hgnc$cd)
out_aliases <- character(n)
out_primary <- character(n)
out_name <- clean_tab(hgnc$name)

for (i in seq_len(n)) {
    sym <- out_human[[i]]
    mice <- hgnc_to_mgi[[hgnc$hgnc_id[[i]]]]
    if (is.null(mice)) mice <- character()
    out_mouse[[i]] <- paste(mice, collapse = "|")

    cd <- out_cd[[i]]
    cur <- curated[[sym]]
    primary <- unique(c(if (nzchar(cd)) cd, if (!is.null(cur)) cur$primary))

    aliases <- primary
    if (!is.null(cur)) aliases <- c(aliases, cur$extra)
    aliases <- c(
        aliases,
        split_pipes(hgnc$alias_symbol[[i]]),
        split_pipes(hgnc$prev_symbol[[i]]),
        split_pipes(hgnc$alias_name[[i]])
    )
    for (ms in mice) {
        ms_syns <- mgi_syns[[ms]]
        if (!is.null(ms_syns)) aliases <- c(aliases, trimws(ms_syns))
    }
    aliases <- unique(clean_tab(aliases))
    aliases <- aliases[nzchar(aliases) & aliases != sym & !(aliases %in% mice) & nchar(aliases) <= 60L]
    if (length(aliases) > 16L) aliases <- aliases[seq_len(16L)]

    out_primary[[i]] <- paste(clean_tab(primary), collapse = "|")
    out_aliases[[i]] <- paste(aliases, collapse = "|")
}

mouse_only <- data.frame(
    human_symbol = c("", "", ""),
    mouse_symbol = c("Ly6a", "Ly6g", "Klrb1c"),
    cd = c("", "", ""),
    aliases = c("Sca-1|Sca1|Ly-6A/E", "Gr-1|Gr1|Ly-6G", "NK1.1|NK-1.1|CD161"),
    primary_aliases = c("Sca-1|Sca1", "Gr-1|Gr1", "NK1.1|NK-1.1"),
    name = c(
        "lymphocyte antigen 6 family member A",
        "lymphocyte antigen 6 family member G",
        "killer cell lectin-like receptor subfamily B member 1C"
    ),
    stringsAsFactors = FALSE
)

df <- rbind(
    data.frame(
        human_symbol = out_human,
        mouse_symbol = out_mouse,
        cd = out_cd,
        aliases = out_aliases,
        primary_aliases = out_primary,
        name = out_name,
        stringsAsFactors = FALSE
    ),
    mouse_only
)

dir.create("analysis/inst/extdata", recursive = TRUE, showWarnings = FALSE)
out_file <- "analysis/inst/extdata/gene-aliases.tsv.gz"
con <- gzfile(out_file, open = "wt", encoding = "UTF-8")
utils::write.table(df, con, sep = "\t", quote = FALSE, row.names = FALSE, col.names = TRUE)
close(con)
cat(sprintf("Wrote %d gene entries to %s (%d bytes).\n", nrow(df), out_file, file.info(out_file)$size))
