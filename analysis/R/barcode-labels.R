barcode_label_columns <- function(columns) {
    keys <- tolower(gsub("[^[:alnum:]]", "", columns))
    find <- function(options) {
        hits <- which(keys %in% options)
        if (length(hits) == 1L) hits else NA_integer_
    }
    stats::setNames(c(find(c("barcode", "sequence", "barcodesequence", "rawbarcode")),
                      find(c("well", "wellid", "platewell", "cellid", "cellname", "celllabel")),
                      find(c("sample", "sampleid"))), c("barcode", "label", "sample"))
}

read_barcode_labels <- function(path, nrows = -1L) {
    reader <- if (grepl("\\.(tsv|txt)$", path, ignore.case = TRUE)) utils::read.delim else utils::read.csv
    reader(path, row.names = NULL, check.names = FALSE, colClasses = "character",
           na.strings = "", nrows = nrows)
}

#' Find barcode label tables alongside a count folder
#'
#' @param folder Opened count folder or parent containing count subfolders.
#' @return Paths of CSV and TSV files with a recognized barcode and cell-label header.
#' @export
find_barcode_label_tables <- function(folder) {
    paths <- list.files(folder, pattern = "\\.(csv|tsv|txt)$", ignore.case = TRUE, full.names = TRUE)
    parent <- normalizePath(folder, winslash = "/", mustWork = TRUE)
    paths[vapply(paths, function(path) {
        if (dir.exists(path) || !identical(dirname(normalizePath(path, winslash = "/", mustWork = FALSE)), parent)) {
            return(FALSE)
        }
        tryCatch(!anyNA(barcode_label_columns(names(read_barcode_labels(path, nrows = 0L)))[1:2]),
                 error = function(e) FALSE)
    }, logical(1L))]
}

plate_label_coordinates <- function(labels) {
    standard <- !is.na(labels) & grepl("^[[:alpha:]]+[-_: ]*[[:digit:]]+$", labels)
    list(well_row = ifelse(standard, sub("^([[:alpha:]]+).*", "\\1", labels), NA_character_),
         well_column = ifelse(standard, sub("^.*?([[:digit:]]+)$", "\\1", labels, perl = TRUE), NA_character_))
}

add_plate_coordinates <- function(sample, cells, labels) {
    rows <- match(cells, sample$wells$well)
    previous <- sample$wells$plate_well[rows]
    original <- plate_label_coordinates(if (is.null(previous)) rep(NA_character_, length(cells)) else previous)
    proposed <- plate_label_coordinates(labels)
    sample <- set_count_metadata(sample, "plate_well", cells, labels)
    for (field in names(proposed)) {
        existing <- sample$wells[[field]][rows]
        if (is.null(existing)) existing <- rep(NA_character_, length(cells))
        # Refresh generated coordinates while preserving independently curated values.
        generated <- !is.na(original[[field]]) & !is.na(existing) & existing == original[[field]]
        update <- generated | (is.na(existing) & !is.na(proposed[[field]]))
        if (any(update)) sample <- set_count_metadata(sample, field, cells[update], proposed[[field]][update])
    }
    sample
}

#' Rename count matrix columns from a barcode label table
#'
#' @param sample Imported count sample.
#' @param path CSV or TSV with a barcode or Sequence column and a well, wellID,
#'   or cell label column. An optional sample column limits matches by sample.
#' @return The sample with renamed count columns and matching cell IDs in its
#'   metadata. Raw barcodes are kept. Unlisted barcodes retain their existing IDs.
#' @export
rename_count_cells <- function(sample, path) {
    mapping <- read_barcode_labels(path)
    columns <- barcode_label_columns(names(mapping))
    if (anyNA(columns[1:2]) || !nrow(mapping)) {
        stop("Supply a barcode or Sequence column and a well, wellID, or cell label column.", call. = FALSE)
    }
    barcodes <- trimws(mapping[[columns[["barcode"]]]])
    labels <- trimws(mapping[[columns[["label"]]]])
    check_labels(barcodes, "mapping barcode", unique = FALSE)
    check_labels(labels, "mapping cell label", unique = FALSE)
    wells <- sample$wells
    source <- barcodes
    lookup <- wells$barcode
    if (!is.na(columns[["sample"]])) {
        samples <- trimws(mapping[[columns[["sample"]]]])
        check_labels(samples, "mapping sample", unique = FALSE)
        source <- paste(samples, barcodes, sep = "\r")
        lookup <- paste(wells$sample, wells$barcode, sep = "\r")
    }
    check_labels(source, "mapping barcode key")
    matches <- match(lookup, source)
    matched <- !is.na(matches)
    if (!any(matched)) stop("No mapping barcodes match the imported count columns.", call. = FALSE)
    assigned <- labels[matches[matched]]
    ids <- wells$well
    ids[matched] <- if (length(unique(wells$sample)) > 1L) paste(wells$sample[matched], assigned, sep = "-") else assigned
    check_labels(ids, "mapped cell ID")
    sample <- add_plate_coordinates(sample, wells$well[matched], assigned)
    sample$wells$well <- ids
    colnames(sample$counts) <- ids
    sample$barcode_labels <- list(file = basename(path), matched = sum(matched), total = length(ids))
    sample
}
