#' Attach cell metadata from a delimited table
#'
#' @param sample Imported count sample.
#' @param path CSV or tab-delimited file keyed by well, cell_id, barcode, or sample.
#' @return The sample with metadata aligned to the count matrix columns.
#' @export
attach_count_metadata <- function(sample, path) {
    reader <- if (grepl("\\.(tsv|txt)$", path, ignore.case = TRUE)) utils::read.delim else utils::read.csv
    metadata <- reader(path, check.names = FALSE, colClasses = "character", na.strings = "")
    check_labels(names(metadata), "metadata column")
    keys <- intersect(c("well", "cell_id", "barcode", "sample"), names(metadata))
    if (!length(keys) || ncol(metadata) < 2L || !nrow(metadata)) {
        stop("Supply a well, cell_id, barcode, or sample column and at least one annotation column.", call. = FALSE)
    }
    if (all(c("barcode", "well") %in% keys) && !"cell_id" %in% keys &&
        !all(metadata$well %in% sample$wells$well)) {
        if ("plate_well" %in% names(metadata)) {
            stop("Supply only one well label column for a barcode-to-well mapping.", call. = FALSE)
        }
        names(metadata)[names(metadata) == "well"] <- "plate_well"
        keys <- setdiff(keys, "well")
        labels <- trimws(metadata$plate_well)
        coordinates <- plate_label_coordinates(labels)
        if (any(!is.na(coordinates$well_row))) {
            if (!any(tolower(names(metadata)) %in% c("row", "well_row"))) {
                metadata$well_row <- coordinates$well_row
            }
            if (!any(tolower(names(metadata)) %in% c("column", "col", "well_column", "well_col"))) {
                metadata$well_column <- coordinates$well_column
            }
        }
    }
    key <- keys[[1L]]
    annotations <- setdiff(names(metadata), key)
    lookup <- sample$wells[[if (key == "cell_id") "well" else key]]
    source <- metadata[[key]]
    if (key == "barcode" && "sample" %in% names(metadata)) {
        check_labels(metadata$sample, "metadata sample", unique = FALSE)
        source <- paste(metadata$sample, source, sep = "\r")
        lookup <- paste(sample$wells$sample, lookup, sep = "\r")
        annotations <- setdiff(annotations, "sample")
    }
    check_labels(metadata[[key]], paste("metadata", key), unique = FALSE)
    check_labels(source, paste("metadata", key, "key"))
    if (!length(annotations)) stop("Supply at least one annotation column.", call. = FALSE)
    if (!all(source %in% lookup)) {
        stop("Some metadata keys are absent from the count matrix. Check the imported cell or sample IDs.", call. = FALSE)
    }
    if (key == "barcode" && anyDuplicated(lookup[lookup %in% source])) {
        stop("Some barcodes occur in several samples. Include a sample column or use well IDs.", call. = FALSE)
    }
    rows <- match(lookup, source)
    matched <- !is.na(rows)
    for (column in annotations) {
        sample <- set_count_metadata(sample, column, sample$wells$well[matched], metadata[[column]][rows[matched]])
    }
    sample
}

#' Edit an annotation for selected cells
#'
#' @param sample Imported count sample.
#' @param column Annotation column to create or update.
#' @param wells Cell IDs to update.
#' @param values Character annotations, one per cell or a single shared value.
#' @return The updated count sample.
#' @export
set_count_metadata <- function(sample, column, wells, values) {
    reserved <- c("well", "barcode", "sample", "stage", "detected_genes", "total_counts", "percent_mito",
                  "marker_excluded", "retained", "nCount_RNA", "nFeature_RNA", "orig.ident",
                  "seurat_clusters", "integration_source", "source_dataset")
    if (length(column) != 1L || is.na(column) || !nzchar(trimws(column)) || column %in% reserved) {
        stop("Enter a new or editable metadata column name.", call. = FALSE)
    }
    rows <- match(wells, sample$wells$well)
    if (!length(rows) || anyNA(rows) || anyDuplicated(rows) || !length(values) %in% c(1L, length(rows))) {
        stop("Select valid cell IDs and supply one annotation per cell or a shared value.", call. = FALSE)
    }
    annotations <- if (column %in% names(sample$wells)) as.character(sample$wells[[column]]) else
        rep(NA_character_, nrow(sample$wells))
    annotations[rows] <- as.character(values)
    sample$wells[[column]] <- annotations
    sample
}

#' Detect whether an imported count sample uses plate coordinates
#'
#' @param sample Imported count sample.
#' @return Logical scalar indicating whether plate row/column coordinates are present.
#' @export
is_plate_dataset <- function(sample) {
    if (!is.list(sample) || !is.data.frame(sample$wells) || !nrow(sample$wells)) return(FALSE)
    if (!is.null(sample$barcode_labels)) return(TRUE)
    cols <- names(sample$wells)
    lower <- tolower(cols)
    row_idx <- match(c("well_row", "row"), lower)
    row_idx <- row_idx[!is.na(row_idx)]
    col_idx <- match(c("well_column", "well_col", "column", "col"), lower)
    col_idx <- col_idx[!is.na(col_idx)]
    if (!length(row_idx) || !length(col_idx)) return(FALSE)
    r_vals <- trimws(as.character(sample$wells[[cols[[row_idx[[1L]]]]]]))
    c_vals <- trimws(as.character(sample$wells[[cols[[col_idx[[1L]]]]]]))
    any(!is.na(r_vals) & nzchar(r_vals) & !is.na(c_vals) & nzchar(c_vals))
}

select_count_wells <- function(wells, stage = "All", organ = "All", filters = list(), exclude = list()) {
    if (!is.null(stage) && !identical(stage, "All")) filters$stage <- stage
    if (!is.null(organ) && !identical(organ, "All")) filters$organ <- organ
    for (column in names(filters)) {
        if (!column %in% names(wells)) stop("Unknown metadata column: ", column, call. = FALSE)
        wells <- wells[wells[[column]] %in% filters[[column]], , drop = FALSE]
    }
    for (column in names(exclude)) {
        if (!column %in% names(wells)) stop("Unknown metadata column: ", column, call. = FALSE)
        values <- exclude[[column]]
        if (length(values)) wells <- wells[!(wells[[column]] %in% values), , drop = FALSE]
    }
    wells
}

merge_exclusions <- function(a = list(), b = list()) {
    cols <- union(names(a), names(b))
    out <- stats::setNames(lapply(cols, function(col) {
        vals <- unique(as.character(c(a[[col]], b[[col]])))
        vals[!is.na(vals) & nzchar(vals)]
    }), cols)
    out[lengths(out) > 0L]
}

count_groups <- function(wells, group_by = "") {
    if (group_by %in% c("", "None") && !group_by %in% names(wells)) return(list(All = seq_len(nrow(wells))))
    if (!group_by %in% names(wells)) {
        legacy <- tolower(group_by)
        if (!legacy %in% names(wells)) stop("Unknown grouping column: ", group_by, call. = FALSE)
        group_by <- legacy
    }
    values <- as.character(wells[[group_by]])
    missing <- is.na(values) | !nzchar(values)
    groups <- split(which(!missing), values[!missing])
    if (any(missing)) groups[[utils::tail(make.unique(c(names(groups), "Unassigned")), 1L)]] <- which(missing)
    groups
}

table_metadata <- function(metadata, reserved) {
    names(metadata) <- utils::tail(make.unique(c(reserved, names(metadata))), ncol(metadata))
    metadata
}

settings_text <- function(settings) {
    if (!length(settings)) "" else paste(utils::capture.output(dput(settings)), collapse = " ")
}
