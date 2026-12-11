locate_input <- function(folder, names) {
    candidates <- file.path(folder, names)
    found <- candidates[file.exists(candidates) & !dir.exists(candidates)]
    if (!length(found)) {
        stop("Missing ", paste(names, collapse = " or "), " in ", basename(folder), ".", call. = FALSE)
    }
    found[[1L]]
}

read_input <- function(path, reader) {
    connection <- if (endsWith(path, ".gz")) gzfile(path, "rt") else file(path, "rt")
    on.exit(close(connection))
    reader(connection)
}

check_labels <- function(labels, kind, unique = TRUE) {
    if (anyNA(labels) || any(!nzchar(labels)) || (unique && anyDuplicated(labels))) {
        stop("Invalid ", kind, " labels. Check for empty or duplicate values.", call. = FALSE)
    }
}

matrix_names <- c("matrix.mtx.gz", "matrix.mtx")
feature_names <- c("features.tsv.gz", "features.tsv", "genes.tsv.gz", "genes.tsv")
barcode_names <- c("barcodes.tsv.gz", "barcodes.tsv")

has_count_files <- function(folder) {
    paths <- file.path(folder, c(matrix_names, feature_names, barcode_names))
    any(file.exists(paths) & !dir.exists(paths))
}

count_subfolders <- function(folder) {
    folders <- list.dirs(folder, recursive = FALSE)
    sort(folders[vapply(folders, has_count_files, logical(1))], method = "radix")
}

#' Read a 10x folder or combine its count subfolders
#'
#' @param folder A 10x count folder or a parent containing 10x sample folders with matching features.
#' @return An imported count sample. For multiple samples, cell IDs include the source folder name.
#' @export
read_count_folder <- function(folder) {
    folder <- normalizePath(folder, winslash = "/", mustWork = TRUE)
    if (!dir.exists(folder)) stop("Select a folder.", call. = FALSE)
    if (has_count_files(folder)) return(read_count_sample(folder))

    folders <- count_subfolders(folder)
    if (!length(folders)) {
        stop("Choose a 10x count folder or a parent folder containing 10x count subfolders.",
             call. = FALSE)
    }
    if (length(folders) == 1L) return(read_count_sample(folders[[1L]]))
    combine_count_folders(folder, folders)
}

combine_count_folders <- function(folder, folders) {
    samples <- lapply(folders, read_count_sample)
    features <- samples[[1L]]$features
    feature_labels <- rownames(samples[[1L]]$counts)
    for (i in seq_along(samples)) {
        sample <- samples[[i]]
        wells <- sample$wells
        feature_order <- match(features$id, sample$features$id)
        if (nrow(features) != nrow(sample$features) || anyNA(feature_order) ||
            !identical(features$name, sample$features$name[feature_order])) {
            stop("The features in ", sample$name, " do not match those in ", samples[[1L]]$name,
                 ". Use samples with the same gene reference.", call. = FALSE)
        }

        wells$well <- paste(wells$sample, wells$barcode, sep = "-")
        counts <- sample$counts
        if (!identical(feature_order, seq_len(nrow(features)))) counts <- counts[feature_order, , drop = FALSE]
        dimnames(counts) <- list(feature_labels, wells$well)
        samples[[i]]$wells <- wells
        samples[[i]]$counts <- counts
    }

    check_labels(unlist(lapply(samples, function(sample) sample$wells$well), use.names = FALSE), "combined cell ID")
    list(name = basename(folder), counts = do.call(cbind, lapply(samples, `[[`, "counts")),
         features = features, wells = do.call(rbind, lapply(samples, `[[`, "wells")),
         sources = unlist(lapply(samples, `[[`, "sources")))
}

#' Read a count sample
#'
#' @param path A 10x matrix folder, H5 file, CSV/TSV count table, or RDS
#'   containing a count matrix or a Seurat object with raw RNA counts.
#' @return A count sample containing sparse raw counts, feature and cell metadata, and source paths.
#' @export
read_count_sample <- function(path) {
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (dir.exists(path)) {
        matrix_path <- locate_input(path, matrix_names)
        features_path <- locate_input(path, feature_names)
        barcodes_path <- locate_input(path, barcode_names)

        read_tsv <- function(file) {
            utils::read.delim(file, header = FALSE, quote = "", comment.char = "",
                              colClasses = "character", na.strings = NULL)
        }
        counts <- read_input(matrix_path, Matrix::readMM)
        features <- read_input(features_path, read_tsv)
        barcodes <- read_input(barcodes_path, read_tsv)
        if (nrow(counts) != nrow(features) || ncol(counts) != nrow(barcodes)) {
            stop("Matrix dimensions do not match the feature and barcode lists.", call. = FALSE)
        }
        if (ncol(features) < 2L || ncol(barcodes) != 1L) {
            stop("Expected feature IDs and names, and one barcode per row.", call. = FALSE)
        }
        keep <- if (ncol(features) >= 3L) features[[3L]] == "Gene Expression" else rep(TRUE, nrow(features))
        features <- data.frame(id = features[[1L]][keep], name = features[[2L]][keep])
        check_labels(features$id, "feature ID")
        check_labels(features$name, "feature name", unique = FALSE)
        check_labels(barcodes[[1L]], "barcode")
        counts <- methods::as(counts, "CsparseMatrix")[keep, , drop = FALSE]
        dimnames(counts) <- list(make.unique(features$name), barcodes[[1L]])
        source <- matrix_path
    } else if (grepl("\\.(h5|hdf5)$", path, ignore.case = TRUE)) {
        counts <- Seurat::Read10X_h5(path)
        if (is.list(counts)) {
            counts <- counts[["Gene Expression"]]
            if (is.null(counts)) {
                stop("This H5 file needs a single Gene Expression count matrix.", call. = FALSE)
            }
        }
        check_labels(rownames(counts), "feature")
        check_labels(colnames(counts), "barcode")
        features <- data.frame(id = NA_character_, name = rownames(counts))
        source <- path
    } else {
        extension <- tolower(tools::file_ext(path))
        if (extension == "rds") {
            input <- readRDS(path)
            if (inherits(input, "Seurat")) {
                sample <- count_sample_from_seurat(input, basename(path))
                sample$sources <- stats::setNames(path, sample$name)
                return(sample)
            }
        } else if (extension %in% c("csv", "tsv")) {
            reader <- if (extension == "csv") utils::read.csv else utils::read.delim
            table <- reader(path, row.names = NULL, check.names = FALSE, colClasses = "character")
            if (ncol(table) < 2L || !nrow(table)) {
                stop("Include a gene column followed by at least one cell column.", call. = FALSE)
            }
            values <- as.matrix(table[-1L])
            input <- matrix(suppressWarnings(as.numeric(values)), nrow = nrow(values),
                            dimnames = list(table[[1L]], names(table)[-1L]))
        } else {
            stop("Select a 10x folder, H5 count matrix, CSV/TSV count table, or count RDS.", call. = FALSE)
        }
        if ((!is.matrix(input) || !is.numeric(input)) &&
            !inherits(input, c("dMatrix", "iMatrix"))) {
            stop("The file needs a numeric count matrix or a Seurat object with raw RNA counts.", call. = FALSE)
        }
        counts <- methods::as(methods::as(input, "dMatrix"), "CsparseMatrix")
        if (!inherits(counts, "generalMatrix")) counts <- methods::as(counts, "generalMatrix")
        return(count_sample(counts, path))
    }

    count_sample(counts, path, features, source)
}

count_sample <- function(counts, path, features = NULL, source = path) {
    if (!nrow(counts) || !ncol(counts)) {
        stop("The input has no gene expression counts or barcodes.", call. = FALSE)
    }
    if (!inherits(counts, "dgCMatrix") ||
        any(!is.finite(counts@x) | counts@x < 0 | counts@x != trunc(counts@x))) {
        stop("Expected a sparse matrix of nonnegative integer counts.", call. = FALSE)
    }
    if (is.null(rownames(counts)) || is.null(colnames(counts))) {
        stop("The count matrix needs gene names and barcodes.", call. = FALSE)
    }
    check_labels(rownames(counts), "feature")
    check_labels(colnames(counts), "barcode")
    if (is.null(features)) features <- data.frame(id = NA_character_, name = rownames(counts))

    name <- basename(path)
    list(
        name = name,
        counts = counts,
        features = features,
        wells = data.frame(well = colnames(counts), barcode = colnames(counts),
                           sample = name),
        sources = stats::setNames(source, name)
    )
}
