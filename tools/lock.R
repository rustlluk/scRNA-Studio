# Run inside the target R image. Print the lockfile to standard output.
snapshot <- commandArgs(trailingOnly = TRUE)[[1L]]
stopifnot(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", snapshot))
repo <- paste0("https://p3m.dev/cran/", snapshot)
options(repos = c(CRAN = repo))

library_path <- tempfile()
dir.create(library_path)
.libPaths(c(library_path, .libPaths()))
invisible(capture.output(install.packages("jsonlite", lib = library_path, quiet = TRUE)))

index <- available.packages()
dependencies <- c("Depends", "Imports", "LinkingTo")
roots <- c("renv", "Seurat", "presto", "shiny", "shinyFiles", "hdf5r", "Matrix", "DT", "callr",
           "bslib", "future", "curl", "commonmark", "evaluate", "processx", "withr", "httpuv",
           "later", "jsonlite")
stopifnot(all(roots %in% rownames(index)))
graph <- tools::package_dependencies(roots, db = index, which = dependencies, recursive = TRUE)
packages <- sort(intersect(unique(c(roots, unlist(graph))), rownames(index)), method = "radix")
records <- setNames(lapply(packages, function(name) {
    direct <- tools::package_dependencies(name, db = index, which = dependencies)[[1L]]
    list(Package = name, Version = unname(index[name, "Version"]),
         Source = "Repository", Repository = "CRAN",
         Requirements = I(sort(intersect(direct, packages), method = "radix")))
}), packages)
lock <- list(R = list(Version = as.character(getRversion()),
                      Repositories = list(list(Name = "CRAN", URL = repo))),
             Packages = records)
cat(jsonlite::toJSON(lock, auto_unbox = TRUE, pretty = TRUE), "\n", sep = "")
