args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: restore.R renv.lock private-library repository", call. = FALSE)
lockfile <- args[[1L]]
library <- args[[2L]]
repo <- args[[3L]]
bootstrap <- tempfile("studio-renv-")
dir.create(bootstrap)
dir.create(library, recursive = TRUE, showWarnings = FALSE)
options(repos = c(CRAN = repo), Ncpus = max(1L, min(4L, parallel::detectCores())))
.libPaths(c(bootstrap, .Library), include.site = FALSE)
utils::install.packages("renv", lib = bootstrap)
Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = repo, RENV_CONFIG_CACHE_ENABLED = "false")
renv::restore(lockfile = lockfile, library = library, prompt = FALSE)

.libPaths(c(library, .Library), include.site = FALSE)
lock <- jsonlite::read_json(lockfile)
stopifnot(as.character(getRversion()) == lock$R$Version)
for (package in names(lock$Packages)) {
    actual <- utils::packageDescription(package, fields = "Version")
    expected <- lock$Packages[[package]]$Version
    if (!identical(actual, expected)) stop(sprintf("%s version %s differs from lockfile %s.", package, actual, expected))
}

# The private library serves the desktop app. Development fixtures and agent guides
# are outside the installed workspace even when a dependency ships them by default.
folders <- list.dirs(library, recursive = TRUE, full.names = TRUE)
unlink(folders[basename(folders) %in% c("tests", "tinytest", "skills")], recursive = TRUE)
