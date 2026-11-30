args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
destination <- args[[2L]]
local_library <- file.path(root, ".library")
if (dir.exists(local_library)) .libPaths(c(local_library, .libPaths()))

metadata <- read.dcf(file.path(root, "DESCRIPTION"))
fields <- intersect(colnames(metadata), c("Depends", "Imports", "Suggests"))
dependencies <- trimws(sub("\\s*\\(.*$", "", unlist(strsplit(metadata[1L, fields], ","))))
dependencies <- setdiff(dependencies, "R")

installed <- utils::installed.packages()
installed <- installed[!duplicated(installed[, "Package"]), , drop = FALSE]
dependencies <- unique(c(dependencies, unlist(tools::package_dependencies(
  dependencies, db = installed, which = c("Depends", "Imports"), recursive = TRUE
), use.names = FALSE)))
missing <- setdiff(dependencies, installed[, "Package"])
if (length(missing)) stop("Install the R packages needed for the desktop bundle: ",
                          paste(missing, collapse = ", "))

origins <- installed[dependencies, "LibPath"]
external <- origins != .Library
packages <- file.path(origins[external], dependencies[external])
copied <- file.copy(packages, destination, recursive = TRUE)
if (!all(copied)) stop("Could not copy: ", paste(packages[!copied], collapse = ", "))
