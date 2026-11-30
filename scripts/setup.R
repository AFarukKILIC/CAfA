# Run once from the project root.
dir.create(".library", showWarnings = FALSE)
.libPaths(c(normalizePath(".library"), .libPaths()))
install.packages(c("lavaan", "shiny", "bslib", "readxl", "haven", "jsonlite", "htmltools", "officer", "flextable", "glue"),
                 lib = ".library", repos = "https://cloud.r-project.org")
