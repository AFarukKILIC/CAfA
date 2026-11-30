# Open CAfA.Rproj, then source this script.
if (dir.exists(".library")) .libPaths(c(normalizePath(".library"), .libPaths()))
if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Run source('scripts/setup.R') first.")
}
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(file, encoding = "UTF-8")
run_app(launch.browser = TRUE, desktop = TRUE)
