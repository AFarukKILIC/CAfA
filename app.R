if (dir.exists(".library")) .libPaths(c(normalizePath(".library"), .libPaths()))
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(file, encoding = "UTF-8")
create_app()
