arguments <- commandArgs(trailingOnly=TRUE)
argument <- function(name) {
  prefix <- paste0("--",name,"=")
  values <- arguments[startsWith(arguments,prefix)]
  if(length(values)) substring(values[1],nchar(prefix)+1) else ""
}
root <- normalizePath(argument("source"),winslash="/",mustWork=TRUE)
library_path <- argument("library")
if("--bundled" %in% arguments) {
  .libPaths(library_path, include.site=FALSE)
} else if(nzchar(library_path) && dir.exists(library_path)) {
  .libPaths(c(library_path,.libPaths()))
}
port <- as.integer(argument("port"))
if(!is.finite(port) || port<1 || port>65535) stop("Invalid desktop port.")
setwd(root)
if(file.exists(file.path(root,"R","app.R"))) {
  for(file in list.files(file.path(root,"R"),pattern="[.]R$",full.names=TRUE)) source(file,encoding="UTF-8")
  application <- create_app()
} else {
  library(CAfA)
  application <- get("create_app",asNamespace("CAfA"))()
}
shiny::runApp(application,host="127.0.0.1",port=port,launch.browser=FALSE)
