.libPaths(c(".library",.libPaths()))
for(f in list.files("R",pattern="[.]R$",full.names=TRUE)) source(f,encoding="UTF-8")
app <- create_app()
# The engine is self-contained: nothing loads or refers to an external macro script.
stopifnot(!exists("run_process"),!any(grepl("process_path|sys.source",unlist(lapply(list.files("R",full.names=TRUE),readLines,warn=FALSE)))))
shiny::testServer(app$serverFuncSource(), {
  session$setInputs(engine="path",boot=200,conf=95,seed=1,se="hc3",center=TRUE,probe="pct",ci="bc",cores=0)
  session$setInputs(demo_path=1)
  session$flushReact()
  stopifnot(nrow(dataset())==250)
  session$setInputs(diagnose=1)
  session$flushReact()
  stopifnot(nrow(diagnostics()$summary)==2,isTRUE(diagnostics()$center))
  session$setInputs(model="6",x="X",y="Y",m=c("M","M2"),apply_template=1);session$flushReact()
  stopifnot(identical(graph_check()$spec$model,6L))
  session$setInputs(run=1);session$flushReact()
  stopifnot(result()$settings$se=="hc3",result()$settings$ci=="bc",
            grepl("Model uyumu (ML)", output$results$html, fixed = TRUE),
            grepl("RMSEA [%90 GA]", output$results$html, fixed = TRUE))
})

project <- tempfile(fileext=".json")
invalid_project <- tempfile(fileext=".json")
large_project <- tempfile(fileext=".json")
measurement_text <- "FX =~ X1 + X2 + X3\nFM =~ M1 + M2 + M3\nFY =~ Y1 + Y2 + Y3\nFW =~ W1 + W2 + W3"
project_graph <- model_graph(7L,"FX","FY","FM","FW")
jsonlite::write_json(list(version=1L, engine="latent", measurement=measurement_text,
                          graph=project_graph), project, auto_unbox=TRUE)
jsonlite::write_json(list(version=1L, engine="unsupported"), invalid_project, auto_unbox=TRUE)
writeLines(strrep(" ",500001L), large_project)
shiny::testServer(app_server, {
  session$setInputs(engine="path", demo_latent=1)
  # MockShinySession does not echo update* messages back as browser inputs.
  stopifnot(input$engine=="path", latent(), !is.null(graph_check()$spec))
  session$setInputs(measurement=paste(measurement(), "New =~ X1 + X2 + X3", sep="\n"))
  stopifnot("New" %in% model_columns())
  session$setInputs(demo_path=1)
  stopifnot(!latent())
  session$setInputs(project_file=list(datapath=project))
  stopifnot(latent(), identical(measurement(), measurement_text), isTRUE(all.equal(graph(), project_graph)),
            "FX" %in% model_columns(), is.null(graph_check()$error))
  restored <- graph()
  session$setInputs(project_file=list(datapath=invalid_project))
  stopifnot(identical(graph(), restored), grepl("motoru", run_error()$message))
  session$setInputs(project_file=list(datapath=large_project))
  stopifnot(identical(graph(), restored), grepl("500 KB", run_error()$message, fixed=TRUE))
})
unlink(c(project, invalid_project, large_project))
cat("PASS immediate demo/project restoration and project file validation\n")
p <- tempfile(fileext=".sav")
haven::write_sav(data.frame(x=1:20,y=seq(2,40,2)),p)
stopifnot(nrow(read_data(p))==20)
unlink(p)
p <- tempfile(fileext=".txt")
write.table(data.frame(x=1:20,y=seq(2,40,2)),p,sep="\t",row.names=FALSE)
stopifnot(nrow(read_data(p,sep="\t"))==20)
unlink(p)
p <- tempfile(fileext=".csv")
writeLines(enc2utf8(c("\ufeffMadde #1,Metin,Son", "1,T\u00fcrkiye'nin # notu", "2,\"Ali'nin, notu\",3")),
           p, useBytes=TRUE)
csv <- read_data(p)
stopifnot(identical(names(csv), c("Madde #1", "Metin", "Son")),
          identical(csv$Metin, c("T\u00fcrkiye'nin # notu", "Ali'nin, notu")),
          is.na(csv$Son[1L]), csv$Son[2L]==3L)
unlink(p)
xlsx <- system.file("extdata", "datasets.xlsx", package="readxl")
stopifnot(nrow(read_data(xlsx))>0)
cat("PASS interface without PROCESS, Shiny server, SAV, TXT, Excel\n")
