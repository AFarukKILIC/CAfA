.libPaths(c(".library",.libPaths()))
for(f in list.files("R",pattern="[.]R$",full.names=TRUE)) source(f,encoding="UTF-8")
columns <- c("X","Y","M","M2","M3","W","C")
for(model in template_models) {
  m <- if(model==1L) character() else if(model==6L) c("M","M2","M3") else c("M","M2")
  w <- if(model%in%c(4L,6L)) NULL else "W"
  g <- model_graph(model,"X","Y",m,w,cov="C")
  s <- graph_spec(g,columns)
  stopifnot(identical(s$model,model),setequal(s$m,m),identical(s$cov,"C"))
  roundtrip <- jsonlite::fromJSON(jsonlite::toJSON(g,auto_unbox=TRUE),simplifyVector=FALSE)
  stopifnot(identical(graph_spec(roundtrip,columns),s))
  # Node and edge order or position do not determine the specification.
  g$nodes <- rev(g$nodes); g$edges <- rev(g$edges)
  stopifnot(identical(graph_spec(g,columns),s))
  cat("PASS template",model,"\n")
}
stopifnot(identical(graph_spec(model_graph(6L,"X","Y",c("M2","M","M3")),columns)$m,c("M2","M","M3")))
# Free drawings beyond the templates: no direct path, partial serial chain.
g <- model_graph(4L,"X","Y","M"); g$edges <- g$edges[-1]
s <- graph_spec(g,columns); stopifnot(is.na(s$model),s$kind=="mediation",length(s$paths)==1L)
g <- model_graph(4L,"X","Y",c("M","M2")); g$edges <- c(g$edges,list(list(from="n2",to="n3")))
s <- graph_spec(g,columns); stopifnot(identical(s$model,6L),length(s$paths)==4L)
g$edges <- g$edges[-3]   # drop X -> M2: M2 is reached only through M
s <- graph_spec(g,columns); stopifnot(is.na(s$model),identical(s$m,c("M","M2")),length(s$paths)==3L)
rejected <- function(g,cols=columns) inherits(try(graph_spec(g,cols),silent=TRUE),"try-error")
g <- model_graph(4L,"X","Y","M"); g$edges <- c(g$edges,list(list(from="n3",to="n1"))); stopifnot(rejected(g))   # into X
g <- model_graph(4L,"X","Y",c("M","M2")); g$edges <- c(g$edges,list(list(from="n2",to="n3"),list(from="n3",to="n2"))); stopifnot(rejected(g))   # cycle
g <- model_graph(4L,"X","Y","M"); g$edges <- g$edges[1:2]; stopifnot(rejected(g))   # mediator without exit
g <- model_graph(7L,"X","Y","M","W"); g$moderations <- list(); stopifnot(rejected(g))   # unattached W
g <- model_graph(7L,"X","Y","M","W"); g$moderations[[1]]$moderator <- "n1"; stopifnot(rejected(g))
g <- model_graph(4L,"X","Y","M",cov="C"); g$edges <- c(g$edges,list(list(from="n4",to="n3"))); stopifnot(rejected(g))   # covariate edge
stopifnot(inherits(try(model_graph(7L,"X","Y","M"),silent=TRUE),"try-error"),inherits(try(model_graph(4L,"X","X","M"),silent=TRUE),"try-error"))
cat("PASS free drawings and rejections\n")

shiny::testServer(app_server, {
  session$setInputs(engine="path",boot=500,conf=95,seed=2026,se="ols",center=FALSE,probe="sd",ci="perc",cores=0,language="tr")
  session$setInputs(demo_path=1);session$flushReact()
  stopifnot(nrow(dataset())==250,identical(graph_check()$spec$model,7L))
  session$setInputs(diagnose=1);session$flushReact()
  stopifnot(nrow(diagnostics()$summary)==2)
  g <- model_graph(58L,"X","Y","M","W")
  session$setInputs(graph_state=jsonlite::toJSON(g,auto_unbox=TRUE));session$flushReact()
  session$setInputs(run=1);session$flushReact()
  stopifnot(!is.null(result()),identical(result()$spec$model,58L),!is_stale())
  stopifnot(length(parse(text=analysis_script(result())))>0)
  script <- analysis_script(result())
  again <- eval(parse(text=gsub("CAfA::","",script[grepl("^result <- ",script)],fixed=TRUE)),list(data=dataset()))
  stopifnot(isTRUE(all.equal(again$tables$effects,result()$tables$effects)))
  stopifnot(grepl("<svg",result_svg(result()$graph,result()),fixed=TRUE),length(format_result(result(),"tr"))>20)
  stopifnot(!grepl(" Q ",result_svg(result()$graph,result()),fixed=TRUE))   # straight arrows only
  docx <- tempfile(fileext=".docx"); result_docx(result(),docx,"tr")
  text <- officer::docx_summary(officer::read_docx(docx))$text
  stopifnot(any(grepl("Toplam etki",text,fixed=TRUE)),any(grepl("X → M → Y",text,fixed=TRUE)),file.size(docx)>5000)
  session$setInputs(boot=600);session$flushReact();stopifnot(is_stale())
  session$setInputs(boot=500);session$flushReact();stopifnot(!is_stale())
  # An invalid drawing must not replace a completed analysis.
  g$edges <- c(g$edges,list(list(from="n3",to="n1")))
  session$setInputs(graph_state=jsonlite::toJSON(g,auto_unbox=TRUE),run=2)
  session$flushReact()
  stopifnot(!is.null(graph_check()$error),identical(result()$spec$model,58L),is_stale())
  old_image <- list(id=result()$diagram_id,image="data:image/png;base64,YQ==")
  file <- tempfile(fileext=".png")
  session$setInputs(diagram_png=old_image)
  diagram_png(file,result())
  stopifnot(identical(readBin(file,"raw",1),charToRaw("a")))
  unlink(file)
  g$edges <- head(g$edges,-1L)
  session$setInputs(graph_state=jsonlite::toJSON(g,auto_unbox=TRUE),run=3)
  stopifnot(!identical(result()$diagram_id,old_image$id),
            inherits(try(diagram_png(file,result()),silent=TRUE),"try-error"),!file.exists(file))
})
cat("PASS Shiny graph-to-analysis, stale state, diagram and R export\n")
