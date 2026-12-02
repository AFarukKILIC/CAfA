.libPaths(c(".library",.libPaths()))
for(f in list.files("R",pattern="[.]R$",full.names=TRUE)) source(f,encoding="UTF-8")

for(text in c("X =~ x1","X =~ x1 + x2","X =~ x1 + x2 + x1")) {
  stopifnot(inherits(try(parse_measurement(text),silent=TRUE),"try-error"))
}

set.seed(172)
n <- 500
X <- rnorm(n)
Z <- .45*X+rnorm(n)
Y <- .45*X+.2*Z+rnorm(n)
V <- .2*X+.55*Z+rnorm(n)
d <- data.frame(X,Z,Y,V)
for(v in names(d)) for(i in 1:3) d[[paste0(v,i)]] <- d[[v]]+rnorm(n,sd=.45)
measurement <- paste(vapply(c("X","Z","Y","V"),function(v) {
  paste(v,"=~",paste0(v,1:3,collapse=" + "))
},""),collapse="\n")

g <- empty_graph()
g$nodes <- list(list(id="n1",variable="X",role="X",px=120,py=100),
                list(id="n2",variable="Z",role="X",px=120,py=380),
                list(id="n3",variable="Y",role="Y",px=780,py=100),
                list(id="n4",variable="V",role="Y",px=780,py=380))
for(a in c("n1","n2")) for(b in c("n3","n4")) g$edges <- c(g$edges,list(list(from=a,to=b)))
xy <- list(from="n2",to="n1")
y_pair <- list(from="n3",to="n4")
g$covariances <- list(xy)
invalid <- g
invalid$covariances <- list(xy,list(from="n1",to="n2"))
stopifnot(inherits(try(graph_spec(invalid,names(d)),silent=TRUE),"try-error"))
invalid$covariances <- list(list(from="n1",to="n3"))
stopifnot(inherits(try(graph_spec(invalid,names(d)),silent=TRUE),"try-error"))

ols <- run_path(d,g,boot=100,conf=90)
stopifnot(nrow(ols$tables$effects)==4L)
named <- g
named_data <- d
labels <- c("C", "B C", "A B", "A")
names(named_data)[seq_along(labels)] <- labels
for (i in seq_along(labels)) named$nodes[[i]]$variable <- labels[i]
named_result <- run_path(named_data,named,boot=100)
coefficients <- named_result$tables$coefficients
for (pair in list(c("C","A B"), c("B C","A"))) {
  row <- coefficients[coefficients$Outcome==pair[2L] & coefficients$Term==pair[1L], ]
  expected <- paste0(fmt_num(row$b), significance_stars(row$p))
  stopifnot(identical(named_result$edge_labels[[paste(pair,collapse=">")]], expected))
}
plain <- g
plain$covariances <- NULL
stopifnot(identical(ols$tables,run_path(d,plain,boot=100,conf=90)$tables))
for(lang in c("tr","en")) {
  cols <- names(result_sections(ols,lang)$effects$table)
  stopifnot(sum(grepl("90%",cols,fixed=TRUE) | grepl("%90",cols,fixed=TRUE))==3L)
}

check_covariances <- function(model, free_x, free_y) {
  r <- run_latent(d,model,measurement,boot=100,conf=90,cores=1)
  p <- lavaan::parTable(r$fit)
  # run_latent assigns factor names in X, then Y order; names within roles are sorted.
  for(i in c(1L,3L)) {
    a <- paste0("f",i); b <- paste0("f",i+1L)
    row <- p[p$op=="~~" & ((p$lhs==a & p$rhs==b) | (p$lhs==b & p$rhs==a)),]
    is_free <- if(i==1L) free_x else free_y
    stopifnot(nrow(row)==1L, (row$free>0L)==is_free)
    if(!is_free) stopifnot(row$est==0)
  }
  stopifnot(nrow(r$tables$covariances)==as.integer(free_x)+as.integer(free_y))
  stopifnot(grepl('marker-start="url(#res-arrow)"',result_svg(model,r),fixed=TRUE))
  r
}
r <- check_covariances(g,TRUE,FALSE)
g$covariances <- list(y_pair)
invisible(check_covariances(g,FALSE,TRUE))

file <- tempfile(fileext=".docx")
# Undefined significance is allowed in a report row.
r$tables$jn <- data.frame(path="X \u2192 Y", W_from=0, W_to=1, Significant=NA, Direction="+", Percent=100)
result_docx(r,file,"tr")
xml <- paste(readLines(unz(file,"word/document.xml"),encoding="UTF-8",warn=FALSE),collapse="")
stopifnot(grepl("%90 Alt",xml,fixed=TRUE), !grepl("%95 Alt",xml,fixed=TRUE))
unlink(file)

project_file <- tempfile(fileext=".json")
data_file <- tempfile(fileext=".csv")
jsonlite::write_json(list(version=1L,engine="latent",measurement=measurement,graph=g),project_file,auto_unbox=TRUE)
write.csv(d,data_file,row.names=FALSE)
shiny::testServer(app_server,{
  session$setInputs(engine="path",sep=",",dec=".",sheet="1",encoding="UTF-8")
  session$setInputs(project_file=list(datapath=project_file))
  stopifnot(is.null(dataset()))
  session$setInputs(file=list(datapath=data_file,name="test.csv"))
  stopifnot(identical(graph()$covariances,g$covariances))
})
unlink(c(project_file,data_file))
cat("PASS multi-X/Y OLS, distinct indicators, free/fixed SEM covariances, SVG, Word confidence labels and saved project restore\n")
