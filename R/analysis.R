# Read tabular files without silently recoding categorical variables.
read_data <- function(path, type = tools::file_ext(path), sep = ",", dec = ".", sheet = 1, encoding = "UTF-8") {
  type <- tolower(type)
  read_delimited <- function() {
    utils::read.table(path, header = TRUE, sep = sep, dec = dec,
      fileEncoding = if (identical(encoding, "UTF-8")) "UTF-8-BOM" else encoding,
      check.names = FALSE, na.strings = c("", "NA"), comment.char = "", quote = '"', fill = TRUE)
  }
  d <- switch(type,
    csv = read_delimited(),
    txt = read_delimited(),
    xlsx = readxl::read_excel(path, sheet = sheet),
    xls = readxl::read_excel(path, sheet = sheet),
    sav = haven::read_sav(path, user_na = FALSE),
    stop("Desteklenen dosyalar: CSV, TXT, XLS, XLSX ve SAV."))
  d <- as.data.frame(d)
  if (!nrow(d) || !ncol(d)) stop("Veri dosyas\u0131 bo\u015f.")
  if (anyDuplicated(names(d)) || any(!nzchar(names(d)))) stop("S\u00fctun adlar\u0131 bo\u015f veya yinelenmi\u015f olamaz.")
  d
}

equation_text <- function(eq) paste(eq$y,"~",paste(eq$terms,collapse=" + "))

# Equation-level OLS diagnostics for the drawn observed-variable model.
model_diagnostics <- function(data, graph, center = FALSE) {
  s <- graph_spec(graph,names(data)); p <- path_design(data,s,isTRUE(center))
  fits <- lapply(p$eqs,function(eq) {
    d <- as.data.frame(p$D[,c(eq$y,eq$terms),drop=FALSE]); names(d) <- c("y",paste0("x",seq_along(eq$terms)))
    fit <- stats::lm(y~.,data=d)
    if(fit$rank<length(eq$terms)+1L || stats::df.residual(fit)<3L) stop("Tekil model veya yetersiz art\u0131k serbestlik derecesi.",call.=FALSE)
    fit
  })
  names(fits) <- p$outcomes
  rows <- lapply(seq_along(fits),function(i) {
    fit <- fits[[i]]; e <- stats::residuals(fit); mm <- stats::model.matrix(fit)[,-1,drop=FALSE]
    vifs <- vapply(seq_len(ncol(mm)),function(j) {
      if(ncol(mm)==1L) return(1)
      r <- stats::lm.fit(cbind(1,mm[,-j,drop=FALSE]),mm[,j])$residuals
      sum((mm[,j]-mean(mm[,j]))^2)/sum(r^2)
    },numeric(1))
    aux <- stats::lm.fit(cbind(1,mm),e^2)
    r2 <- 1-sum(aux$residuals^2)/sum((e^2-mean(e^2))^2)
    cook <- stats::cooks.distance(fit)
    standardized <- stats::rstandard(fit)
    data.frame(Denklem=equation_text(p$eqs[[i]]), N=length(e), Atlanan=p$omitted,
      Shapiro_p=if(length(e)<=5000 && stats::sd(e)>0) stats::shapiro.test(e)$p.value else NA_real_,
      BP_LM_p=stats::pchisq(length(e)*max(0,r2),df=ncol(mm),lower.tail=FALSE),
      Maks_VIF=max(vifs), Cook_4n=sum(is.finite(cook) & cook>4/length(e)),
      Artik_3=sum(is.finite(standardized) & abs(standardized)>3))
  })
  list(summary=do.call(rbind,rows), fits=fits, spec=s, center=isTRUE(center))
}
