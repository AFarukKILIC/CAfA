.libPaths(c('.library',.libPaths()))
for(f in list.files('R',pattern='[.]R$',full.names=TRUE)) source(f,encoding='UTF-8')
set.seed(451); n <- 450
X <- rnorm(n); W <- rnorm(n); M <- .6*X+.25*X*W+rnorm(n); M2 <- .4*M+rnorm(n); Y <- .2*X+.5*M+.3*X*W+rnorm(n)
d <- data.frame(X,M,Y,W,C=rnorm(n))
for(v in c('X','M','Y','W')) for(j in 1:3) d[[paste0(v,j)]] <- d[[v]]+rnorm(n,sd=.4)
for(j in 1:3) d[[paste0('Z',j)]] <- M2+rnorm(n,sd=.4)
mm <- 'X =~ X1 + X2 + X3\nM =~ M1 + M2 + M3\nY =~ Y1 + Y2 + Y3\nW =~ W1 + W2 + W3\nM2 =~ Z1 + Z2 + Z3'
for(model in c(4,6,1,7,14,58,8,59)) {
  g <- model_graph(model,'X','Y',if(model==6) c('M','M2') else 'M','W',cov=if(model==8) 'C' else character())
  r <- run_latent(d,g,mm,boot=100)
  e <- r$tables$effects
  stopifnot(r$engine=='latent',all(is.finite(e$Est)),all(e$LLCI<=e$ULCI),all(is.finite(r$tables$loadings$Std)),is.finite(r$tables$fit$cfi),
            identical(names(r$edge_labels),paste(r$spec$edges$from,r$spec$edges$to,sep='>')))
  if(model %in% c(7,14,8)) stopifnot(nrow(r$tables$index)==1L,nrow(r$tables$slopes)==3L*sum(r$spec$edges$mod),all(c('-1 SD','Mean','+1 SD') %in% e$level))
  if(model==8) {pt <- lavaan::parameterEstimates(r$fit); stopifnot(sum(pt$op=='~~' & pt$lhs!=pt$rhs & (pt$lhs=='v13' | pt$rhs=='v13'))==3L)}
  if(model==4) {
    desc <- r$tables$descriptives
    x_items <- d[c('X1','X2','X3')]
    m_items <- d[c('M1','M2','M3')]
    alpha_x <- 1.5 * (1 - sum(diag(cov(x_items))) / sum(cov(x_items)))
    stopifnot(isTRUE(all.equal(desc$alpha[['X']], alpha_x)),
              isTRUE(all.equal(desc$correlation['X','M'], cor(rowMeans(x_items), rowMeans(m_items)))),
              is.null(r$tables$xmtest))
  }
  r$graph <- g; r$options <- r$settings
  stopifnot(length(parse(text=analysis_script(r)))>0,length(format_result(r))>20,length(result_sections(r,'tr'))>=4)
  cat('PASS latent',model,'\n')
}
# The parallel bootstrap is reproducible and matches its own serial point estimates.
g <- model_graph(7,'X','Y','M','W')
a <- run_latent(d,g,mm,boot=400,cores=2); b <- run_latent(d,g,mm,boot=400,cores=2); s <- run_latent(d,g,mm,boot=100,cores=1)
stopifnot(a$settings$cores==2L,identical(a$tables$effects,b$tables$effects),isTRUE(all.equal(a$tables$effects$Est,s$tables$effects$Est)))
cat('PASS parallel bootstrap reproducibility\n')
# Ordered indicators: fit indices are the scaled (Mplus-reported) ones of the
# WLSMV/ULSMV fit and the bootstrap keeps exactly its point estimates.
cut5 <- function(v) as.integer(cut(v,c(-Inf,quantile(v,c(.1,.35,.65,.9)),Inf)))
o <- d; items <- grep('^[XMYW][1-3]$',names(o),value=TRUE); o[items] <- lapply(o[items],cut5)
reference <- 'X=~X1+X2+X3\nM=~M1+M2+M3\nY=~Y1+Y2+Y3\nM~a*X\nY~b*M+X'
scaled <- c('chisq.scaled','df.scaled','pvalue.scaled','cfi.scaled','tli.scaled','rmsea.scaled','rmsea.ci.lower.scaled','rmsea.ci.upper.scaled','srmr')
for(estimator in c('WLSMV','ULSMV')) {
  r <- run_latent(o,model_graph(4,'X','Y','M'),mm,boot=300,estimator=estimator)
  ref <- lavaan::sem(reference,o,ordered=setdiff(items,c('W1','W2','W3')),estimator=estimator,mimic='Mplus')
  stopifnot(isTRUE(r$tables$fit$scaled),isTRUE(all.equal(unname(unlist(r$tables$fit[1:9])),unname(as.numeric(lavaan::fitMeasures(ref,scaled))),tolerance=1e-6)),
            identical(lavaan::lavInspect(ref,'options')$test,c('standard','scaled.shifted')),
            isTRUE(all.equal(r$tables$coefficients$b,lavaan::coef(ref)[c('a','Y~X','b')],tolerance=1e-5,check.attributes=FALSE)),
            all(r$tables$effects$LLCI<r$tables$effects$Est & r$tables$effects$Est<r$tables$effects$ULCI),r$settings$estimator==estimator)
  cat('PASS ordinal',estimator,'fit and estimates match lavaan/Mplus-mimic\n')
}
r <- run_latent(o,model_graph(8,'X','Y','M','W',cov='C'),mm,boot=300,estimator='WLSMV')
stopifnot(nrow(r$tables$index)==1L,'C' %in% r$tables$coefficients$Term,!'C' %in% r$tables$loadings$Construct,all(is.finite(r$tables$effects$Est)))
stopifnot(inherits(try(run_latent(d,g,mm,boot=100,estimator='WLSMV'),silent=TRUE),'try-error'),isFALSE(run_latent(d,g,mm,boot=100)$tables$fit$scaled))
cat('PASS ordinal moderation with covariate; continuous data rejected\n')

# MLR uses robust tests but keeps the same ML bootstrap intervals.
mediation <- model_graph(4, 'X', 'Y', 'M')
ml <- run_analysis(d, mediation, latent = TRUE, measurement = mm, boot = 100)
mlr <- run_analysis(d, mediation, latent = TRUE, measurement = mm, boot = 100, estimator = 'MLR')
ref <- lavaan::sem(reference, d, estimator = 'MLR', mimic = 'Mplus', fixed.x = FALSE)
ref_paths <- subset(lavaan::parameterEstimates(ref), op == '~')
ref_paths <- ref_paths[match(c('M~X', 'Y~X', 'Y~M'), paste0(ref_paths$lhs, '~', ref_paths$rhs)), ]
equal <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-6, check.attributes = FALSE))
stopifnot(
  identical(lavaan::lavInspect(mlr$fit, 'options')$se, 'robust.huber.white'),
  isTRUE(mlr$tables$fit$scaled),
  equal(unlist(mlr$tables$fit[1:9]), as.numeric(lavaan::fitMeasures(ref, scaled))),
  equal(mlr$tables$coefficients$SE, ref_paths$se),
  equal(mlr$tables$coefficients$p, ref_paths$pvalue),
  equal(mlr$tables$effects, ml$tables$effects),
  grepl('Yuan', result_sections(mlr, 'en')$fit$note, fixed = TRUE),
  grepl('Huber', result_notes(mlr, 'en')[1], fixed = TRUE)
)
cat('PASS MLR robust fit, Wald inference and ML bootstrap\n')
stopifnot(inherits(try(run_latent(d,g,'X =~ X1 + X2',boot=100),silent=TRUE),'try-error'),inherits(try(run_latent(d,g,sub('W3','X1',mm),boot=100),silent=TRUE),'try-error'))
shiny::testServer(app_server,{
 session$setInputs(engine='path',boot=100,conf=95,seed=2026,se='ols',center=FALSE,probe='sd',ci='perc',cores=1,estimator='ML',language='en');session$flushReact()
 session$setInputs(demo_path=1);session$flushReact()
 session$setInputs(run=1); session$flushReact();stopifnot(result()$engine=='path',!is_stale())
 session$setInputs(engine='latent',measurement=mm); session$flushReact();stopifnot(is_stale())
 session$setInputs(run=2);session$flushReact();stopifnot(result()$engine=='latent',!is_stale())
 session$setInputs(estimator='WLSMV');session$flushReact();stopifnot(is_stale())
 session$setInputs(estimator='ML');session$flushReact();stopifnot(!is_stale())
 session$setInputs(estimator='MLR');session$flushReact();stopifnot(is_stale())
 session$setInputs(run=3);session$flushReact();stopifnot(result()$settings$estimator=='MLR',!is_stale())
 session$setInputs(measurement=sub('X3','C',mm));session$flushReact();stopifnot(is_stale())
 session$setInputs(diagnose=1);session$flushReact();stopifnot(is.null(diagnostics()))
})
cat('PASS engine switching, execution, stale measurement\n')
