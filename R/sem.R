# Full latent engine: measurement and structural models estimated jointly in
# lavaan, with the bootstrap spread over local cores.
parse_measurement <- function(text) {
  lines <- trimws(strsplit(if(length(text)) text else "", "\n", fixed=TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  out <- list()
  for(line in lines) {
    bits <- strsplit(line, '=~', fixed=TRUE)[[1]]
    if(length(bits)!=2L) stop('Her sat\u0131r: Yap\u0131 =~ g\u00f6sterge1 + g\u00f6sterge2 + g\u00f6sterge3',call.=FALSE)
    name <- trimws(bits[1]); items <- trimws(strsplit(bits[2], '+', fixed=TRUE)[[1]])
    if(!nzchar(name)) stop('Her sat\u0131rda yap\u0131 ad\u0131 gerekli.',call.=FALSE)
    if(name %in% names(out)) stop(paste0('Yap\u0131 ad\u0131 yinelenemez: ', name, '. Her yap\u0131 yaln\u0131zca bir kez tan\u0131mlan\u0131r.'),call.=FALSE)
    if(length(items)<3L || any(!nzchar(items))) stop('Her yap\u0131 i\u00e7in en az \u00fc\u00e7 farkl\u0131 g\u00f6sterge gerekli.',call.=FALSE)
    if(anyDuplicated(items)) stop(paste0('Yap\u0131 ', name, ' i\u00e7inde yinelenen g\u00f6sterge var.'),call.=FALSE)
    out[[name]] <- items
  }
  out
}

bootstrap_cores <- function(cores, boot) {
  if (boot < 300L) return(1L)
  if (is.null(cores)) {
    physical <- parallel::detectCores(logical = FALSE)
    available <- if (is.na(physical)) 1L else max(1L, min(physical - 1L, 16L))
    cores <- getOption("CAfA.cores", available)
  }
  cores <- suppressWarnings(as.integer(cores))
  if(length(cores)!=1L || is.na(cores) || cores<1L) cores <- 1L
  logical_cores <- parallel::detectCores()
  if (is.na(logical_cores)) return(1L)
  # lavaan caps the worker count at one below the available logical cores.
  min(cores, max(1L, logical_cores - 1L))
}

run_latent <- function(data, graph, measurement, boot=5000L, conf=95, seed=2026L, ci=c("perc","bc"), cores=NULL, estimator=c("ML","WLSMV","ULSMV","MLR")) {
  if(!requireNamespace('lavaan',quietly=TRUE)) stop('lavaan gerekli: scripts/setup.R dosyas\u0131n\u0131 \u00e7al\u0131\u015ft\u0131r\u0131n.',call.=FALSE)
  ci <- match.arg(ci); estimator <- match.arg(estimator)
  ordinal <- estimator %in% c("WLSMV", "ULSMV")
  mlr <- estimator == "MLR"
  scaled <- ordinal || mlr
  check_options(boot,conf,seed); boot <- as.integer(boot)
  measures <- parse_measurement(measurement)
  s <- graph_spec(graph,c(names(measures),names(data)))
  constructs <- c(s$x,s$m,s$y,s$w)
  if(!all(constructs %in% names(measures))) stop('X, M, Y ve W i\u00e7in \u00f6l\u00e7\u00fcm modeli tan\u0131mlay\u0131n; kovaryatlar g\u00f6zlenen de\u011fi\u015fkenlerdir.',call.=FALSE)
  if(any(s$cov %in% names(measures))) stop('Kovaryatlar g\u00f6zlenen olmal\u0131.',call.=FALSE)
  measures <- measures[constructs]
  observed <- c(unlist(measures,use.names=FALSE),s$cov)
  if(anyDuplicated(observed)) stop('G\u00f6stergeler yap\u0131lar aras\u0131nda payla\u015f\u0131lamaz.',call.=FALSE)
  if(!all(observed %in% names(data))) stop('Baz\u0131 g\u00f6stergeler veya de\u011fi\u015fkenler veride yok.',call.=FALSE)
  cc <- complete_numeric(data,observed,30L); d <- as.data.frame(cc$x)
  # Safe internal names also handle spaces and non-ASCII user column names.
  omap <- stats::setNames(paste0('v',seq_along(observed)),observed); names(d) <- unname(omap)
  fmap <- stats::setNames(paste0('f',seq_along(constructs)),constructs)
  items <- unname(omap[unlist(measures,use.names=FALSE)])
  if(ordinal && !all(vapply(d[items],function(v) all(v==round(v)) && length(unique(v))<=10L,logical(1)))) stop('S\u0131ral\u0131 kestirim i\u00e7in t\u00fcm g\u00f6stergeler en fazla 10 kategorili tam say\u0131 olmal\u0131.',call.=FALSE)
  # With ordered indicators lavaan cannot free covariate covariances, so each
  # covariate enters as an error-free single-indicator factor instead.
  cterm <- if(ordinal) stats::setNames(sprintf('c%d',seq_along(s$cov)),s$cov) else omap[s$cov]
  e <- s$edges; focal <- unique(e$from[e$mod]); imap <- stats::setNames(sprintf('i%d',seq_along(focal)),focal)
  shown <- c(stats::setNames(constructs,fmap),stats::setNames(observed,omap),stats::setNames(interaction_name(focal,s$w),imap))
  syntax <- vapply(constructs,function(v) paste(fmap[[v]],'=~',paste(omap[measures[[v]]],collapse=' + ')),character(1))
  for(v in focal) {
    # Matched, double-mean-centered products avoid overlapping item residuals.
    aa <- measures[[v]]; ww <- measures[[s$w]]
    if(length(aa)!=length(ww)) stop('Gizil etkile\u015fim i\u00e7in yorday\u0131c\u0131 ve W ayn\u0131 say\u0131da g\u00f6stergeye sahip olmal\u0131.',call.=FALSE)
    products <- paste0(imap[[v]],'p',seq_along(aa))
    for(j in seq_along(aa)) {
      z <- (d[[omap[[aa[j]]]]]-mean(d[[omap[[aa[j]]]]]))*(d[[omap[[ww[j]]]]]-mean(d[[omap[[ww[j]]]]]))
      d[[products[j]]] <- z-mean(z)
    }
    shown <- c(shown,stats::setNames(paste(aa,ww,sep=' \u00d7 '),products))
    syntax <- c(syntax,paste(imap[[v]],'=~',paste(products,collapse=' + ')))
  }
  bl <- paste0('b',seq_len(nrow(e))); ql <- ifelse(e$mod,paste0('q',seq_len(nrow(e))),NA_character_)
  for(v in unique(e$to)) {
    k <- which(e$to==v); km <- k[e$mod[k]]
    rhs <- c(paste0(bl[k],'*',fmap[e$from[k]]),if(length(km)) c(fmap[[s$w]],paste0(ql[km],'*',imap[e$from[km]])),cterm)
    syntax <- c(syntax,paste(fmap[[v]],'~',paste(rhs,collapse=' + ')))
  }
  # lavaan does not correlate observed covariates with exogenous factors by default.
  if(length(s$cov)) syntax <- c(syntax,if(ordinal) c(paste0(cterm,' =~ 1*',omap[s$cov]),paste0(omap[s$cov],' ~~ 0*',omap[s$cov]))
                                       else paste(omap[s$cov],'~~',paste(c(fmap[c(s$x,s$w)],imap),collapse=' + ')))
  if(ordinal) shown <- c(shown,stats::setNames(s$cov,cterm))
  # Mediators without a directed route between them share a residual covariance.
  if(length(s$m)>1L) {
    reach <- function(a,b) {nxt <- e$to[e$from==a]; b %in% nxt || any(vapply(setdiff(nxt,s$y),reach,logical(1),b=b))}
    for(i in seq_len(length(s$m)-1L)) for(j in (i+1L):length(s$m)) if(!reach(s$m[i],s$m[j])) syntax <- c(syntax,paste(fmap[[s$m[i]]],'~~',fmap[[s$m[j]]]))
  }
  # Explicit zero constraints prevent lavaan from freeing undrawn pairs.
  for(group in list(s$x,s$y)) if(length(group)>1L) {
    pairs <- utils::combn(group,2L)
    for(i in seq_len(ncol(pairs))) {
      a <- pairs[1L,i]; b <- pairs[2L,i]
      drawn <- any(s$covariances$from==a & s$covariances$to==b)
      syntax <- c(syntax,paste(fmap[[a]],'~~',paste0(if(drawn) '' else '0*',fmap[[b]])))
    }
  }
  # Conditional effects are probed at -1, 0 and +1 SD of the latent moderator.
  levels <- if(length(s$w)) data.frame(level=c('-1 SD','Mean','+1 SD'),z=c(-1,0,1),stringsAsFactors=FALSE) else NULL
  plain <- data.frame(level=NA_character_,z=0,stringsAsFactors=FALSE)
  if(length(s$w)) syntax <- c(syntax,paste0(fmap[[s$w]],' ~~ vw*',fmap[[s$w]]))
  term <- function(k,z) if(is.na(ql[k]) || z==0) bl[k] else paste0('(',bl[k],'+',ql[k],'*(',z,')*sqrt(vw))')
  product <- function(path,z) paste(vapply(path,term,character(1),z=z),collapse='*')
  defs <- list()
  define <- function(table,type,label,expr,level=NA_character_,z=NA_real_) {
    defs[[length(defs)+1L]] <<- data.frame(name=paste0('d',length(defs)+1L),table=table,type=type,path=label,level=level,z=z,expr=expr,stringsAsFactors=FALSE)
  }
  add <- function(type,label,paths) {
    lv <- if(any(e$mod[unlist(paths)])) levels else plain
    for(i in seq_len(nrow(lv))) define('effects',type,label,paste(vapply(paths,product,character(1),z=lv$z[i]),collapse=' + '),lv$level[i],if(is.na(lv$level[i])) NA_real_ else lv$z[i])
  }
  pair_label <- function(x,y) if(length(s$x)==1L && length(s$y)==1L) '' else paste0(x,' \u2192 ',y)
  paths_for <- function(x,y) Filter(function(p) identical(path_start(s,p),x) && identical(path_endpoint(s,p),y),s$paths)
  direct <- s$paths[lengths(s$paths)==1L]; indirect <- s$paths[lengths(s$paths)>1L]
  for(path in direct) add('direct',path_label(s,path),list(path))
  for(path in indirect) add('indirect',path_label(s,path),list(path))
  for(x in s$x) for(y in s$y) {
    yp <- paths_for(x,y); yi <- yp[lengths(yp)>1L]; ylab <- pair_label(x,y)
    if(length(yi)>1L) add('total_indirect',ylab,yi)
    if(length(yi)) add('total',ylab,yp)
  }
  notes <- character()
  for(path in indirect) {
    k <- path[e$mod[path]]
    if(length(k)==1L) define('index','index',path_label(s,path),paste(c(ql[k],bl[setdiff(path,k)]),collapse='*'))
    else if(length(k)>1L) notes <- c(notes,'nonlinear_index')
  }
  for(k in which(e$mod)) for(i in seq_len(nrow(levels))) define('slopes','slope',paste(e$from[k],'\u2192',e$to[k]),term(k,levels$z[i]),levels$level[i],levels$z[i])
  defs <- do.call(rbind,defs)
  syntax <- paste(c(syntax,paste(defs$name,':=',defs$expr)),collapse='\n')

  cores <- bootstrap_cores(cores,boot)
  # mimic = "Mplus" makes the test statistic and SRMR follow the Mplus definitions.
  base <- c(list(model=syntax,data=d,mimic='Mplus'),if(ordinal) list(ordered=items) else list(fixed.x=FALSE))
  # Obtain scaled fit and MLR standard errors from the robust fit. Bootstrap
  # the same point estimates using each estimator's unadjusted counterpart.
  # UX wrapper only: same lavaan call; failures become Turkish, non-crashing stops.
  call_lavaan <- function(args) {
    tryCatch(suppressWarnings(do.call(lavaan::sem, args)),
             error = function(e) stop(format_sem_error(e), call. = FALSE))
  }
  robust <- if (scaled) call_lavaan(c(base, list(estimator = estimator))) else NULL
  if (scaled && !isTRUE(tryCatch(lavaan::lavInspect(robust, "converged"), error = function(e) FALSE))) {
    stop("SEM yak\u0131nsamad\u0131; \u00f6l\u00e7\u00fcm modelini ve veriyi inceleyin.", call. = FALSE)
  }
  bootstrap_estimator <- switch(estimator, ML = "ML", MLR = "ML", WLSMV = "DWLS", ULSMV = "ULS")
  args <- c(base, list(estimator = bootstrap_estimator, se = "bootstrap",
                       bootstrap = boot, iseed = as.integer(seed)))
  set.seed(as.integer(seed))
  if (cores > 1L) {
    # Workers must see the same package library as this session.
    old <- Sys.getenv("R_LIBS", unset = NA)
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old), add = TRUE)
    args <- c(args, list(parallel = "snow", ncpus = cores))
  }
  fit <- call_lavaan(args)
  converged <- isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) FALSE))
  if (!converged) stop("SEM yak\u0131nsamad\u0131; \u00f6l\u00e7\u00fcm modelini ve veriyi inceleyin.", call. = FALSE)
  admissible <- isTRUE(tryCatch(suppressWarnings(lavaan::lavInspect(fit, "post.check")), error = function(e) FALSE))
  if (!admissible) {
    stop("SEM kabul edilemeyen \u00e7\u00f6z\u00fcm \u00fcretti (negatif varyans / kovaryans). \u00d6l\u00e7\u00fcm modelini, g\u00f6stergeleri ve \u00f6rneklem b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fc inceleyin.", call. = FALSE)
  }
  draws <- tryCatch(lavaan::lavInspect(fit, "boot"), error = function(e) NULL)
  # lavaan can return the point estimate with no draws after a worker failure.
  if (!length(draws)) stop("SEM bootstrap \u00f6rnekleri \u00fcretilemedi.", call. = FALSE)
  failed <- length(attr(draws,'error.idx')); inadmissible <- length(attr(draws,'nonadmissible'))
  pe <- tryCatch(
    lavaan::parameterEstimates(fit, ci = TRUE, level = conf / 100,
      boot.ci.type = if (ci == "bc") "bca.simple" else "perc", standardized = TRUE),
    error = function(e) stop(format_sem_error(e), call. = FALSE))
  def_idx <- match(defs$name, pe$label)
  boot_se <- pe$se[def_idx]
  inference_fit <- fit
  if (mlr) {
    inference_fit <- robust
    # Both ML fits use the same model and parameter table. Keep bootstrap CIs
    # and use Huber-White SEs and their Wald tests for the model parameters.
    robust_pe <- lavaan::parameterEstimates(robust, ci = FALSE)
    wald <- c("se", "z", "pvalue")
    pe[wald] <- robust_pe[wald]
  }
  name <- function(v) ifelse(v %in% names(shown),unname(shown[v]),v)
  rows <- function(op) pe[pe$op==op,,drop=FALSE]
  load <- rows('=~'); reg <- rows('~'); def <- pe[def_idx,,drop=FALSE]
  load <- load[!load$lhs %in% cterm,,drop=FALSE]
  # Mplus reports the scaled statistic and the indices derived from it.
  measures_fit <- c('chisq','df','pvalue','cfi','tli','rmsea','rmsea.ci.lower','rmsea.ci.upper')
  fm <- tryCatch(
    if (scaled) lavaan::fitMeasures(robust, c(paste0(measures_fit, ".scaled"), "srmr"))
    else lavaan::fitMeasures(fit, c(measures_fit, "srmr")),
    error = function(e) stop(format_sem_error(e), call. = FALSE))
  tables <- list(
    fit=c(as.list(stats::setNames(unname(fm),c(measures_fit,'srmr'))),list(scaled=scaled)),
    loadings=data.frame(Construct=name(load$lhs),Indicator=name(load$rhs),Loading=load$est,SE=load$se,z=load$z,p=load$pvalue,Std=load$std.all,stringsAsFactors=FALSE),
    coefficients=data.frame(Outcome=name(reg$lhs),Term=name(reg$rhs),b=reg$est,SE=reg$se,z=reg$z,p=reg$pvalue,LLCI=reg$ci.lower,ULCI=reg$ci.upper,Beta=reg$std.all,stringsAsFactors=FALSE))
  if(nrow(s$covariances)) {
    cov <- rows('~~')
    drawn <- s$covariances
    matches <- vapply(seq_len(nrow(drawn)),function(i) {
      a <- fmap[[drawn$from[i]]]; b <- fmap[[drawn$to[i]]]
      which((cov$lhs==a & cov$rhs==b) | (cov$lhs==b & cov$rhs==a))[1L]
    },integer(1))
    cov <- cov[matches,,drop=FALSE]
    tables$covariances <- data.frame(Path=paste(drawn$from,'\u2194',drawn$to),
      Est=cov$est,SE=cov$se,LLCI=cov$ci.lower,ULCI=cov$ci.upper,stringsAsFactors=FALSE)
  }
  r2 <- lavaan::lavInspect(fit,'rsquare')[fmap[unique(e$to)]]
  tables$models <- data.frame(Outcome=unique(e$to),N=nrow(d),R2=unname(r2),stringsAsFactors=FALSE)
  sdw <- if(length(s$w)) sqrt(pe$est[pe$label=='vw'][1L]) else NA_real_
  sub <- function(tb) defs$table==tb
  tables$effects <- data.frame(type=defs$type,path=defs$path,level=defs$level,w=defs$z*sdw,Est=def$est,BootSE=boot_se,LLCI=def$ci.lower,ULCI=def$ci.upper,
                               Std=def$std.all,StdLLCI=NA_real_,StdULCI=NA_real_,stringsAsFactors=FALSE)[sub('effects'),,drop=FALSE]
  if(any(sub('index'))) tables$index <- data.frame(path=defs$path,Est=def$est,BootSE=boot_se,LLCI=def$ci.lower,ULCI=def$ci.upper,stringsAsFactors=FALSE)[sub('index'),,drop=FALSE]
  moderation <- list()
  if(any(sub('slopes'))) {
    tables$slopes <- data.frame(path=defs$path,level=defs$level,w=defs$z*sdw,Est=def$est,SE=def$se,z=def$z,p=def$pvalue,LLCI=def$ci.lower,ULCI=def$ci.upper,stringsAsFactors=FALSE)[sub('slopes'),,drop=FALSE]
    V <- lavaan::lavInspect(inference_fit,'vcov'); crit <- stats::qnorm(1-(1-conf/100)/2)
    for(k in which(e$mod)) {
      b <- pe$est[pe$label==bl[k]][1L]; q <- pe$est[pe$label==ql[k]][1L]
      moderation[[paste(e$from[k],'\u2192',e$to[k])]] <- list(b=b,q=q,vbb=V[bl[k],bl[k]],vbq=V[bl[k],ql[k]],vqq=V[ql[k],ql[k]],crit=crit,range=c(-2.5,2.5)*sdw,w=s$w,probes=c(-1,0,1)*sdw)
    }
  }
  for(tb in names(tables)) if(is.data.frame(tables[[tb]])) rownames(tables[[tb]]) <- NULL
  tables$descriptives <- latent_descriptives(cc$x, measures, s$cov)
  label <- function(lhs,rhs) {i <- match(paste(lhs,rhs),paste(reg$lhs,reg$rhs)); paste0(formatC(reg$est[i],format='f',digits=3),significance_stars(reg$pvalue[i]))}
  structure(list(engine='latent',spec=s,n=nrow(d),omitted=sum(!cc$keep),tables=tables,moderation=moderation,notes=unique(notes),
    edge_labels=stats::setNames(label(fmap[e$to],fmap[e$from]),paste(e$from,e$to,sep='>')),
    mod_labels=stats::setNames(label(fmap[e$to[e$mod]],imap[e$from[e$mod]]),paste(e$from[e$mod],e$to[e$mod],sep='>')),
    settings=list(boot=boot,conf=conf,seed=seed,ci=ci,cores=cores,estimator=estimator),bootstrap=list(requested=boot,failed=failed,inadmissible=inadmissible),
    measurement=measurement,syntax=syntax,fit=inference_fit,timestamp=Sys.time()),class='cafa_result')
}
