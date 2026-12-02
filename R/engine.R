# Native conditional-process engine for observed variables: ordinary least
# squares equations with a matrix bootstrap. No external macro is involved.
check_options <- function(boot, conf, seed) {
  if(length(boot)!=1L || !is.finite(boot) || boot<100 || boot>100000 || boot!=round(boot)) stop("Bootstrap 100\u2013100000 aras\u0131nda tam say\u0131 olmal\u0131.",call.=FALSE)
  if(length(conf)!=1L || !is.finite(conf) || conf<80 || conf>99.9) stop("G\u00fcven d\u00fczeyi 80\u201399.9 aras\u0131nda olmal\u0131.",call.=FALSE)
  if(length(seed)!=1L || !is.finite(seed) || seed<0 || seed>.Machine$integer.max) stop("Ge\u00e7ersiz tohum.",call.=FALSE)
  invisible(TRUE)
}

complete_numeric <- function(data, vars, min_n) {
  if(!all(vars %in% names(data))) stop("Se\u00e7ilen de\u011fi\u015fkenler veride bulunamad\u0131.",call.=FALSE)
  d <- data[,vars,drop=FALSE]
  if(!all(vapply(d,is.numeric,logical(1)))) stop("Bu s\u00fcr\u00fcm say\u0131sal de\u011fi\u015fkenler gerektirir. Kategorik kodlamay\u0131 analizden \u00f6nce a\u00e7\u0131k\u00e7a tan\u0131mlay\u0131n.",call.=FALSE)
  x <- do.call(cbind,lapply(d,as.numeric)); colnames(x) <- vars
  if(any(is.infinite(x))) stop("Sonsuz de\u011ferler temizlenmeli.",call.=FALSE)
  keep <- stats::complete.cases(x); x <- x[keep,,drop=FALSE]
  if(nrow(x)<min_n) stop(if(min_n>10L) "En az 30 tam g\u00f6zlem gerekli." else "Tam g\u00f6zlem say\u0131s\u0131 en az 10 olmal\u0131.",call.=FALSE)
  if(any(apply(x,2L,function(v) length(unique(v))<2L))) stop("Sabit de\u011fi\u015fken kullan\u0131lamaz.",call.=FALSE)
  list(x=x,keep=keep)
}

interaction_name <- function(v, w) if(length(v)) paste(v,w,sep=" \u00d7 ") else character()

# One design matrix holds every variable and product; equations index into it.
path_design <- function(data, s, center=FALSE) {
  cc <- complete_numeric(data,c(s$x,s$m,s$y,s$w,s$cov),10L); D <- cc$x
  if(any(vapply(s$y,function(y) length(unique(D[,y]))==2L,logical(1)))) stop("\u0130kili Y desteklenmiyor; Y s\u00fcrekli olmal\u0131.",call.=FALSE)
  if(length(s$m) && any(apply(D[,s$m,drop=FALSE],2L,function(v) length(unique(v))<3L))) stop("Arac\u0131lar s\u00fcrekli say\u0131sal de\u011fi\u015fken olmal\u0131.",call.=FALSE)
  e <- s$edges; focal <- unique(e$from[e$mod])
  if(center) for(v in c(focal,s$w)) D[,v] <- D[,v]-mean(D[,v])
  if(length(focal)) {
    P <- D[,focal,drop=FALSE]*D[,s$w]; colnames(P) <- interaction_name(focal,s$w); D <- cbind(D,P)
  }
  outcomes <- unique(e$to)
  eqs <- lapply(outcomes,function(v) {
    moderated <- e$from[e$to==v & e$mod]
    list(y=v,terms=c(e$from[e$to==v],if(length(moderated)) c(s$w,interaction_name(moderated,s$w)),s$cov))
  })
  offset <- stats::setNames(c(0L,cumsum(lengths(lapply(eqs,`[[`,"terms"))+1L))[seq_along(eqs)],outcomes)
  position <- function(term,to) unname(offset[to])+1L+match(term,eqs[[match(to,outcomes)]]$terms)
  bpos <- mapply(position,e$from,e$to,USE.NAMES=FALSE)
  qpos <- mapply(function(from,to,mod) if(mod) position(interaction_name(from,s$w),to) else NA_integer_,e$from,e$to,e$mod,USE.NAMES=FALSE)
  list(D=D,eqs=eqs,outcomes=outcomes,bpos=bpos,qpos=qpos,omitted=sum(!cc$keep),rows=which(cc$keep))
}

# The covariance model uses the same regressions and zero residual covariances.
path_fit_measures <- function(design, spec) {
  if (any(spec$edges$mod & spec$edges$from %in% design$outcomes)) {
    # A product involving a modeled response cannot be treated as a fixed predictor.
    return(list(status = "endogenous_interaction"))
  }
  # The unrestricted covariance model in the likelihood-ratio test needs full rank.
  sample_cor <- stats::cor(design$D)
  if (nrow(design$D) <= ncol(design$D) ||
      any(!is.finite(sample_cor)) || rcond(sample_cor) <= .Machine$double.eps) {
    return(list(status = "unavailable"))
  }
  d <- as.data.frame(design$D)
  ids <- stats::setNames(paste0("v", seq_along(d)), names(d))
  names(d) <- unname(ids)
  syntax <- vapply(design$eqs, function(eq) {
    paste(ids[[eq$y]], "~", paste(ids[eq$terms], collapse = " + "))
  }, character(1))
  measures <- c("chisq", "df", "pvalue", "cfi", "tli", "srmr",
                "rmsea", "rmsea.ci.lower", "rmsea.ci.upper")
  fm <- tryCatch(suppressWarnings({
    fit <- lavaan::sem(syntax, data = d, estimator = "ML", se = "none",
                       fixed.x = TRUE, auto.cov.y = FALSE)
    if (lavaan::lavInspect(fit, "converged") && lavaan::lavInspect(fit, "post.check")) {
      # lavaan's default confidence level for RMSEA is 90%.
      lavaan::fitMeasures(fit, measures)
    }
  }), error = function(e) NULL)
  if (!all(measures %in% names(fm)) || any(!is.finite(fm[c("chisq", "df")])) || fm[["df"]] < 0) {
    return(list(status = "unavailable"))
  }
  fm[!is.finite(fm)] <- NA_real_
  if (fm[["df"]] == 0) {
    fm[c("pvalue", "tli", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper")] <- NA_real_
  }
  result <- as.list(fm)
  result$chisq_df <- if (result$df > 0) result$chisq / result$df else NA_real_
  result
}

ols_fit <- function(eq, D, se="ols", level=.95) {
  X <- cbind("(Intercept)"=1,D[,eq$terms,drop=FALSE]); y <- D[,eq$y]; n <- nrow(X); k <- ncol(X); df <- n-k
  f <- stats::.lm.fit(X,y)
  if(f$rank<k || df<3L) stop("Tekil model veya yetersiz art\u0131k serbestlik derecesi.",call.=FALSE)
  bread <- chol2inv(chol(crossprod(X))); r <- f$residuals; rss <- sum(r^2)
  V <- if(se=="hc3") {
    leverage_gap <- 1 - rowSums((X %*% bread) * X)
    if (any(!is.finite(leverage_gap) | leverage_gap <= sqrt(.Machine$double.eps))) {
      stop("Bir g\u00f6zlemin kald\u0131ra\u00e7 de\u011feri 1 veya 1'e \u00e7ok yak\u0131n oldu\u011fu i\u00e7in HC3 standart hatalar\u0131 hesaplanam\u0131yor.", call. = FALSE)
    }
    bread %*% crossprod(X * (r / leverage_gap)) %*% bread
  } else bread*rss/df
  dimnames(V) <- list(colnames(X),colnames(X))
  b <- stats::setNames(f$coefficients,colnames(X)); s <- sqrt(diag(V)); t <- b/s; tc <- stats::qt(1-(1-level)/2,df)
  r2 <- 1-rss/sum((y-mean(y))^2); fstat <- (r2/(k-1L))/((1-r2)/df)
  beta <- b*c(NA,apply(X[,-1L,drop=FALSE],2L,stats::sd))/stats::sd(y); beta[grepl(" \u00d7 ",names(b),fixed=TRUE)] <- NA
  list(y=eq$y,coef=b,V=V,df=df,
       table=data.frame(Outcome=eq$y,Term=names(b),b=b,SE=s,t=t,p=2*stats::pt(-abs(t),df),LLCI=b-tc*s,ULCI=b+tc*s,Beta=beta,row.names=NULL,stringsAsFactors=FALSE),
       summary=data.frame(Outcome=eq$y,N=n,R2=r2,AdjR2=1-(1-r2)*(n-1)/df,F=fstat,df1=k-1L,df2=df,p=stats::pf(fstat,k-1L,df,lower.tail=FALSE),stringsAsFactors=FALSE))
}

# Check the no-X-by-M-interaction assumption in the outcome equation of Model 4.
mediator_interaction_test <- function(s, eq, D, se) {
  labels <- interaction_name(s$x, s$m)
  predictors <- D[, c(s$x, s$m), drop = FALSE]
  centered <- sweep(predictors, 2L, colMeans(predictors))
  products <- centered[, -1L, drop = FALSE] * centered[, 1L]
  colnames(products) <- utils::tail(make.unique(c(colnames(D), labels)), length(labels))
  terms <- colnames(products)
  eq$terms <- c(eq$terms, terms)
  fit <- ols_fit(eq, cbind(D, products), se)
  b <- fit$coef[terms]
  V <- fit$V[terms, terms, drop = FALSE]
  # Individual one-df tests and, for parallel mediators, a joint Wald test.
  standard_errors <- sqrt(diag(V))
  f <- (b / standard_errors)^2
  df1 <- rep(1L, length(terms))
  if (length(terms) > 1L) {
    labels <- c(labels, NA_character_)
    f <- c(f, sum(b * solve(V, b)) / length(terms))
    df1 <- c(df1, length(terms))
    b <- c(b, NA_real_)
    standard_errors <- c(standard_errors, NA_real_)
  }
  if (any(!is.finite(f))) stop("Interaction test is undefined.", call. = FALSE)
  data.frame(Term = labels, b = b, SE = standard_errors, F = f,
             df1 = df1, df2 = fit$df, p = stats::pf(f, df1, fit$df, lower.tail = FALSE),
             row.names = NULL)
}

boot_interval <- function(draws, est, level, type="perc") {
  a <- (1-level)/2; probs <- c(a,1-a)
  if(type=="bc") {
    z0 <- stats::qnorm(mean(draws<est)+mean(draws==est)/2)
    if(is.finite(z0)) probs <- stats::pnorm(2*z0+stats::qnorm(probs))
  }
  stats::quantile(draws,probs,names=FALSE,na.rm=TRUE)
}

probe_levels <- function(w, probe="sd") {
  values <- sort(unique(w))
  if(length(values)==2L) return(data.frame(level=format(values),w=values,stringsAsFactors=FALSE))
  if(probe=="pct") return(data.frame(level=c("P16","P50","P84"),w=stats::quantile(w,c(.16,.5,.84),names=FALSE),stringsAsFactors=FALSE))
  data.frame(level=c("-1 SD","Mean","+1 SD"),w=mean(w)+c(-1,0,1)*stats::sd(w),stringsAsFactors=FALSE)
}

significance_stars <- function(p) ifelse(is.na(p),"",ifelse(p<.001,"***",ifelse(p<.01,"**",ifelse(p<.05,"*",""))))

conditional_se <- function(w, vbb, vbq, vqq) {
  sqrt(pmax(0, vbb + 2*w*vbq + w^2*vqq))
}

# Regions of W where a moderated effect differs from zero (Johnson-Neyman).
johnson_neyman <- function(b, q, vbb, vbq, vqq, crit, w) {
  crit2 <- crit^2
  a <- q^2 - crit2*vqq
  b2 <- 2*(b*q - crit2*vbq)
  c0 <- b^2 - crit2*vbb
  tol <- 8*.Machine$double.eps
  roots <- numeric()
  if (abs(a) <= tol*max(q^2, abs(crit2*vqq))) {
    if (abs(b2) > 2*tol*max(abs(b*q), abs(crit2*vbq))) roots <- -c0/b2
  } else {
    disc <- b2^2 - 4*a*c0
    disc_tol <- tol*max(b2^2, abs(4*a*c0))
    if (abs(disc) <= disc_tol) {
      roots <- -b2/(2*a)
    } else if (disc > 0) {
      # Compute the larger numerator first to avoid subtracting nearly equal terms.
      numerator <- -(b2 + if (b2 >= 0) sqrt(disc) else -sqrt(disc))/2
      roots <- c(numerator/a, c0/numerator)
    }
  }
  roots <- sort(unique(roots[is.finite(roots)]))
  range <- range(w); cuts <- c(range[1],roots[roots>range[1] & roots<range[2]],range[2])
  mid <- (cuts[-1L]+cuts[-length(cuts)])/2; est <- b+q*mid
  data.frame(W_from=cuts[-length(cuts)],W_to=cuts[-1L],
             Significant=abs(est)>crit*conditional_se(mid,vbb,vbq,vqq),Direction=ifelse(est>0,"+","-"),
             Percent=100*vapply(seq_along(mid),function(i) mean(w>=cuts[i] & (w<cuts[i+1L] | (i==length(mid) & w<=cuts[i+1L]))),numeric(1)),stringsAsFactors=FALSE)
}

run_path <- function(data, graph, boot=5000L, conf=95, seed=2026L, se=c("ols","hc3"), center=FALSE, probe=c("sd","pct"), ci=c("perc","bc")) {
  se <- match.arg(se); probe <- match.arg(probe); ci <- match.arg(ci); check_options(boot,conf,seed)
  s <- graph_spec(graph,names(data)); p <- path_design(data,s,isTRUE(center))
  D <- p$D; n <- nrow(D); e <- s$edges; level <- conf/100; boot <- as.integer(boot)
  fits <- lapply(p$eqs,ols_fit,D=D,se=se,level=level)
  theta <- unlist(lapply(fits,`[[`,"coef"),use.names=FALSE)

  # Bootstrap: each replicate needs one weighted moment matrix of the centered
  # design; every equation is then a small solve on its sub-block. Centering
  # leaves the slopes unchanged and keeps the normal equations well conditioned.
  D1 <- cbind(1,sweep(D,2L,colMeans(D)))
  cols <- lapply(p$eqs,function(q) list(x=c(1L,match(q$terms,colnames(D))+1L),y=match(q$y,colnames(D))+1L))
  scale_cols <- match(c(s$x,s$y),colnames(D))+1L
  x_idx <- seq_along(s$x); y_idx <- length(s$x)+seq_along(s$y)
  refit <- function(M) {
    out <- vector("list",length(cols))
    for(j in seq_along(cols)) {
      b <- tryCatch(solve.default(M[cols[[j]]$x,cols[[j]]$x,drop=FALSE],M[cols[[j]]$x,cols[[j]]$y]),error=function(e) NULL)
      if(is.null(b)) return(NULL)
      out[[j]] <- b
    }
    unlist(out,use.names=FALSE)
  }
  set.seed(as.integer(seed))
  draws <- matrix(NA_real_,boot,length(theta))
  scale <- array(NA_real_,c(boot,length(s$x),length(s$y)),dimnames=list(NULL,s$x,s$y))
  redrawn <- 0L
  for(i in seq_len(boot)) repeat {
    M <- crossprod(D1*tabulate(sample.int(n,n,replace=TRUE),n),D1)
    sum_sq <- diag(M)[scale_cols]
    variance <- sum_sq-M[1L,scale_cols]^2/n
    # A constant outcome can leave the regressors full rank but makes scaling undefined.
    b <- if(all(is.finite(variance) & variance>8*.Machine$double.eps*sum_sq)) refit(M) else NULL
    if(!is.null(b)) {
      draws[i,] <- b
      scale[i,,] <- sqrt(outer(variance[x_idx],variance[y_idx],`/`))
      break
    }
    redrawn <- redrawn+1L
    if(redrawn>boot) stop("Bootstrap \u00f6rneklemlerinde tekil model veya sabit de\u011fi\u015fken; de\u011fi\u015fkenleri ve \u00f6rneklem b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fc inceleyin.",call.=FALSE)
  }
  pick <- function(m,pos) {out <- m[,ifelse(is.na(pos),1L,pos),drop=FALSE]; out[,is.na(pos)] <- 0; out}
  B0 <- rbind(theta[p$bpos]); Q0 <- pick(rbind(theta),p$qpos); BB <- draws[,p$bpos,drop=FALSE]; QQ <- pick(draws,p$qpos)
  effect <- function(path,w,B=BB,Q=QQ) {out <- rep(1,nrow(B)); for(k in path) out <- out*(B[,k]+Q[,k]*w); out}
  total <- function(paths,w,B=BB,Q=QQ) Reduce(`+`,lapply(paths,effect,w=w,B=B,Q=Q))

  probes <- if(length(s$w)) probe_levels(D[,s$w],probe) else NULL
  plain <- data.frame(level=NA_character_,w=NA_real_,stringsAsFactors=FALSE)
  scale0 <- outer(vapply(s$x,function(x) stats::sd(D[,x]),numeric(1)),
                  vapply(s$y,function(y) stats::sd(D[,y]),numeric(1)),`/`)
  rows <- list()
  add <- function(type,label,paths,levels) for(i in seq_len(nrow(levels))) {
    w <- if(is.na(levels$w[i])) 0 else levels$w[i]
    x <- path_start(s,paths[[1]]); y <- path_endpoint(s,paths[[1]])
    sc0 <- scale0[x,y]; sc <- scale[,x,y]
    est <- total(paths,w,B0,Q0); dr <- total(paths,w); int <- boot_interval(dr,est,level,ci)
    std <- boot_interval(dr*sc,est*sc0,level,ci)
    rows[[length(rows)+1L]] <<- data.frame(type=type,path=label,level=levels$level[i],w=levels$w[i],Est=est,BootSE=stats::sd(dr),LLCI=int[1L],ULCI=int[2L],
                                           Std=est*sc0,StdLLCI=std[1L],StdULCI=std[2L],stringsAsFactors=FALSE)
  }
  levels_for <- function(paths) if(any(e$mod[unlist(paths)])) probes else plain
  pair_label <- function(x,y) if(length(s$x)==1L && length(s$y)==1L) "" else paste0(x," \u2192 ",y)
  paths_for <- function(x,y) Filter(function(p) identical(path_start(s,p),x) && identical(path_endpoint(s,p),y),s$paths)
  direct <- s$paths[lengths(s$paths)==1L]; indirect <- s$paths[lengths(s$paths)>1L]
  for(path in direct) add("direct",path_label(s,path),list(path),levels_for(list(path)))
  for(path in indirect) add("indirect",path_label(s,path),list(path),levels_for(list(path)))
  for(x in s$x) for(y in s$y) {
    yp <- paths_for(x,y); yi <- yp[lengths(yp)>1L]; ylab <- pair_label(x,y)
    if(length(yi)>1L) add("total_indirect",ylab,yi,levels_for(yi))
    if(length(yi)) add("total",ylab,yp,levels_for(yp))
  }
  if(!length(s$w)) for(x in s$x) for(y in s$y) {
    yi <- Filter(function(p) length(p)>1L,paths_for(x,y))
    if(length(yi)>1L && length(yi)<=6L) for(i in seq_len(length(yi)-1L)) for(j in (i+1L):length(yi)) {
      est <- effect(yi[[i]],0,B0,Q0)-effect(yi[[j]],0,B0,Q0); dr <- effect(yi[[i]],0)-effect(yi[[j]],0); int <- boot_interval(dr,est,level,ci)
      rows[[length(rows)+1L]] <- data.frame(type="contrast",path=paste0("(",path_label(s,yi[[i]]),") \u2212 (",path_label(s,yi[[j]]),")"),level=NA_character_,w=NA_real_,
                                            Est=est,BootSE=stats::sd(dr),LLCI=int[1L],ULCI=int[2L],Std=NA_real_,StdLLCI=NA_real_,StdULCI=NA_real_,stringsAsFactors=FALSE)
    }
  }
  tables <- list(models=do.call(rbind,lapply(fits,`[[`,"summary")),coefficients=do.call(rbind,lapply(fits,`[[`,"table")),effects=do.call(rbind,rows))
  variables <- c(s$x, s$m, s$y, s$w, s$cov)
  scores <- as.matrix(data[p$rows, variables, drop = FALSE])

  notes <- character(); moderation <- list()
  if (isTRUE(s$model == 4L)) {
    outcome <- p$eqs[[match(s$y, p$outcomes)]]
    tables$xmtest <- tryCatch(mediator_interaction_test(s, outcome, D, se),
                             error = function(e) NULL)
    if (is.null(tables$xmtest)) notes <- c(notes, "xmtest_unavailable")
  }
  if(length(s$w)) {
    # Index of moderated mediation: slope of an indirect effect along W.
    idx <- list()
    for(path in indirect) {
      k <- path[e$mod[path]]
      if(length(k)==1L) {
        other <- setdiff(path,k); f <- function(B,Q) {out <- Q[,k]; for(j in other) out <- out*B[,j]; out}
        est <- f(B0,Q0); dr <- f(BB,QQ); int <- boot_interval(dr,est,level,ci)
        idx[[length(idx)+1L]] <- data.frame(path=path_label(s,path),Est=est,BootSE=stats::sd(dr),LLCI=int[1L],ULCI=int[2L],stringsAsFactors=FALSE)
      } else if(length(k)>1L) notes <- c(notes,"nonlinear_index")
    }
    if(length(idx)) tables$index <- do.call(rbind,idx)
    slopes <- list(); regions <- list(); w <- D[,s$w]
    for(k in which(e$mod)) {
      f <- fits[[match(e$to[k],p$outcomes)]]; ib <- e$from[k]; iq <- interaction_name(e$from[k],s$w); label <- paste(e$from[k],"\u2192",e$to[k])
      b <- f$coef[[ib]]; q <- f$coef[[iq]]; vbb <- f$V[ib,ib]; vbq <- f$V[ib,iq]; vqq <- f$V[iq,iq]; crit <- stats::qt(1-(1-level)/2,f$df)
      est <- b+q*probes$w; sd <- conditional_se(probes$w,vbb,vbq,vqq)
      t <- est/sd
      t[is.nan(t)] <- NA_real_
      slopes[[length(slopes)+1L]] <- data.frame(path=label,level=probes$level,w=probes$w,Est=est,SE=sd,t=t,p=2*stats::pt(-abs(t),f$df),LLCI=est-crit*sd,ULCI=est+crit*sd,stringsAsFactors=FALSE)
      if(length(unique(w))>2L) regions[[length(regions)+1L]] <- cbind(path=label,johnson_neyman(b,q,vbb,vbq,vqq,crit,w),stringsAsFactors=FALSE)
      moderation[[label]] <- list(b=b,q=q,vbb=vbb,vbq=vbq,vqq=vqq,crit=crit,range=range(w),w=s$w,probes=probes$w)
    }
    tables$slopes <- do.call(rbind,slopes)
    if(length(regions)) tables$jn <- do.call(rbind,regions)
  }
  for(tb in names(tables)) rownames(tables[[tb]]) <- NULL
  tables$fit <- path_fit_measures(p, s)
  tables$descriptives <- descriptive_statistics(scores)
  coefs <- tables$coefficients
  term_label <- function(to,term) {
    i <- vapply(seq_along(to), function(j) match(TRUE, coefs$Outcome == to[j] & coefs$Term == term[j]), integer(1))
    paste0(formatC(coefs$b[i],format="f",digits=3),significance_stars(coefs$p[i]))
  }
  structure(list(engine="path",spec=s,n=n,omitted=p$omitted,tables=tables,moderation=moderation,notes=unique(notes),
    edge_labels=stats::setNames(term_label(e$to,e$from),paste(e$from,e$to,sep=">")),
    mod_labels=stats::setNames(term_label(e$to[e$mod],interaction_name(e$from[e$mod],s$w)),paste(e$from[e$mod],e$to[e$mod],sep=">")),
    settings=list(boot=boot,conf=conf,seed=seed,se=se,center=isTRUE(center),probe=probe,ci=ci),bootstrap=list(requested=boot,redrawn=redrawn),
    measurement="",timestamp=Sys.time()),class="cafa_result")
}

# Single entry point used by the app and by exported reproduction scripts.
run_analysis <- function(data, graph, latent=FALSE, measurement="", boot=5000L, conf=95, seed=2026L,
                         se="ols", center=FALSE, probe="sd", ci="perc", cores=NULL, estimator="ML") {
  if(isTRUE(latent)) run_latent(data,graph,measurement,boot=boot,conf=conf,seed=seed,ci=ci,cores=cores,estimator=estimator)
  else run_path(data,graph,boot=boot,conf=conf,seed=seed,se=se,center=center,probe=probe,ci=ci)
}
