# The graph is the analysis specification, not a decorative preview.
empty_graph <- function() list(version=1L,nodes=list(),edges=list(),moderations=list())

# Familiar conditional-process layouts, offered as starting templates only.
template_models <- c(1L,4L,6L,7L,8L,14L,15L,58L,59L)

template_edges <- function(model, x, y, m=character(), w=NULL) {
  model <- as.integer(model)
  if(length(model)!=1L || is.na(model) || !model %in% template_models) stop("Desteklenmeyen \u015fablon.",call.=FALSE)
  if(length(x)!=1L || length(y)!=1L || !nzchar(x) || !nzchar(y)) stop("Bir X ve bir Y se\u00e7in.",call.=FALSE)
  if(model==1L) m <- character()
  moderated <- !model %in% c(4L,6L)
  if(model!=1L && !length(m)) stop("Arac\u0131 de\u011fi\u015fken se\u00e7in.",call.=FALSE)
  if(model==6L && length(m)<2L) stop("Seri model i\u00e7in s\u0131ral\u0131 en az iki arac\u0131 se\u00e7in.",call.=FALSE)
  if(length(m)>10L) stop("En fazla 10 arac\u0131 desteklenir.",call.=FALSE)
  if(moderated && (length(w)!=1L || !nzchar(w))) stop("Bir W d\u00fczenleyicisi se\u00e7in.",call.=FALSE)
  if(!moderated) w <- NULL
  if(anyDuplicated(c(x,y,m,w))) stop("De\u011fi\u015fken rolleri \u00e7ak\u0131\u015famaz.",call.=FALSE)
  from <- c(x,rep(x,length(m)),m); to <- c(y,m,rep(y,length(m)))
  mod <- c(model %in% c(1L,8L,15L,59L),rep(model %in% c(7L,8L,58L,59L),length(m)),rep(model %in% c(14L,15L,58L,59L),length(m)))
  if(model==6L) for(i in seq_len(length(m)-1L)) for(j in (i+1L):length(m)) {from <- c(from,m[i]); to <- c(to,m[j]); mod <- c(mod,FALSE)}
  list(m=m,w=w,edges=data.frame(from=from,to=to,mod=mod,stringsAsFactors=FALSE))
}

model_graph <- function(model, x, y, m=character(), w=NULL, cov=character()) {
  model <- as.integer(model)
  tpl <- template_edges(model,x,y,m,w); m <- tpl$m; w <- tpl$w
  vars <- c(x,m,y,w,cov)
  if(anyDuplicated(vars)) stop("De\u011fi\u015fken rolleri \u00e7ak\u0131\u015famaz.",call.=FALSE)
  roles <- c("X",rep("M",length(m)),"Y",rep("W",length(w)),rep("C",length(cov)))
  ids <- paste0("n",seq_along(vars)); lookup <- stats::setNames(ids,vars)
  nodes <- lapply(seq_along(vars),function(i) {
    role <- roles[i]; mi <- match(vars[i],m)
    list(id=ids[i],variable=vars[i],role=role,
         px=if(role=="X") 120 else if(role=="Y") 780 else if(role=="W") 450 else if(role=="C") 100+120*sum(roles[seq_len(i)]=="C") else if(model==6L) 220+mi*430/(length(m)+1) else 450,
         py=if(role %in% c("X","Y")) 310 else if(role=="W") 70 else if(role=="C") 455 else if(model==6L) 190 else 130+mi*190/(length(m)+1))
  })
  e <- tpl$edges
  edges <- lapply(seq_len(nrow(e)),function(i) list(from=unname(lookup[e$from[i]]),to=unname(lookup[e$to[i]])))
  mods <- lapply(which(e$mod),function(i) c(list(moderator=unname(lookup[w])),edges[[i]]))
  list(version=1L,nodes=nodes,edges=edges,moderations=mods)
}

validate_graph <- function(graph, columns) {
  fail <- function(message) stop(message,call.=FALSE)
  if (!is.list(graph) || !identical(as.integer(graph$version),1L)) fail("Model dosyas\u0131 s\u00fcr\u00fcm\u00fc desteklenmiyor.")
  nodes <- graph$nodes; edges <- graph$edges; mods <- graph$moderations
  if (!is.list(nodes) || length(nodes)<2L || length(nodes)>30L) fail("Tuvale en az X ve Y ekleyin (en fazla 30 de\u011fi\u015fken).")
  scalar <- function(v) is.character(v) && length(v)==1L && !is.na(v) && nzchar(v)
  for(n in nodes) {
    if(!is.list(n) || !scalar(n$id) || !grepl("^n[0-9]+$",n$id) || !scalar(n$variable) || !scalar(n$role) || !n$role %in% c("X","Y","M","W","C")) fail("Ge\u00e7ersiz de\u011fi\u015fken d\u00fc\u011f\u00fcm\u00fc.")
    if(!is.numeric(n$px) || length(n$px)!=1L || !is.finite(n$px) || !is.numeric(n$py) || length(n$py)!=1L || !is.finite(n$py)) fail("Ge\u00e7ersiz tuval konumu.")
  }
  ids <- vapply(nodes,`[[`,character(1),"id"); vars <- vapply(nodes,`[[`,character(1),"variable"); roles <- vapply(nodes,`[[`,character(1),"role")
  if(anyDuplicated(ids) || anyDuplicated(vars)) fail("Her de\u011fi\u015fken tuvalde yaln\u0131zca bir kez yer alabilir.")
  if(!all(vars %in% columns)) fail("\u00c7izimdeki baz\u0131 de\u011fi\u015fkenler y\u00fckl\u00fc veride yok.")
  if(sum(roles=="X")<1L || sum(roles=="X")>5L || sum(roles=="Y")<1L || sum(roles=="Y")>5L || sum(roles=="W")>1L) fail("1\u20135 X, 1\u20135 Y ve en fazla bir W gerekli.")
  if(!is.list(edges) || !is.list(mods) || length(edges)>100L || length(mods)>length(edges)) fail("Ge\u00e7ersiz yol listesi.")
  edge_key <- function(e) paste(e$from,e$to,sep=">")
  for(e in edges) if(!is.list(e) || !scalar(e$from) || !scalar(e$to) || !all(c(e$from,e$to)%in%ids) || e$from==e$to) fail("Ge\u00e7ersiz y\u00f6nl\u00fc ok.")
  keys <- vapply(edges,edge_key,character(1))
  if(anyDuplicated(keys)) fail("Ayn\u0131 ok birden fazla kez \u00e7izilemez.")
  for(e in mods) if(!is.list(e) || !scalar(e$moderator) || !e$moderator %in% ids[roles=="W"] || !scalar(e$from) || !scalar(e$to) || !edge_key(e)%in%keys) fail("W, var olan bir etki yoluna ba\u011flanmal\u0131.")
  modkeys <- vapply(mods,edge_key,character(1))
  if(anyDuplicated(modkeys)) fail("Bir yolun d\u00fczenleyicisi yinelenemez.")
  covariances <- graph$covariances
  if(is.null(covariances)) covariances <- list()
  if(!is.list(covariances) || length(covariances)>20L) fail("Ge\u00e7ersiz kovaryans listesi.")
  role <- stats::setNames(roles,ids)
  vars_by_id <- stats::setNames(vars,ids)
  pairs <- lapply(covariances,function(e) {
    if(!is.list(e) || !scalar(e$from) || !scalar(e$to) || e$from==e$to ||
       !all(c(e$from,e$to) %in% ids) || !role[[e$from]] %in% c("X","Y") ||
       role[[e$from]]!=role[[e$to]]) fail("Kovaryans oku iki X veya iki Y aras\u0131nda \u00e7izilebilir.")
    sort(unname(vars_by_id[c(e$from,e$to)]))
  })
  cov <- data.frame(from=vapply(pairs,`[[`,character(1),1L),to=vapply(pairs,`[[`,character(1),2L),stringsAsFactors=FALSE)
  if(anyDuplicated(cov)) fail("Ayn\u0131 kovaryans birden fazla kez \u00e7izilemez.")
  cov <- cov[order(cov$from,cov$to),,drop=FALSE]
  rownames(cov) <- NULL
  list(ids=ids,vars=vars,roles=roles,from=vapply(edges,`[[`,character(1),"from"),to=vapply(edges,`[[`,character(1),"to"),keys=keys,modkeys=modkeys,covariances=cov)
}

# Any acyclic drawing with one or more X/Y, mediators and at most one W is
# analysable. Template numbers are reported only as a familiar label.
graph_spec <- function(graph, columns) {
  g <- validate_graph(graph,columns)
  fail <- function(message) stop(message,call.=FALSE)
  role <- stats::setNames(g$roles,g$ids); var <- stats::setNames(g$vars,g$ids)
  if(!length(g$from)) fail("X'ten Y'ye en az bir yol \u00e7izin.")
  if(!all(role[c(g$from,g$to)] %in% c("X","M","Y"))) fail("Oklar yaln\u0131zca X, M ve Y aras\u0131nda \u00e7izilir. W bir oka ba\u011flan\u0131r; kovaryatlar t\u00fcm denklemlere otomatik eklenir.")
  if(any(role[g$to]=="X")) fail("X'e ok gelemez; X modelin ba\u015flang\u0131c\u0131d\u0131r.")
  if(any(role[g$from]=="Y")) fail("Y'den ok \u00e7\u0131kamaz; Y modelin sonucudur.")
  mids <- g$ids[g$roles=="M"]
  if(length(mids)>10L) fail("En fazla 10 arac\u0131 desteklenir.")
  if(!all(mids %in% g$to) || !all(mids %in% g$from)) fail("Her arac\u0131ya en az bir ok gelmeli ve her arac\u0131dan en az bir ok \u00e7\u0131kmal\u0131.")
  # Order mediators by their directed relations, independent of screen position.
  ordered <- character(); remaining <- mids
  while(length(remaining)) {
    free <- remaining[!vapply(remaining,function(id) any(g$to==id & g$from %in% remaining),logical(1))]
    if(!length(free)) fail("D\u00f6ng\u00fcl\u00fc model desteklenmiyor.")
    ordered <- c(ordered,free[order(var[free])]); remaining <- setdiff(remaining,free)
  }
  wid <- g$ids[g$roles=="W"]
  if(length(wid) && !length(g$modkeys)) fail("W'yi d\u00fczenledi\u011fi oka ba\u011flay\u0131n veya tuvalden kald\u0131r\u0131n.")
  xids <- g$ids[g$roles=="X"]; xids <- xids[order(var[xids])]
  yids <- g$ids[g$roles=="Y"]; yids <- yids[order(var[yids])]
  sequence <- c(xids,ordered,yids)
  o <- order(match(g$to,sequence),match(g$from,sequence))
  edges <- data.frame(from=unname(var[g$from[o]]),to=unname(var[g$to[o]]),mod=g$keys[o] %in% g$modkeys,stringsAsFactors=FALSE)
  s <- list(x=unname(var[xids]),y=unname(var[yids]),m=unname(var[ordered]),
            w=if(length(wid)) unname(var[wid]) else NULL,cov=sort(g$vars[g$roles=="C"]),edges=edges,covariances=g$covariances)
  s$paths <- spec_paths(s)
  starts <- vapply(s$paths,function(p) s$edges$from[p[1L]],character(1))
  ends <- vapply(s$paths,function(p) s$edges$to[p[length(p)]],character(1))
  if(!all(s$x %in% starts)) fail("Her X'ten en az bir Y'ye yol \u00e7izin.")
  if(!all(s$y %in% ends)) fail("Her Y'ye en az bir X'ten yol \u00e7izin.")
  s$kind <- if(length(s$w)) {if(length(s$m)) "conditional" else "moderation"} else if(length(s$m)) "mediation" else "regression"
  s$model <- NA_integer_
  key <- function(e) sort(paste(e$from,e$to,e$mod))
  if(length(s$x)==1L && length(s$y)==1L) for(model in template_models) {
    tpl <- tryCatch(template_edges(model,s$x,s$y,s$m,s$w),error=function(e) NULL)
    if(!is.null(tpl) && identical(is.null(tpl$w),is.null(s$w)) && identical(key(tpl$edges),key(edges))) {s$model <- model; break}
  }
  s
}

# Every directed Xi-to-Yj route as a vector of edge rows; shorter paths first.
spec_paths <- function(s) {
  e <- s$edges
  ys <- s$y
  walk <- function(current) {
    if(current %in% ys) return(list(integer()))
    out <- list()
    for(k in which(e$from==current)) for(tail in walk(e$to[k])) out[[length(out)+1L]] <- c(k,tail)
    out
  }
  paths <- list()
  for(x in s$x) paths <- c(paths,walk(x))
  if(length(paths)>100L) stop("Model \u00e7ok fazla dolayl\u0131 yol i\u00e7eriyor (en fazla 100).",call.=FALSE)
  paths[order(lengths(paths))]
}

path_label <- function(s, path) paste(c(s$edges$from[path[1]],s$edges$to[path]),collapse=" \u2192 ")
path_endpoint <- function(s, path) s$edges$to[path[length(path)]]
path_start <- function(s, path) s$edges$from[path[1L]]
