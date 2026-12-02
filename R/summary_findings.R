# Deterministic \u00d6ZET BULGULAR (UX). Numbers come only from cafa_result tables.

`%||%` <- function(a, b) if (!is.null(a)) a else b

ci_excludes_zero <- function(lo, hi) {
  !is.na(lo) & !is.na(hi) & (lo > 0 | hi < 0)
}

# Pull exact numeric facts from result tables (path OLS or latent lavaan).
extract_findings_facts <- function(r) {
  stopifnot(inherits(r, "cafa_result") || is.list(r))
  conf <- r$settings$conf %||% 95
  alpha <- (100-conf)/100
  boot <- r$settings$boot %||% NA_integer_
  ci <- r$settings$ci %||% "perc"
  kind <- r$spec$kind %||% "model"
  ef <- r$tables$effects
  effects <- list()
  if (!is.null(ef) && nrow(ef)) {
    plain <- is.na(ef$level) | (!length(r$spec$w))
    rows <- ef[plain | ef$type %in% c("direct", "indirect", "total", "total_indirect"), , drop = FALSE]
    if (!nrow(rows)) rows <- ef
    for (i in seq_len(nrow(rows))) {
      effects[[length(effects) + 1L]] <- list(
        type = rows$type[i],
        path = rows$path[i],
        est = as.numeric(rows$Est[i]),
        se = if ("BootSE" %in% names(rows)) as.numeric(rows$BootSE[i]) else NA_real_,
        llci = as.numeric(rows$LLCI[i]),
        ulci = as.numeric(rows$ULCI[i]),
        supported = isTRUE(ci_excludes_zero(rows$LLCI[i], rows$ULCI[i])),
        level = if ("level" %in% names(rows)) rows$level[i] else NA_character_,
        w = if ("w" %in% names(rows)) rows$w[i] else NA_real_
      )
    }
  }
  index <- list()
  if (!is.null(r$tables$index) && nrow(r$tables$index)) {
    ix <- r$tables$index
    for (i in seq_len(nrow(ix))) {
      index[[length(index) + 1L]] <- list(
        path = ix$path[i],
        est = as.numeric(ix$Est[i]),
        llci = as.numeric(ix$LLCI[i]),
        ulci = as.numeric(ix$ULCI[i]),
        supported = isTRUE(ci_excludes_zero(ix$LLCI[i], ix$ULCI[i]))
      )
    }
  }
  fit <- NULL
  if (identical(r$engine, "latent") && !is.null(r$tables$fit)) {
    f <- r$tables$fit
    fit <- list(
      chisq = suppressWarnings(as.numeric(f$chisq)),
      df = suppressWarnings(as.numeric(f$df)),
      pvalue = suppressWarnings(as.numeric(f$pvalue)),
      cfi = suppressWarnings(as.numeric(f$cfi)),
      tli = suppressWarnings(as.numeric(f$tli)),
      rmsea = suppressWarnings(as.numeric(f$rmsea)),
      rmsea_lo = suppressWarnings(as.numeric(f$rmsea.ci.lower)),
      rmsea_hi = suppressWarnings(as.numeric(f$rmsea.ci.upper)),
      srmr = suppressWarnings(as.numeric(f$srmr)),
      estimator = r$settings$estimator %||% "ML",
      scaled = isTRUE(f$scaled)
    )
  }
  coefs <- list()
  interactions <- list()
  edges <- r$spec$edges
  moderated <- if(!is.null(edges)) edges[edges$mod,,drop=FALSE]
  interaction_terms <- interaction_name(moderated$from,r$spec$w)
  cf <- r$tables$coefficients
  if (!is.null(cf) && nrow(cf)) {
    keep <- cf$Term != "(Intercept)"
    for (i in which(keep)) {
      item <- list(
        outcome = cf$Outcome[i],
        term = cf$Term[i],
        b = as.numeric(cf$b[i]),
        se = as.numeric(cf$SE[i]),
        p = if ("p" %in% names(cf)) as.numeric(cf$p[i]) else NA_real_,
        llci = if ("LLCI" %in% names(cf)) as.numeric(cf$LLCI[i]) else NA_real_,
        ulci = if ("ULCI" %in% names(cf)) as.numeric(cf$ULCI[i]) else NA_real_,
        supported = if ("p" %in% names(cf) && !is.na(cf$p[i])) isTRUE(cf$p[i] < alpha) else
          isTRUE(ci_excludes_zero(
            if ("LLCI" %in% names(cf)) cf$LLCI[i] else NA_real_,
            if ("ULCI" %in% names(cf)) cf$ULCI[i] else NA_real_))
      )
      if (any(moderated$to==item$outcome & interaction_terms==item$term)) {
        interactions[[length(interactions) + 1L]] <- item
      } else {
        coefs[[length(coefs) + 1L]] <- item
      }
    }
  }
  slopes <- list()
  sl <- r$tables$slopes
  if (!is.null(sl) && nrow(sl)) {
    for (i in seq_len(nrow(sl))) {
      slopes[[length(slopes) + 1L]] <- list(
        path = sl$path[i],
        level = as.character(sl$level[i]),
        w = as.numeric(sl$w[i]),
        est = as.numeric(sl$Est[i]),
        se = if ("SE" %in% names(sl)) as.numeric(sl$SE[i]) else NA_real_,
        p = if ("p" %in% names(sl)) as.numeric(sl$p[i]) else NA_real_,
        llci = as.numeric(sl$LLCI[i]),
        ulci = as.numeric(sl$ULCI[i]),
        supported = if ("p" %in% names(sl) && !is.na(sl$p[i])) isTRUE(sl$p[i] < alpha)
          else isTRUE(ci_excludes_zero(sl$LLCI[i], sl$ULCI[i]))
      )
    }
  }
  list(
    engine = r$engine %||% "path",
    kind = kind,
    n = r$n %||% NA_integer_,
    omitted = r$omitted %||% 0L,
    conf = conf,
    boot = boot,
    ci = ci,
    x = r$spec$x %||% character(),
    m = r$spec$m %||% character(),
    y = r$spec$y %||% character(),
    w = r$spec$w %||% NULL,
    effects = effects,
    index = index,
    fit = fit,
    coefs = coefs,
    interactions = interactions,
    slopes = slopes,
    has_moderator = length(r$spec$w %||% character()) > 0L
  )
}

tpl <- function(..., .envir = parent.frame()) {
  as.character(glue::glue(..., .envir = .envir, .null = "NA"))
}

effect_phrase_tr <- function(type, path) {
  head <- switch(type,
    direct = "Do\u011frudan etki",
    indirect = "Dolayl\u0131 etki",
    total_indirect = "Toplam dolayl\u0131 etki",
    total = "Toplam etki",
    "Etki")
  if (is.null(path) || is.na(path) || !nzchar(path)) head else paste0(head, " (", path, ")")
}

is_unconditional_effect <- function(e) {
  is.null(e$level) || length(e$level) == 0L || is.na(e$level) || !nzchar(as.character(e$level))
}

conditional_indirect_effect <- function(e) {
  e$type %in% c("indirect", "total_indirect") && !is_unconditional_effect(e)
}

conditional_indirect_level <- function(e, w, lang) {
  level <- if (isTRUE(is.finite(e$w))) level_label(e$level, e$w, lang) else e$level
  paste0(w, " = ", level)
}

conditional_indirect_plain <- function(facts, lang) {
  effects <- Filter(conditional_indirect_effect, facts$effects)
  vapply(effects, function(e) {
    label <- effect_label(e$type, e$path, lang)
    level <- conditional_indirect_level(e, facts$w, lang)
    verdict <- if (anyNA(c(e$llci, e$ulci))) {
      tx(lang, "g\u00fcven aral\u0131\u011f\u0131 hesaplanamad\u0131", "confidence interval unavailable")
    } else if (isTRUE(e$supported)) {
      tx(lang, "g\u00fcven aral\u0131\u011f\u0131 s\u0131f\u0131r\u0131 d\u0131\u015far\u0131da b\u0131rak\u0131yor", "the confidence interval excludes zero")
    } else {
      tx(lang, "g\u00fcven aral\u0131\u011f\u0131 s\u0131f\u0131r\u0131 i\u00e7eriyor", "the confidence interval includes zero")
    }
    paste0(label, " (", level, ") \u2014 ", verdict, ".")
  }, character(1))
}

# APA-oriented scientific Turkish paragraphs (numbers injected only).
findings_scientific_paragraphs <- function(facts, lang = "tr") {
  if (!identical(lang, "tr")) {
    # Phase-3 UI is Turkish-first; English mirrors the same numbers.
    return(findings_scientific_paragraphs_en(facts))
  }
  conf <- facts$conf
  boot <- facts$boot
  ci_lab <- if (identical(facts$ci, "bc")) "yanl\u0131l\u0131k d\u00fczeltilmi\u015f bootstrap" else "y\u00fczdelik bootstrap"
  kind_lab <- switch(facts$kind,
    mediation = "arac\u0131l\u0131k",
    moderation = "d\u00fczenleyicilik",
    conditional = "ko\u015fullu arac\u0131l\u0131k",
    regression = "do\u011frudan regresyon",
    "ko\u015fullu s\u00fcre\u00e7")
  xs <- paste(facts$x, collapse = ", ")
  ys <- paste(facts$y, collapse = ", ")
  ms <- if (length(facts$m)) paste(facts$m, collapse = ", ") else NULL
  ws <- if (length(facts$w)) as.character(facts$w) else NULL
  ms_bit <- if (!is.null(ms)) paste0("; arac\u0131: ", ms) else ""
  ws_bit <- if (!is.null(ws)) paste0("; d\u00fczenleyici: ", ws) else ""
  n <- facts$n
  paras <- character()
  paras <- c(paras, tpl(
    "Bu {kind_lab} analizi tam g\u00f6zlem say\u0131s\u0131 N = {n} ile y\u00fcr\u00fct\u00fclm\u00fc\u015ft\u00fcr ",
    "(ba\u011f\u0131ms\u0131z: {xs}; ba\u011f\u0131ml\u0131: {ys}{ms_bit}{ws_bit}",
    "). \u00c7\u0131kar\u0131m, %{conf} {ci_lab} g\u00fcven aral\u0131\u011f\u0131na dayanmaktad\u0131r",
    if (!is.na(boot)) paste0(" (", boot, " yeniden \u00f6rnekleme)") else "",
    " (Preacher ve Hayes, 2004, 2008; Shrout ve Bolger, 2002)."))
  for (ef in facts$effects) {
    if (!ef$type %in% c("indirect", "direct", "total", "total_indirect")) next
    if (!is_unconditional_effect(ef) && !conditional_indirect_effect(ef)) next
    lab <- effect_phrase_tr(ef$type, ef$path)
    if (conditional_indirect_effect(ef)) lab <- paste0(lab, " (", conditional_indirect_level(ef, ws, "tr"), ")")
    est <- fmt_num(ef$est); lo <- fmt_num(ef$llci); hi <- fmt_num(ef$ulci)
    if (anyNA(c(ef$llci, ef$ulci))) {
      paras <- c(paras, tpl("{lab} i\u00e7in nokta kestirimi B = {est}. G\u00fcven aral\u0131\u011f\u0131 hesaplanamad\u0131."))
    } else if (isTRUE(ef$supported)) {
      paras <- c(paras, tpl(
        "{lab} i\u00e7in nokta kestirimi B = {est} olup %{conf} GA [{lo}, {hi}] s\u0131f\u0131r\u0131 d\u0131\u015far\u0131da b\u0131rakm\u0131\u015ft\u0131r; ",
        "bu nedenle etki istatistiksel olarak anlaml\u0131 kabul edilmi\u015ftir."))
    } else {
      paras <- c(paras, tpl(
        "{lab} i\u00e7in nokta kestirimi B = {est} olup %{conf} GA [{lo}, {hi}] s\u0131f\u0131r\u0131 i\u00e7ermektedir; ",
        "bu nedenle etki bu analizde istatistiksel olarak desteklenmemektedir."))
    }
  }
  for (ix in facts$index) {
    est <- fmt_num(ix$est); lo <- fmt_num(ix$llci); hi <- fmt_num(ix$ulci)
    path_bit <- if (!is.null(ix$path) && nzchar(ix$path)) paste0(" (", ix$path, ")") else ""
    if (isTRUE(ix$supported)) {
      paras <- c(paras, tpl(
        "D\u00fczenlenen arac\u0131l\u0131k indeksi{path_bit} = {est} (%{conf} GA [{lo}, {hi}]); ",
        "aral\u0131k s\u0131f\u0131r\u0131 d\u0131\u015far\u0131da b\u0131rakt\u0131\u011f\u0131 i\u00e7in dolayl\u0131 etkinin d\u00fczenleyiciye ba\u011fl\u0131 de\u011fi\u015fimi desteklenmektedir (Hayes, 2015)."))
    } else {
      paras <- c(paras, tpl(
        "D\u00fczenlenen arac\u0131l\u0131k indeksi{path_bit} = {est} (%{conf} GA [{lo}, {hi}]); ",
        "aral\u0131k s\u0131f\u0131r\u0131 i\u00e7erdi\u011fi i\u00e7in d\u00fczenlenen arac\u0131l\u0131k bu modelde desteklenmemektedir (Hayes, 2015)."))
    }
  }
  if (!is.null(facts$fit)) {
    f <- facts$fit
    paras <- c(paras, tpl(
      "Gizil model uyumu ({f$estimator}): \u03c7\u00b2({fmt_num(f$df, 0)}) = {fmt_num(f$chisq)}, p = {fmt_p(f$pvalue)}; ",
      "CFI = {fmt_num(f$cfi)}, TLI = {fmt_num(f$tli)}, RMSEA = {fmt_num(f$rmsea)} ",
      "(90% GA [{fmt_num(f$rmsea_lo)}, {fmt_num(f$rmsea_hi)}]), SRMR = {fmt_num(f$srmr)}. ",
      "Yakla\u015f\u0131k e\u015fikler i\u00e7in s\u0131k\u00e7a CFI/TLI \u2265 .95, RMSEA \u2264 .06 ve SRMR \u2264 .08 an\u0131l\u0131r (Hu ve Bentler, 1999); ",
      "bu de\u011ferler kesin karar kural\u0131 de\u011fil, betimleyici rehberdir."))
  }
  # Moderation / interaction terms (X \u00d7 W, M \u00d7 W, \u2026)
  if (length(facts$interactions)) {
    for (ix in facts$interactions) {
      b <- fmt_num(ix$b); se <- fmt_num(ix$se); p <- fmt_p(ix$p)
      sig_lab <- if (isTRUE(ix$supported)) "anlaml\u0131d\u0131r" else "anlaml\u0131 de\u011fildir"
      paras <- c(paras, tpl(
        "D\u00fczenleyici etki ({ix$term}) i\u00e7in {ix$outcome} denkleminde nokta kestirimi B = {b} (SE = {se}",
        if (!is.na(ix$p)) paste0(", p = ", p) else "",
        ") olup, etki istatistiksel olarak {sig_lab}."))
    }
  }
  # Conditional (simple-slope) effects across W levels
  if (length(facts$slopes)) {
    wlab <- if (!is.null(ws)) ws else "W"
    paras <- c(paras, tpl(
      "D\u00fczenleyici de\u011fi\u015fkenin ({wlab}) farkl\u0131 seviyelerinde odak yorday\u0131c\u0131n\u0131n ko\u015fullu etkileri incelendi\u011finde:"))
    by_path <- split(facts$slopes, vapply(facts$slopes, `[[`, "", "path"))
    for (path in names(by_path)) {
      bits <- vapply(by_path[[path]], function(sl) {
        est <- fmt_num(sl$est); lo <- fmt_num(sl$llci); hi <- fmt_num(sl$ulci)
        lvl <- if (!is.null(sl$level) && nzchar(sl$level)) sl$level else fmt_num(sl$w)
        paste0(lvl, ": B = ", est, " (%", conf, " GA [", lo, ", ", hi, "]",
               if (isTRUE(sl$supported)) "; desteklenir" else "; desteklenmez", ")")
      }, character(1))
      paras <- c(paras, paste0(path, " yolu \u2014 ", paste(bits, collapse = "; "), "."))
    }
  }
  # A few focal path coefficients with p (when available)
  if (length(facts$coefs)) {
    shown <- 0L
    for (co in facts$coefs) {
      if (shown >= 6L) break
      if (!co$term %in% c(facts$x, facts$m, facts$w, facts$y)) next
      b <- fmt_num(co$b); se <- fmt_num(co$se); p <- fmt_p(co$p)
      paras <- c(paras, tpl(
        "{co$outcome} denkleminde {co$term} i\u00e7in B = {b} (SE = {se}",
        if (!is.na(co$p)) paste0(", p = ", p) else "", ")."))
      shown <- shown + 1L
    }
  }
  paras <- c(paras,
    "Yorum s\u0131n\u0131r\u0131: Anlaml\u0131 dolayl\u0131 veya d\u00fczenlenen etkiler tek ba\u015f\u0131na nedensellik kan\u0131t\u0131 de\u011fildir; zamansal s\u0131ra ve kar\u0131\u015ft\u0131r\u0131c\u0131lar tasar\u0131mla de\u011ferlendirilmelidir (Hayes ve Rockwood, 2017).")
  if (!is.na(n) && n < 100) {
    paras <- c(paras, tpl("\u00d6rneklem notu: N = {n} k\u00fc\u00e7\u00fckt\u00fcr; dolayl\u0131 etkilerde g\u00fc\u00e7 d\u00fc\u015f\u00fck ve aral\u0131klar geni\u015f olabilir."))
  }
  paras <- c(paras,
    "Kaynaklar: Preacher ve Hayes (2004, 2008); Shrout ve Bolger (2002); Hayes (2015); Hayes ve Rockwood (2017); Hu ve Bentler (1999).")
  paras
}

findings_scientific_paragraphs_en <- function(facts) {
  conf <- facts$conf
  boot <- facts$boot
  ci_lab <- if (identical(facts$ci, "bc")) "bias-corrected bootstrap" else "percentile bootstrap"
  kind_lab <- facts$kind
  xs <- paste(facts$x, collapse = ", ")
  ys <- paste(facts$y, collapse = ", ")
  n <- facts$n
  paras <- character()
  paras <- c(paras, tpl(
    "This {kind_lab} analysis used complete-case N = {n} (X: {xs}; Y: {ys}). ",
    "Inference relies on {conf}% {ci_lab} confidence intervals",
    if (!is.na(boot)) paste0(" (", boot, " resamples)") else "",
    " (Preacher & Hayes, 2004, 2008; Shrout & Bolger, 2002)."))
  for (ef in facts$effects) {
    if (!ef$type %in% c("indirect", "direct", "total", "total_indirect")) next
    if (!is_unconditional_effect(ef) && !conditional_indirect_effect(ef)) next
    lab <- effect_label(ef$type, ef$path, "en")
    if (conditional_indirect_effect(ef)) lab <- paste0(lab, " (", conditional_indirect_level(ef, facts$w, "en"), ")")
    est <- fmt_num(ef$est); lo <- fmt_num(ef$llci); hi <- fmt_num(ef$ulci)
    if (anyNA(c(ef$llci, ef$ulci))) {
      paras <- c(paras, tpl("For {lab}, B = {est}. The confidence interval could not be computed."))
      next
    }
    paras <- c(paras, tpl(
      "For {lab}, B = {est}, {conf}% CI [{lo}, {hi}]; ",
      if (isTRUE(ef$supported)) "the interval excludes zero, so the effect is statistically supported."
      else "the interval includes zero, so the effect is not supported in this analysis."))
  }
  for (ix in facts$index) {
    est <- fmt_num(ix$est); lo <- fmt_num(ix$llci); hi <- fmt_num(ix$ulci)
    path_bit <- if (!is.null(ix$path) && nzchar(ix$path)) paste0(" (", ix$path, ")") else ""
    paras <- c(paras, tpl(
      "Index of moderated mediation{path_bit} = {est} ({conf}% CI [{lo}, {hi}]; ",
      if (isTRUE(ix$supported)) "supported)." else "not supported)."))
  }
  if (length(facts$interactions)) {
    for (ix in facts$interactions) {
      b <- fmt_num(ix$b); se <- fmt_num(ix$se); p <- fmt_p(ix$p)
      paras <- c(paras, tpl(
        "For the interaction ({ix$term}) in the {ix$outcome} equation, B = {b} (SE = {se}",
        if (!is.na(ix$p)) paste0(", p = ", p) else "",
        "); the moderation effect is ",
        if (isTRUE(ix$supported)) "statistically significant." else "not statistically significant."))
    }
  }
  if (length(facts$slopes)) {
    wlab <- if (length(facts$w)) paste(facts$w, collapse = ", ") else "W"
    paras <- c(paras, tpl("Conditional effects of focal predictors across levels of {wlab}:"))
    by_path <- split(facts$slopes, vapply(facts$slopes, `[[`, "", "path"))
    for (path in names(by_path)) {
      bits <- vapply(by_path[[path]], function(sl) {
        paste0(sl$level, ": B = ", fmt_num(sl$est), " (", conf, "% CI [",
               fmt_num(sl$llci), ", ", fmt_num(sl$ulci), "]",
               if (isTRUE(sl$supported)) "; supported" else "; not supported", ")")
      }, character(1))
      paras <- c(paras, paste0(path, " \u2014 ", paste(bits, collapse = "; "), "."))
    }
  }
  if (!is.null(facts$fit)) {
    f <- facts$fit
    paras <- c(paras, tpl(
      "Latent model fit ({f$estimator}): \u03c7\u00b2({fmt_num(f$df, 0)}) = {fmt_num(f$chisq)}, p = {fmt_p(f$pvalue)}; ",
      "CFI = {fmt_num(f$cfi)}, TLI = {fmt_num(f$tli)}, RMSEA = {fmt_num(f$rmsea)}, SRMR = {fmt_num(f$srmr)} ",
      "(Hu & Bentler, 1999 thresholds are descriptive guides only)."))
  }
  paras <- c(paras,
    "References: Preacher & Hayes (2004, 2008); Shrout & Bolger (2002); Hayes (2015); Hayes & Rockwood (2017); Hu & Bentler (1999).")
  paras
}

# Layperson Turkish: same facts, no invented claims.
findings_plain_paragraphs <- function(facts, lang = "tr") {
  if (!identical(lang, "tr")) return(findings_plain_paragraphs_en(facts))
  xs <- paste(facts$x, collapse = ", ")
  ys <- paste(facts$y, collapse = ", ")
  ms <- if (length(facts$m)) paste(facts$m, collapse = ", ") else NULL
  ws <- if (length(facts$w)) as.character(facts$w) else NULL
  ms_bit <- if (!is.null(ms)) paste0(" ", ms, " \u00fczerinden") else ""
  ws_bit <- if (!is.null(ws)) paste0(" ve ", ws, " d\u00fczeyine g\u00f6re") else ""
  paras <- character()
  paras <- c(paras, tpl(
    "K\u0131saca: Bu analiz, {xs} ile {ys} aras\u0131ndaki ili\u015fkiyi{ms_bit}{ws_bit}",
    " say\u0131sal olarak \u00f6zetler. A\u015fa\u011f\u0131daki c\u00fcmleler yaln\u0131zca bu ko\u015fumdaki kestirimlere dayan\u0131r."))
  inds <- Filter(function(e) identical(e$type, "indirect") && is_unconditional_effect(e), facts$effects)
  dirs <- Filter(function(e) identical(e$type, "direct") && is_unconditional_effect(e), facts$effects)
  if (length(inds)) {
    ok <- vapply(inds, function(e) isTRUE(e$supported), logical(1))
    if (any(ok)) {
      paras <- c(paras, paste0(
        "Arac\u0131 yol(lar) i\u00e7in sonu\u00e7lar, dolayl\u0131 ba\u011flant\u0131n\u0131n bu \u00f6rneklemde desteklendi\u011fini g\u00f6steriyor ",
        "(g\u00fcven aral\u0131\u011f\u0131 s\u0131f\u0131r\u0131 i\u00e7ermiyor). Yani ", xs, " ile ", ys,
        " aras\u0131ndaki ili\u015fkinin bir k\u0131sm\u0131 arac\u0131 de\u011fi\u015fken(ler) \u00fczerinden a\u00e7\u0131klanabilir g\u00f6r\u00fcn\u00fcyor."))
    } else {
      paras <- c(paras, paste0(
        "Arac\u0131 yol(lar) i\u00e7in g\u00fcven aral\u0131klar\u0131 s\u0131f\u0131r\u0131 i\u00e7eriyor; bu \u00f6rneklemde dolayl\u0131 ba\u011flant\u0131 net bi\u00e7imde desteklenmiyor."))
    }
  }
  paras <- c(paras, conditional_indirect_plain(facts, "tr"))
  if (length(dirs)) {
    ok <- vapply(dirs, function(e) isTRUE(e$supported), logical(1))
    if (any(ok) && any(!ok)) {
      paras <- c(paras, "Do\u011frudan yollardan baz\u0131lar\u0131 desteklenirken baz\u0131lar\u0131 desteklenmiyor; tablolardaki her X\u2013Y \u00e7iftine ayr\u0131 bak\u0131n.")
    } else if (any(ok)) {
      paras <- c(paras, paste0(
        "Do\u011frudan etki(ler) de destekleniyor: ", xs, " ile ", ys,
        " aras\u0131nda arac\u0131dan ba\u011f\u0131ms\u0131z bir ba\u011flant\u0131 i\u015fareti var."))
    } else {
      paras <- c(paras, "Do\u011frudan etki(ler) bu analizde desteklenmiyor (g\u00fcven aral\u0131\u011f\u0131 s\u0131f\u0131r\u0131 i\u00e7eriyor).")
    }
  }
  if (length(facts$interactions)) {
    supported <- Filter(function(e) isTRUE(e$supported),facts$interactions)
    if (length(supported)) {
      terms <- vapply(supported,function(e) paste(e$term,"\u2192",e$outcome),character(1))
      paras <- c(paras, paste0(
        "D\u00fczenleyici etki: ", ws, " i\u00e7in desteklenen etkile\u015fimler: ", paste(terms, collapse = ", "), "."))
    } else {
      paras <- c(paras, paste0(
        "D\u00fczenleyici etki: ", ws, " i\u00e7in etkile\u015fimler bu \u00f6rneklemde anlaml\u0131 bulunmad\u0131."))
    }
  }
  if (length(facts$slopes)) {
    ok_sl <- any(vapply(facts$slopes, function(e) isTRUE(e$supported), logical(1)))
    paras <- c(paras, paste0(
      "Ko\u015fullu etkiler: ", ws, " d\u00fczeyine g\u00f6re yol g\u00fc\u00e7leri de\u011fi\u015febilir; ",
      if (ok_sl) "baz\u0131 seviyelerde etki desteklenirken baz\u0131lar\u0131nda desteklenmeyebilir. "
      else "bu ko\u015fumda ko\u015fullu etkilerin \u00e7o\u011fu net destek g\u00f6stermiyor. ",
      "Ayr\u0131nt\u0131 i\u00e7in ko\u015fullu etki tablosuna/grafi\u011fine bak\u0131n."))
  }
  if (length(facts$index)) {
    ok <- vapply(facts$index, function(e) isTRUE(e$supported), logical(1))
    if (any(ok)) {
      paras <- c(paras, paste0(
        "D\u00fczenleyici (", ws, ") de\u011fi\u015ftik\u00e7e arac\u0131l\u0131\u011f\u0131n g\u00fcc\u00fc de de\u011fi\u015fiyor gibi g\u00f6r\u00fcn\u00fcyor; ",
        "yani dolayl\u0131 etki herkes i\u00e7in ayn\u0131 d\u00fczeyde de\u011fil."))
    } else {
      paras <- c(paras, paste0(
        "D\u00fczenleyici (", ws, ") i\u00e7in \u201cd\u00fczenlenen arac\u0131l\u0131k\u201d indeksi bu \u00f6rneklemde desteklenmedi; ",
        "yine de ko\u015fullu etkilere bakmak yararl\u0131 olabilir."))
    }
  } else if (isTRUE(facts$has_moderator) && !length(facts$interactions) && !length(facts$slopes)) {
    paras <- c(paras, paste0(
      "Bu modelde d\u00fczenleyici (", ws, ") tan\u0131ml\u0131; ko\u015fullu etki \u00f6zetleri \u00fcretilmediyse \u0130statistiksel \u00e7\u0131kt\u0131daki tablolara bak\u0131n."))
  }
  if (!is.null(facts$fit)) {
    f <- facts$fit
    paras <- c(paras, tpl(
      "Gizil modelin veriye uyumu \u00f6zetle \u015f\u00f6yle: CFI = {fmt_num(f$cfi)}, RMSEA = {fmt_num(f$rmsea)}, SRMR = {fmt_num(f$srmr)}. ",
      "Bu say\u0131lar modelin genel olarak verilere ne kadar uydu\u011funa dair kaba bir fikir verir; tek ba\u015f\u0131na \u201ciyi/k\u00f6t\u00fc\u201d damgas\u0131 de\u011fildir."))
  }
  paras <- c(paras,
    "\u00d6nemli: Bu \u00f6zet istatistiksel destektir; neden\u2013sonu\u00e7 kan\u0131t\u0131 de\u011fildir. Ger\u00e7ek hayatta karar verirken \u00e7al\u0131\u015fma tasar\u0131m\u0131n\u0131 da dikkate al\u0131n.")
  paras
}

findings_plain_paragraphs_en <- function(facts) {
  xs <- paste(facts$x, collapse = ", ")
  ys <- paste(facts$y, collapse = ", ")
  ws <- if (length(facts$w)) paste(facts$w, collapse = ", ") else NULL
  paras <- c(tpl("In short, this analysis summarises the link between {xs} and {ys} using only the numbers from this run."))
  inds <- Filter(function(e) identical(e$type, "indirect") && is_unconditional_effect(e), facts$effects)
  if (length(inds)) {
    ok <- any(vapply(inds, function(e) isTRUE(e$supported), logical(1)))
    paras <- c(paras, if (ok)
      "The indirect path(s) are supported (CI excludes zero)."
      else "The indirect path(s) are not clearly supported (CI includes zero).")
  }
  paras <- c(paras, conditional_indirect_plain(facts, "en"))
  if (length(facts$interactions)) {
    supported <- Filter(function(e) isTRUE(e$supported),facts$interactions)
    if (length(supported)) {
      terms <- vapply(supported,function(e) paste(e$term,"\u2192",e$outcome),character(1))
      paras <- c(paras,paste0("Moderation: supported interactions involving ", ws, ": ", paste(terms,collapse=", "), "."))
    } else {
      paras <- c(paras,paste0("Moderation: interactions involving ", ws, " were not significant in this sample."))
    }
  }
  if (length(facts$slopes)) {
    paras <- c(paras, paste0("Conditional effects vary across levels of ", ws, "; see the conditional-effects table/plot for detail."))
  }
  if (length(facts$index)) {
    ok <- any(vapply(facts$index, function(e) isTRUE(e$supported), logical(1)))
    paras <- c(paras, if (ok)
      paste0("Moderated mediation: the indirect effect appears to depend on ", ws, ".")
      else paste0("The index of moderated mediation for ", ws, " was not supported in this sample."))
  }
  paras <- c(paras, "This is statistical support, not proof of causation.")
  paras
}

# Optional local Ollama polish (temperature = 0). Reject output if numbers drift.
ollama_polish_text <- function(text, lang = "tr") {
  if (!requireNamespace("httr2", quietly = TRUE)) return(NULL)
  model <- getOption("CAfA.ollama_model", "llama3.2")
  host <- getOption("CAfA.ollama_host", "http://127.0.0.1:11434")
  nums <- unique(regmatches(text, gregexpr("-?[0-9]+\\.?[0-9]*", text))[[1]])
  prompt <- paste0(
    "A\u015fa\u011f\u0131daki T\u00fcrk\u00e7e istatistik \u00f6zetini yaln\u0131zca dil a\u00e7\u0131s\u0131ndan d\u00fczelt. ",
    "Hi\u00e7bir say\u0131y\u0131, de\u011fi\u015fken ad\u0131n\u0131, sonucun y\u00f6n\u00fcn\u00fc veya iddiay\u0131 de\u011fi\u015ftirme. ",
    "Yeni bilgi ekleme. Yaln\u0131zca d\u00fczeltilmi\u015f metni d\u00f6nd\u00fcr.\n\n", text)
  if (!identical(lang, "tr")) {
    prompt <- paste0("Polish the following statistical summary for clarity only. ",
                     "Do not change any numbers, variable names, or claims. Return only the polished text.\n\n", text)
  }
  out <- tryCatch({
    resp <- httr2::request(paste0(host, "/api/generate")) |>
      httr2::req_body_json(list(
        model = model, prompt = prompt, stream = FALSE,
        options = list(temperature = 0, seed = 0)
      )) |>
      httr2::req_timeout(20) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) >= 400) return(NULL)
    body <- httr2::resp_body_json(resp)
    as.character(body$response %||% "")
  }, error = function(e) NULL)
  if (is.null(out) || !nzchar(out)) return(NULL)
  if (length(nums)) {
    missing <- nums[!vapply(nums, function(n) grepl(n, out, fixed = TRUE), logical(1))]
    if (length(missing)) return(NULL)
  }
  out
}

generate_summary_findings <- function(r, lang = "tr", polish = NULL) {
  facts <- extract_findings_facts(r)
  sci <- findings_scientific_paragraphs(facts, lang)
  plain <- findings_plain_paragraphs(facts, lang)
  source_note <- if (identical(lang, "tr"))
    "\u00dcretim: deterministik \u015fablon (glue); say\u0131lar yaln\u0131zca analiz \u00e7\u0131kt\u0131s\u0131ndan."
  else
    "Generated by deterministic templates (glue); numbers come only from the analysis output."
  polished <- FALSE
  if (isTRUE(polish %||% getOption("CAfA.use_ollama", FALSE))) {
    sci_txt <- paste(sci, collapse = "\n\n")
    plain_txt <- paste(plain, collapse = "\n\n")
    sci2 <- ollama_polish_text(sci_txt, lang)
    plain2 <- ollama_polish_text(plain_txt, lang)
    if (!is.null(sci2)) { sci <- strsplit(sci2, "\n\n", fixed = TRUE)[[1]]; polished <- TRUE }
    if (!is.null(plain2)) { plain <- strsplit(plain2, "\n\n", fixed = TRUE)[[1]]; polished <- TRUE }
    if (polished) {
      source_note <- if (identical(lang, "tr"))
        "\u00dcretim: deterministik \u015fablon + iste\u011fe ba\u011fl\u0131 Ollama dil cilas\u0131 (temperature = 0; say\u0131 do\u011frulamas\u0131 ge\u00e7ti)."
      else
        "Generated by deterministic templates + optional Ollama polish (temperature = 0; number check passed)."
    }
  }
  list(facts = facts, scientific = sci, plain = plain, source = source_note, polished = polished)
}

# Backward-compatible flat lines for .txt export / older callers.
interpret_result_lines <- function(r, lang = "tr") {
  out <- tryCatch(generate_summary_findings(r, lang), error = function(e) NULL)
  if (is.null(out)) return(tx(lang, "\u00d6zet \u00fcretilemedi.", "Summary could not be produced."))
  c(out$scientific, "", out$plain, "", out$source)
}
