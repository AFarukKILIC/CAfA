# Presentation layer shared by the app, the text report and print().
tx <- function(lang, tr, en) if(identical(lang,"en")) en else tr
fmt_num <- function(x, digits=3) ifelse(is.na(x),"",formatC(as.numeric(x),format="f",digits=digits))
fmt_p <- function(p) ifelse(is.na(p),"",ifelse(p<.001,"<.001",sub("^0","",formatC(as.numeric(p),format="f",digits=3))))

effect_label <- function(type, path, lang="tr") {
  head <- c(direct=tx(lang,"Do\u011frudan etki","Direct effect"),indirect=tx(lang,"Dolayl\u0131 etki","Indirect effect"),
            total_indirect=tx(lang,"Toplam dolayl\u0131 etki","Total indirect effect"),total=tx(lang,"Toplam etki","Total effect"),
            contrast=tx(lang,"Fark","Contrast"))[type]
  unname(ifelse(nzchar(path),paste0(head,": ",path),head))
}

level_label <- function(level, w, lang="tr") {
  shown <- if(identical(lang,"en")) level else sub("Mean","Ort.",sub("SD","SS",level,fixed=TRUE),fixed=TRUE)
  ifelse(is.na(level),"\u2014",paste0(shown," (",fmt_num(w),")"))
}

# Every result section as a list of display-ready character tables.
result_sections <- function(r, lang="tr") {
  t <- r$tables; latent <- identical(r$engine,"latent"); out <- list()
  alpha <- (100-r$settings$conf)/100
  section <- function(id,title,df,note=NULL,sig=NULL) out[[id]] <<- list(title=title,table=df,note=note,sig=sig)
  excludes_zero <- function(lo,hi) !is.na(lo) & !is.na(hi) & (lo>0 | hi<0)
  if (!is.null(t$descriptives)) {
    desc <- t$descriptives
    v <- desc$stats
    numbers <- seq_len(nrow(v))
    d <- data.frame(Variable = paste0(numbers, ". ", v$Variable),
                    Mean = fmt_num(v$Mean, 2), SD = fmt_num(v$SD, 2),
                    check.names = FALSE)
    if (latent) d[["\u03b1"]] <- fmt_num(desc$alpha)
    d$Skewness <- fmt_num(v$Skewness, 2)
    d$Kurtosis <- fmt_num(v$Kurtosis, 2)
    cells <- matrix(paste0(fmt_num(desc$correlation), significance_stars(desc$p)), nrow(v))
    cells[upper.tri(cells)] <- ""
    diag(cells) <- ifelse(is.finite(diag(desc$correlation)), "1", "")
    colnames(cells) <- numbers
    d <- cbind(d, as.data.frame(cells, optional = TRUE))
    section("descriptives", tx(lang, "Betimsel istatistikler ve korelasyonlar", "Descriptives and correlations"), d,
      note = paste0("N = ", r$n, ". ",
        tx(lang, "Modeldeki tam g\u00f6zlemler kullan\u0131ld\u0131. Korelasyonlar Pearson r (iki y\u00f6nl\u00fc). ",
                 "Based on complete cases in the model. Correlations are Pearson's r (two-sided). "),
        if (latent) tx(lang, "Gizil yap\u0131lar i\u00e7in madde ortalamalar\u0131 kullan\u0131ld\u0131. \u03b1 = ham puanlara dayal\u0131 Cronbach alfa. ",
                             "Constructs are represented by item means. \u03b1 = Cronbach's alpha based on raw item scores. "),
        tx(lang, "Bas\u0131kl\u0131k normal da\u011f\u0131l\u0131m i\u00e7in 0'a g\u00f6re verilir. \u00c7arp\u0131kl\u0131k ve bas\u0131kl\u0131k standart hatalar\u0131 s\u0131ras\u0131yla ",
                 "Excess kurtosis is zero for a normal distribution. Standard errors for skewness and kurtosis are "),
        fmt_num(desc$skew_se), tx(lang, " ve ", " and "), fmt_num(desc$kurtosis_se),
        tx(lang, "'dir. ", ", respectively. "), "* p < .05, ** p < .01, *** p < .001."))
  }
  m <- t$models
  section("models",tx(lang,"Model \u00f6zeti","Model summary"),
    if(latent) data.frame(Outcome=m$Outcome,N=m$N,"R\u00b2"=fmt_num(m$R2),check.names=FALSE)
    else data.frame(Outcome=m$Outcome,N=m$N,"R\u00b2"=fmt_num(m$R2),"Adj. R\u00b2"=fmt_num(m$AdjR2),F=fmt_num(m$F),df1=m$df1,df2=m$df2,p=fmt_p(m$p),check.names=FALSE))
  if(latent) {
    f <- t$fit
    scaled_note <- if(identical(r$settings$estimator,"MLR")) tx(lang,
      "Ki-kare i\u00e7in Yuan\u2013Bentler d\u00fczeltmesi (Mplus) kullan\u0131l\u0131r. CFI, TLI ve RMSEA (%90 g\u00fcven aral\u0131\u011f\u0131) d\u00fczeltilmi\u015f ki-kareden hesaplan\u0131r.",
      "The chi-square uses the Yuan\u2013Bentler correction (Mplus). CFI, TLI and RMSEA (90% interval) are calculated from the scaled chi-square.")
    else if(isTRUE(f$scaled)) tx(lang,"Ki-kare ortalama ve varyans d\u00fczeltmelidir (scaled-shifted); CFI, TLI ve RMSEA bu d\u00fczeltilmi\u015f istatistikten hesaplan\u0131r. Bunlar Mplus'\u0131n WLSMV/ULSMV i\u00e7in raporlad\u0131\u011f\u0131 de\u011ferlerdir. RMSEA g\u00fcven aral\u0131\u011f\u0131 %90'd\u0131r.","The chi-square is mean-and-variance adjusted (scaled-shifted); CFI, TLI and RMSEA are computed from it. These are the values Mplus reports for WLSMV/ULSMV. The RMSEA interval is 90%.")
                   else tx(lang,"Ki-kare, CFI, TLI, RMSEA (%90 g\u00fcven aral\u0131\u011f\u0131) ve SRMR Mplus tan\u0131mlar\u0131yla hesaplan\u0131r.","Chi-square, CFI, TLI, RMSEA (90% interval) and SRMR follow the Mplus definitions.")
    section("fit",paste0(tx(lang,"Model uyumu","Model fit")," (",r$settings$estimator,")"),data.frame("\u03c7\u00b2"=fmt_num(f$chisq),df=f$df,p=fmt_p(f$pvalue),CFI=fmt_num(f$cfi),TLI=fmt_num(f$tli),
      RMSEA=fmt_num(f$rmsea),`RMSEA 90% CI`=paste0("[",fmt_num(f$rmsea.ci.lower),", ",fmt_num(f$rmsea.ci.upper),"]"),SRMR=fmt_num(f$srmr),check.names=FALSE),
      note=paste(scaled_note,if(length(r$spec$w)) tx(lang,"\u00dcr\u00fcn g\u00f6stergeleri normal da\u011f\u0131lmad\u0131\u011f\u0131ndan etkile\u015fimli modellerde uyum indeksleri temkinli yorumlanmal\u0131d\u0131r.","Product indicators are non-normal; interpret fit indices of interaction models with caution.")))
  } else if (!is.null(t$fit)) {
    f <- t$fit
    title <- tx(lang, "Model uyumu (ML)", "Model fit (ML)")
    if (!is.null(f$status)) {
      note <- if (identical(f$status, "endogenous_interaction")) tx(lang,
        "Model bir arac\u0131n\u0131n d\u00fczenleyiciyle etkile\u015fimini i\u00e7eriyor. Standart kovaryans temelli uyum indeksleri bu model i\u00e7in hesaplanamaz.",
        "The model includes a mediator-by-moderator interaction. Standard covariance-based fit indices are unavailable for this model.")
      else tx(lang,
        "Bu veri ve model i\u00e7in ML uyum indeksleri hesaplanamad\u0131.",
        "ML fit indices could not be computed for these data and model.")
      section("fit", title, NULL, note = note)
    } else {
      rmsea <- fmt_num(f$rmsea)
      if (all(is.finite(c(f$rmsea.ci.lower, f$rmsea.ci.upper)))) {
        rmsea <- paste0(rmsea, " [", fmt_num(f$rmsea.ci.lower), ", ", fmt_num(f$rmsea.ci.upper), "]")
      }
      d <- data.frame("\u03c7\u00b2" = fmt_num(f$chisq), df = fmt_num(f$df, 0), p = fmt_p(f$pvalue),
                      "\u03c7\u00b2/df" = fmt_num(f$chisq_df), CFI = fmt_num(f$cfi), TLI = fmt_num(f$tli),
                      SRMR = fmt_num(f$srmr), RMSEA = rmsea, check.names = FALSE)
      names(d)[c(2L, 4L, 8L)] <- tx(lang, c("sd", "\u03c7\u00b2/sd", "RMSEA [%90 GA]"),
                                  c("df", "\u03c7\u00b2/df", "RMSEA [90% CI]"))
      d[d == ""] <- "\u2014"
      note <- tx(lang,
        "Uyum indeksleri ayn\u0131 tam g\u00f6zlemlerle, en \u00e7ok olabilirlik (ML) y\u00f6ntemiyle hesaplan\u0131r. Denklemlerin art\u0131k kovaryanslar\u0131 s\u0131f\u0131ra sabitlenir.",
        "Fit indices use maximum likelihood (ML) on the same complete cases. Residual covariances between equations are fixed to zero.")
      if (f$df == 0) note <- paste(note, tx(lang,
        "Model doygundur (sd = 0). Genel uyum s\u0131nanamaz.",
        "The model is saturated (df = 0). Global fit cannot be tested."))
      section("fit", title, d, note = note)
    }
  }
  ef <- t$effects
  d <- data.frame(Effect=effect_label(ef$type,ef$path,lang),W=level_label(ef$level,ef$w,lang),Est=fmt_num(ef$Est),BootSE=fmt_num(ef$BootSE),LLCI=fmt_num(ef$LLCI),ULCI=fmt_num(ef$ULCI),stringsAsFactors=FALSE)
  if(all(is.na(ef$level))) d$W <- NULL
  if(any(!is.na(ef$Std))) {
    d$`Std.` <- fmt_num(ef$Std)
    if(any(!is.na(ef$StdLLCI))) d$`Std. CI` <- ifelse(is.na(ef$StdLLCI),"",paste0("[",fmt_num(ef$StdLLCI),", ",fmt_num(ef$StdULCI),"]"))
  }
  names(d)[1] <- tx(lang,"Etki","Effect")
  section("effects",tx(lang,"Toplam, do\u011frudan ve dolayl\u0131 etkiler","Total, direct and indirect effects"),d,sig=excludes_zero(ef$LLCI,ef$ULCI),
    note=paste(tx(lang,"G\u00fcven aral\u0131klar\u0131 bootstrap ile hesaplan\u0131r; s\u0131f\u0131r\u0131 i\u00e7ermeyen aral\u0131klar koyu g\u00f6sterilir.","Confidence intervals are bootstrapped; intervals excluding zero are shown in bold."),
      if(any(!is.na(ef$Std))) tx(lang,"Std.: tam standartla\u015ft\u0131r\u0131lm\u0131\u015f etki.","Std.: completely standardized effect.")))
  if(!is.null(t$index)) section("index",tx(lang,"D\u00fczenlenen arac\u0131l\u0131k indeksi","Index of moderated mediation"),
    data.frame(Path=t$index$path,Index=fmt_num(t$index$Est),BootSE=fmt_num(t$index$BootSE),LLCI=fmt_num(t$index$LLCI),ULCI=fmt_num(t$index$ULCI),stringsAsFactors=FALSE),
    sig=excludes_zero(t$index$LLCI,t$index$ULCI),
    note=tx(lang,"\u0130ndeks, dolayl\u0131 etkinin W'deki bir birimlik art\u0131\u015fla de\u011fi\u015fimidir; g\u00fcven aral\u0131\u011f\u0131 s\u0131f\u0131r\u0131 i\u00e7ermiyorsa arac\u0131l\u0131k W'ye ba\u011fl\u0131d\u0131r.","The index is the change in the indirect effect per unit of W; an interval excluding zero indicates moderated mediation."))
  if("nonlinear_index" %in% r$notes) out$index_note <- list(title=tx(lang,"D\u00fczenlenen arac\u0131l\u0131k indeksi","Index of moderated mediation"),table=NULL,
    note=tx(lang,"Birden fazla yolu d\u00fczenlenen dolayl\u0131 etkiler W'nin do\u011frusal fonksiyonu de\u011fildir; tek bir indeks yerine ko\u015fullu dolayl\u0131 etkileri yorumlay\u0131n.","Indirect effects with more than one moderated path are not linear in W; interpret the conditional indirect effects instead of a single index."))
  if(!is.null(t$slopes)) {
    sl <- t$slopes; stat <- if(latent) "z" else "t"
    d <- data.frame(Path=sl$path,W=level_label(sl$level,sl$w,lang),Est=fmt_num(sl$Est),SE=fmt_num(sl$SE),stat=fmt_num(sl[[stat]]),p=fmt_p(sl$p),LLCI=fmt_num(sl$LLCI),ULCI=fmt_num(sl$ULCI),stringsAsFactors=FALSE)
    names(d)[5] <- stat
    section("slopes",tx(lang,"D\u00fczenlenen yollar\u0131n ko\u015fullu etkileri","Conditional effects of moderated paths"),d,sig=!is.na(sl$p) & sl$p<alpha)
  }
  if(!is.null(t$jn)) {
    jn <- t$jn
    section("jn",tx(lang,"Johnson\u2013Neyman anlaml\u0131l\u0131k b\u00f6lgeleri","Johnson\u2013Neyman regions of significance"),
      data.frame(Path=jn$path,"W \u2265"=fmt_num(jn$W_from),"W \u2264"=fmt_num(jn$W_to),Effect=ifelse(jn$Significant,paste(tx(lang,"Anlaml\u0131","Significant"),paste0("(",jn$Direction,")")),tx(lang,"Anlaml\u0131 de\u011fil","Not significant")),
                 `%`=fmt_num(jn$Percent,1),check.names=FALSE,stringsAsFactors=FALSE),sig=jn$Significant,
      note=tx(lang,"G\u00f6zlenen W aral\u0131\u011f\u0131, etkinin anlaml\u0131l\u0131\u011f\u0131n\u0131n de\u011fi\u015fti\u011fi noktalardan b\u00f6l\u00fcnm\u00fc\u015ft\u00fcr. %: b\u00f6lgedeki g\u00f6zlem oran\u0131.","The observed range of W is split where significance changes. %: share of observations in the region."))
  }
  cf <- t$coefficients; stat <- if(latent) "z" else "t"
  d <- data.frame(Outcome=cf$Outcome,Term=cf$Term,b=fmt_num(cf$b),SE=fmt_num(cf$SE),stat=fmt_num(cf[[stat]]),p=fmt_p(cf$p),LLCI=fmt_num(cf$LLCI),ULCI=fmt_num(cf$ULCI),"\u03b2"=fmt_num(cf$Beta),check.names=FALSE,stringsAsFactors=FALSE)
  names(d)[5] <- stat
  section("coefficients",tx(lang,"Regresyon katsay\u0131lar\u0131","Regression coefficients"),d,sig=!is.na(cf$p) & cf$p<alpha & cf$Term!="(Intercept)")
  if (!is.null(t$xmtest) || "xmtest_unavailable" %in% r$notes) {
    tests <- t$xmtest
    d <- if (!is.null(tests)) data.frame(
      Term = ifelse(is.na(tests$Term), tx(lang, "Ortak test", "Joint test"), tests$Term),
      b = fmt_num(tests$b), SE = fmt_num(tests$SE), F = fmt_num(tests$F),
      df1 = tests$df1, df2 = tests$df2, p = fmt_p(tests$p))
    section("xmtest", tx(lang, "X \u00d7 M etkile\u015fim testi", "X \u00d7 M interaction test"), d,
      note = if (is.null(tests)) tx(lang,
        "Etkile\u015fim eklenen denklem tekil veya art\u0131k serbestlik derecesi yetersiz oldu\u011funda test hesaplanamaz.",
        "The test is unavailable when the interaction model is singular or has too few residual degrees of freedom.")
      else paste0(tx(lang,
        "Model 4 i\u00e7in ek Y denkleminde X \u00d7 M terimleri test edilir. Anlaml\u0131 bir etkile\u015fim, M ile Y aras\u0131ndaki ko\u015fullu ili\u015fkinin X'e g\u00f6re de\u011fi\u015fti\u011fini g\u00f6sterir. M'nin arac\u0131 rol\u00fc ara\u015ft\u0131rma tasar\u0131m\u0131 ve kurama dayan\u0131r. Standart hata y\u00f6ntemi ",
        "An auxiliary Model 4 outcome equation tests the X \u00d7 M terms. A significant interaction indicates that the conditional M\u2013Y association varies with X. The mediator's role depends on the study design and theory. Standard error method is "),
        toupper(r$settings$se), "."),
      sig = !is.na(tests$p) & tests$p < alpha)
  }
  if(latent) {
    l <- t$loadings
    section("loadings",tx(lang,"Fakt\u00f6r y\u00fckleri","Factor loadings"),data.frame(Construct=l$Construct,Indicator=l$Indicator,Loading=fmt_num(l$Loading),SE=fmt_num(l$SE),z=fmt_num(l$z),p=fmt_p(l$p),`Std.`=fmt_num(l$Std),check.names=FALSE,stringsAsFactors=FALSE))
    c <- t$covariances
    if(!is.null(c)) section("covariances",tx(lang,"Kestirilen kovaryanslar","Estimated covariances"),
      data.frame(Path=c$Path,Est=fmt_num(c$Est),SE=fmt_num(c$SE),LLCI=fmt_num(c$LLCI),ULCI=fmt_num(c$ULCI)),
      note=tx(lang,"Y \u00e7iftleri i\u00e7in art\u0131k kovaryans g\u00f6sterilir.","Residual covariance is shown for pairs of outcomes."))
  }
  conf <- format(r$settings$conf,trim=TRUE,decimal.mark=if(identical(lang,"en")) "." else ",")
  map <- c(
    LLCI = tx(lang,paste0("%",conf," Alt S\u0131n\u0131r"),paste0(conf,"% CI Lower")),
    ULCI = tx(lang,paste0("%",conf," \u00dcst S\u0131n\u0131r"),paste0(conf,"% CI Upper")),
    `Std. CI` = tx(lang,paste0("Std. %",conf," GA"),paste0("Std. ",conf,"% CI"))
  )
  if(!identical(lang,"en")) {
    map <- c(map,
      Outcome = "Sonu\u00e7", Term = "Terim", Path = "Yol", Index = "\u0130ndeks", Effect = "Etki",
      Variable = "De\u011fi\u015fken", Mean = "Ort.", SD = "SS", Skewness = "\u00c7arp\u0131kl\u0131k", Kurtosis = "Bas\u0131kl\u0131k",
      Construct = "Yap\u0131", Indicator = "G\u00f6sterge", Loading = "Y\u00fck",
      Est = "B", BootSE = "SE", SE = "SE", N = "N", F = "F",
      p = "p", b = "B", `Std.` = "Std.",
      df1 = "sd1", df2 = "sd2", "Adj. R\u00b2" = "D\u00fcz. R\u00b2",
      "R\u00b2" = "R\u00b2",
      t = "t", z = "z", W = "W", "%" = "%"
    )
  }
  lapply(out, function(sec) {
    if (!is.null(sec$table)) {
      nm <- names(sec$table)
      names(sec$table) <- ifelse(nm %in% names(map), unname(map[nm]), nm)
    }
    sec
  })
}

result_notes <- function(r, lang="tr") {
  s <- r$settings; b <- r$bootstrap
  c(if(identical(r$engine,"latent")) paste0(tx(lang,"Tam Gizil Model (lavaan, ","Full latent SEM (lavaan, "),s$estimator,"): ",tx(lang,"\u00f6l\u00e7\u00fcm ve yap\u0131sal model birlikte kestirildi.","measurement and structural models estimated jointly."),
      if(identical(s$estimator,"MLR")) tx(lang,
        " G\u00f6stergeler s\u00fcrekli kabul edildi. SE, z ve p de\u011ferleri Huber\u2013White d\u00fczeltmesine dayan\u0131r. BootSE ve parametre g\u00fcven aral\u0131klar\u0131 ayn\u0131 nokta kestirimlerinin ML bootstrap'\u0131ndan gelir.",
        " Indicators were treated as continuous. SE, z and p values use the Huber\u2013White correction. BootSE and parameter confidence intervals come from bootstrapping the same ML point estimates.")
      else if(isTRUE(s$estimator %in% c("WLSMV","ULSMV"))) tx(lang," G\u00f6stergeler s\u0131ral\u0131 (ordinal) tan\u0131mland\u0131: polikorik korelasyonlar, delta parametrizasyonu. G\u00fcven aral\u0131klar\u0131 ayn\u0131 nokta kestirimlerinin bootstrap'\u0131ndan gelir."," Indicators were declared ordered: polychoric correlations, delta parameterization. Confidence intervals bootstrap the same point estimates."))
    else paste0(tx(lang,"G\u00f6zlenen de\u011fi\u015fkenlerle yol analizi (OLS). Standart hata: ","Observed-variable path analysis (OLS). Standard errors: "),if(identical(s$se,"hc3")) "HC3" else "OLS","."),
    paste0("N = ",r$n,"; ",tx(lang,"eksik veri nedeniyle \u00e7\u0131kar\u0131lan sat\u0131r: ","rows omitted for missing data: "),r$omitted,"."),
    paste0(tx(lang,"Bootstrap: ","Bootstrap: "),b$requested," ",tx(lang,"\u00f6rneklem","resamples"),", ",if(identical(s$ci,"bc")) tx(lang,"yanl\u0131l\u0131\u011f\u0131 d\u00fczeltilmi\u015f","bias-corrected") else tx(lang,"y\u00fczdelik","percentile"),
           " %",s$conf," ",tx(lang,"g\u00fcven aral\u0131\u011f\u0131; tohum","confidence interval; seed")," ",s$seed,
           if(!is.null(b$redrawn) && b$redrawn>0) paste0("; ",tx(lang,"tekillik veya sabit de\u011fi\u015fken nedeniyle yeniden \u00e7ekilen: ","redrawn due to singularity or a constant variable: "),b$redrawn),
           if(!is.null(b$failed) && b$failed+b$inadmissible>0) paste0("; ",tx(lang,"ba\u015far\u0131s\u0131z: ","failed: "),b$failed,", ",tx(lang,"kabul edilemez: ","inadmissible: "),b$inadmissible),"."),
    if(length(r$spec$w)) {
      if(identical(r$engine,"latent")) tx(lang,"Gizil etkile\u015fim: e\u015fle\u015ftirilmi\u015f, \u00e7ift ortalama merkezlemeli \u00fcr\u00fcn g\u00f6stergeleri. Ko\u015fullu etkiler gizil W'nin ortalamas\u0131 ve \u00b11 standart sapmas\u0131nda verilir.","Latent interaction: matched, double-mean-centered product indicators. Conditional effects are at the mean and \u00b11 SD of latent W.")
      else paste(if(identical(s$probe,"pct")) tx(lang,"Ko\u015fullu etkiler W'nin 16., 50. ve 84. y\u00fczdeliklerinde verilir.","Conditional effects are probed at the 16th, 50th and 84th percentiles of W.") else tx(lang,"Ko\u015fullu etkiler W'nin ortalamas\u0131 ve \u00b11 standart sapmas\u0131nda verilir (ikili W'de iki de\u011ferde).","Conditional effects are probed at the mean and \u00b11 SD of W (both values for a dichotomous W)."),
                 if(isTRUE(s$center)) tx(lang,"Etkile\u015fimdeki de\u011fi\u015fkenler ortalamaya g\u00f6re merkezlendi; W de\u011ferleri merkezlenmi\u015f birimdedir.","Variables forming interactions were mean centered; W values are in centered units."))
    })
}

format_result <- function(r, lang="en") {
  lines <- c(paste("CAfA",tx(lang,"analiz sonu\u00e7lar\u0131","analysis results")),format(r$timestamp),"",result_notes(r,lang))
  for(sec in result_sections(r,lang)) {
    lines <- c(lines,"",toupper(sec$title),if(!is.null(sec$table)) utils::capture.output(print(sec$table,row.names=FALSE)),if(!is.null(sec$note)) sec$note)
  }
  lines
}

print.cafa_result <- function(x, ...) {cat(format_result(x),sep="\n"); invisible(x)}

html_table <- function(df, sig=NULL) {
  left <- vapply(df,function(v) any(grepl("[^0-9.,<\u2212 \\[\\]-]",v)),logical(1))
  cell <- function(tag,value,j) tag(class=if(left[j]) "text" else "num",value)
  shiny::tags$table(class="cafa-table",
    shiny::tags$thead(shiny::tags$tr(lapply(seq_along(df),function(j) cell(shiny::tags$th,names(df)[j],j)))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)),function(i) shiny::tags$tr(class=if(isTRUE(sig[i])) "sig",lapply(seq_along(df),function(j) cell(shiny::tags$td,as.character(df[i,j]),j))))))
}

# Publication-style path diagram: the drawn model annotated with estimates.
result_svg <- function(graph, r=NULL) {
  esc <- function(v) htmltools::htmlEscape(v)
  nodes <- graph$nodes; ids <- vapply(nodes,`[[`,"","id"); var <- stats::setNames(vapply(nodes,`[[`,"","variable"),ids)
  at <- function(id) nodes[[match(id,ids)]]
  # Visual node box is 152x58; use a slightly larger hit box so arrows/labels clear the rect.
  hw <- 82; hh <- 34
  # Straight arrow between box borders; label sits at mid-edge, offset above the line.
  geometry <- function(e) {
    a <- at(e$from); b <- at(e$to)
    dx <- b$px - a$px; dy <- b$py - a$py
    k <- 1 / max(abs(dx) / hw, abs(dy) / hh, 1e-9)
    S <- c(a$px + dx * k, a$py + dy * k)
    E <- c(b$px - dx * k, b$py - dy * k)
    mid <- c((S[1] + E[1]) / 2, (S[2] + E[2]) / 2)
    vx <- E[1] - S[1]; vy <- E[2] - S[2]
    len <- sqrt(vx * vx + vy * vy)
    if (len < 1) {
      lab <- mid + c(0, -14)
    } else {
      # Unit perpendicular pointing generally upward (negative screen y).
      px <- -vy / len; py <- vx / len
      if (py > 0) { px <- -px; py <- -py }
      lab <- mid + c(px, py) * 14
    }
    list(
      d = sprintf("M %.1f %.1f L %.1f %.1f", S[1], S[2], E[1], E[2]),
      mid = mid,
      label = lab)
  }
  text <- function(x, y, label, class, dy = NULL) {
    dy_attr <- if (is.null(dy)) "" else sprintf(' dy="%.1f"', dy)
    sprintf('<text x="%.1f" y="%.1f"%s text-anchor="middle" dominant-baseline="central" class="%s">%s</text>',
            x, y, dy_attr, class, esc(label))
  }
  key <- function(e) paste(var[[e$from]], var[[e$to]], sep = ">")
  paths <- character(); labels <- character()
  for (e in graph$edges) {
    g <- geometry(e)
    paths <- c(paths, sprintf('<path d="%s" class="edge" marker-end="url(#res-arrow)"/>', g$d))
    if (!is.null(r) && !is.na(lab <- r$edge_labels[key(e)])) {
      labels <- c(labels, text(g$label[1], g$label[2], lab, "est"))
    }
  }
  covariances <- if(is.null(r) || identical(r$engine,"latent")) graph$covariances else NULL
  for (e in covariances) {
    g <- geometry(e)
    paths <- c(paths, sprintf('<path d="%s" class="edge" stroke-dasharray="3 4" marker-start="url(#res-arrow)" marker-end="url(#res-arrow)"/>',g$d))
  }
  for (e in graph$moderations) {
    g <- geometry(e); w <- at(e$moderator)
    mx <- (w$px + g$mid[1]) / 2; my <- (w$py + hh + g$mid[2]) / 2
    paths <- c(paths, sprintf('<path d="M %.1f %.1f L %.1f %.1f" class="mod" marker-end="url(#res-mod-arrow)"/>',
                              w$px, w$py + 29, g$mid[1], g$mid[2]))
    if (!is.null(r) && !is.na(lab <- r$mod_labels[key(e)])) {
      # Keep moderation estimates beside the dashed connector, clear of node boxes.
      labels <- c(labels, text(mx + 18, my - 10, lab, "est mod-est"))
    }
  }
  node_parts <- character()
  r2 <- if (is.null(r)) NULL else stats::setNames(r$tables$models$R2, r$tables$models$Outcome)
  for (n in nodes) {
    extra <- if (!is.null(r2) && !is.na(r2[n$variable])) paste0("R\u00b2 = ", sub("^0", "", fmt_num(r2[[n$variable]]))) else NULL
    name <- if (nchar(n$variable) > 18L) paste0(substr(n$variable, 1L, 17L), "\u2026") else n$variable
    node_parts <- c(node_parts, sprintf(
      '<g transform="translate(%.1f,%.1f)" class="node role-%s"><rect x="-76" y="-29" width="152" height="58" rx="10"/>%s%s</g>',
      n$px, n$py, n$role,
      text(0, if (is.null(extra)) 0 else -8, name, "name"),
      if (is.null(extra)) "" else text(0, 12, extra, "r2")))
  }
  # Paint order: edges \u2192 nodes \u2192 estimates (labels stay readable and clear of boxes).
  paste0('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 540" class="result-diagram" role="img">',
    '<style>.edge{fill:none;stroke:#64748b;stroke-width:2}.mod{fill:none;stroke:#8b5cf6;stroke-width:2;stroke-dasharray:6 4}',
    '.node rect{fill:#fff;stroke:#94a3b8;stroke-width:1.5}.role-M rect{fill:#eff6ff;stroke:#93c5fd}.role-W rect{fill:#faf5ff;stroke:#c4b5fd}.role-C rect{fill:#f8fafc;stroke-dasharray:4 3}',
    'text{font-family:Arial,sans-serif}.name{font-size:13px;font-weight:600;fill:#1e293b}.r2{font-size:10.5px;fill:#64748b}',
    '.est{font-size:12.5px;font-weight:700;fill:#0f172a;paint-order:stroke;stroke:#fff;stroke-width:6px;stroke-linejoin:round}.mod-est{fill:#6d28d9}</style>',
    '<defs><marker id="res-arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M 0 0 L 10 5 L 0 10 z" fill="#64748b"/></marker>',
    '<marker id="res-mod-arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto"><path d="M 0 0 L 10 5 L 0 10 z" fill="#8b5cf6"/></marker></defs>',
    '<rect width="900" height="540" fill="#fff"/>',
    paste(c(paths, node_parts, labels), collapse = ""),
    '</svg>')
}

# Conditional effect of a moderated path across W with its confidence band.
plot_moderation <- function(m, label, conf=95, lang="tr") {
  w <- seq(m$range[1],m$range[2],length.out=200L); est <- m$b+m$q*w; half <- m$crit*conditional_se(w,m$vbb,m$vbq,m$vqq)
  old <- graphics::par(mar=c(4.2,4.4,2.6,1),family="sans"); on.exit(graphics::par(old))
  graphics::plot(w,est,type="n",ylim=range(est-half,est+half,0),xlab=m$w,ylab=paste(tx(lang,"Ko\u015fullu etki:","Conditional effect:"),label),
                 main=paste0(label," | ",m$w,"  (%",conf," ",tx(lang,"g\u00fcven band\u0131","confidence band"),")"),cex.main=1,font.main=1,las=1,bty="l")
  graphics::polygon(c(w,rev(w)),c(est-half,rev(est+half)),col="#dbeafe",border=NA)
  graphics::abline(h=0,lty=2,col="#64748b"); graphics::lines(w,est,lwd=2.5,col="#2563eb")
  graphics::points(m$probes,m$b+m$q*m$probes,pch=21,bg="#ffffff",col="#2563eb",lwd=2,cex=1.3)
}

# Word report: the same sections as the results page, as editable tables.
result_docx <- function(r, file, lang="tr", image=NULL) {
  for(package in c("officer","flextable")) if(!requireNamespace(package,quietly=TRUE)) stop("Word raporu i\u00e7in officer ve flextable paketleri gerekli: scripts/setup.R dosyas\u0131n\u0131 \u00e7al\u0131\u015ft\u0131r\u0131n.",call.=FALSE)
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc,paste("CAfA",tx(lang,"analiz sonu\u00e7lar\u0131","analysis results")),style="heading 1")
  for(note in c(format(r$timestamp),result_notes(r,lang))) doc <- officer::body_add_par(doc,note,style="Normal")
  summary <- tryCatch(generate_summary_findings(r, lang), error = function(e) NULL)
  if (!is.null(summary)) {
    doc <- officer::body_add_par(doc, tx(lang, "\u00d6zet bulgular", "Summary findings"), style = "heading 2")
    doc <- officer::body_add_par(doc, tx(lang, "Bilimsel \u00f6zet", "Scientific summary"), style = "heading 3")
    for (p in summary$scientific) doc <- officer::body_add_par(doc, p, style = "Normal")
    doc <- officer::body_add_par(doc, tx(lang, "Sade \u00f6zet", "Plain-language summary"), style = "heading 3")
    for (p in summary$plain) doc <- officer::body_add_par(doc, p, style = "Normal")
  }
  if(!is.null(image) && file.exists(image)) {
    doc <- officer::body_add_par(doc,tx(lang,"Yol diyagram\u0131","Path diagram"),style="heading 2")
    doc <- officer::body_add_img(doc,src=image,width=6.5,height=3.9)
    doc <- officer::body_add_par(doc,tx(lang,"Standartla\u015ft\u0131r\u0131lmam\u0131\u015f katsay\u0131lar. * p < .05, ** p < .01, *** p < .001","Unstandardized coefficients. * p < .05, ** p < .01, *** p < .001"),style="Normal")
  }
  sections <- result_sections(r,lang)
  for(id in names(sections)) {
    sec <- sections[[id]]
    doc <- officer::body_add_par(doc,sec$title,style="heading 2")
    if(!is.null(sec$table)) {
      left <- vapply(sec$table,function(v) any(grepl("[^0-9.,<\u2212 \\[\\]-]",v)),logical(1))
      if (id == "descriptives") left <- seq_along(left) == 1L
      ft <- flextable::flextable(sec$table)
      ft <- flextable::theme_booktabs(ft); ft <- flextable::fontsize(ft,size=9,part="all"); ft <- flextable::font(ft,fontname="Times New Roman",part="all")
      ft <- flextable::align(ft,j=which(left),align="left",part="all"); ft <- flextable::align(ft,j=which(!left),align="right",part="all")
      if(any(sec$sig, na.rm = TRUE)) ft <- flextable::bold(ft,i=which(sec$sig),part="body")
      ft <- flextable::set_table_properties(flextable::autofit(ft),layout="autofit",width=1)
      doc <- flextable::body_add_flextable(doc,ft,align="left")
    }
    if(!is.null(sec$note)) doc <- officer::body_add_par(doc,sec$note,style="Normal")
  }
  print(doc,target=file)
  invisible(file)
}
