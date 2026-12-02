# UI helpers only \u2014 never change estimation.

help_text <- function(id, lang = "tr") {
  texts <- list(
    engine = c(tr = "Toplam puan / \u00f6l\u00e7ek skoru kullan\u0131yorsan\u0131z G\u00f6zlenen yol analizini se\u00e7in. Her yap\u0131 i\u00e7in birden \u00e7ok madde g\u00f6stergesiyle \u00f6l\u00e7\u00fcm modeli kuracaksan\u0131z Gizil SEM'i se\u00e7in.",
               en = "Choose Observed path analysis for total/scale scores. Choose Latent SEM only when each construct has multiple item indicators in a measurement model."),
    roles = c(tr = "Ba\u011f\u0131ms\u0131z (X): odak yorday\u0131c\u0131. Arac\u0131 (M): X ile Y aras\u0131nda. Ba\u011f\u0131ml\u0131 (Y): sonu\u00e7. D\u00fczenleyici (W): bir yolu ko\u015fullar. Kovaryat (C): t\u00fcm denklemlere eklenir; odak etki de\u011fildir.",
              en = "Independent (X): focal predictor. Mediator (M): between X and Y. Dependent (Y): outcome. Moderator (W): conditions a path. Covariate (C): enters every equation; not a focal effect."),
    multi = c(tr = "Birden fazla X veya Y ekleyebilirsiniz (en fazla 5). Her X\u2013Y \u00e7ifti i\u00e7in do\u011frudan, dolayl\u0131 ve toplam etkiler ayr\u0131 raporlan\u0131r.",
              en = "You may add multiple X or Y variables (up to 5). Direct, indirect and total effects are reported separately for each X\u2013Y pair."),
    boot = c(tr = "\u00c7o\u011fu \u00e7al\u0131\u015fma i\u00e7in 5000 bootstrap ve %95 g\u00fcven yeterlidir. De\u011fi\u015ftirmeden \u00f6nce gerek\u00e7enizi bilin.",
             en = "For most studies, 5000 bootstrap samples and 95% confidence are enough. Change them only with a reason."),
    se = c(tr = "OLS varsay\u0131lan\u0131d\u0131r. Art\u0131k varyans\u0131 de\u011fi\u015fken g\u00f6r\u00fcn\u00fcyorsa (BP LM) HC3 deneyin.",
           en = "OLS is the default. If residual variance looks non-constant (BP LM), try HC3."),
    import = c(tr = "Ay\u0131r\u0131c\u0131, ondal\u0131k veya kodlamay\u0131 de\u011fi\u015ftirdikten sonra \u0130\u00e7e aktarmay\u0131 uygula demeden analize ge\u00e7meyin.",
               en = "After changing delimiter, decimal or encoding, apply re-import before analysing."),
    export = c(tr = "Tez/makale i\u00e7in Word raporu ve SVG diyagram\u0131 \u00f6nerilir (SVG daha g\u00fcvenilirdir). R beti\u011fi, mevcut analizi birebir yinelemenizi sa\u011flar.",
               en = "For a thesis/paper, prefer the Word report and SVG diagram (SVG is more reliable). The R script lets you reproduce the current analysis exactly.")
  )
  entry <- texts[[id]]
  if (is.null(entry)) return("")
  if (identical(lang, "en")) entry[["en"]] else entry[["tr"]]
}

help_details <- function(id, lang = "tr") {
  shiny::tags$details(class = "cafa-help",
    shiny::tags$summary("?", `aria-label` = if (identical(lang, "en")) "Help" else "Yard\u0131m"),
    shiny::p(class = "cafa-hint", help_text(id, lang)))
}

# UX-only empty / loading shells \u2014 no estimation side effects.
empty_state_card <- function(title, subtitle, icon = c("chart", "doc", "check"),
                             page = NULL, cta_label = NULL, lang = "tr") {
  icon <- match.arg(icon)
  cta <- NULL
  if (!is.null(page) && !is.null(cta_label)) {
    cta <- shiny::tags$button(
      type = "button", class = "btn btn-primary empty-state-btn",
      `data-page` = page, cta_label)
  }
  shiny::div(class = "empty-state-card", role = "status",
    shiny::div(class = paste("empty-state-mark", paste0("empty-icon-", icon)), `aria-hidden` = "true"),
    shiny::h3(class = "empty-state-title", title),
    shiny::p(class = "empty-state-sub", subtitle),
    if (!is.null(cta)) shiny::div(class = "empty-state-cta", cta))
}

busy_overlay_ui <- function(message_tr = "Yeni sonu\u00e7lar hesaplan\u0131yor\u2026",
                            message_en = "Computing new results\u2026") {
  shiny::div(class = "cafa-busy-overlay", `aria-hidden` = "true",
    shiny::div(class = "cafa-busy-card",
      shiny::span(class = "spinner-border text-primary", role = "status"),
      shiny::span(class = "cafa-busy-text",
        `data-i18n-tr` = message_tr, `data-i18n-en` = message_en, message_tr)),
    shiny::div(class = "cafa-busy-skeleton",
      shiny::div(class = "skel-line skel-lg"),
      shiny::div(class = "skel-line"),
      shiny::div(class = "skel-line skel-mid"),
      shiny::div(class = "skel-block")))
}

output_shell <- function(..., id = NULL) {
  shiny::div(id = id, class = "cafa-output-shell", busy_overlay_ui(), ...)
}

error_guidance <- function(message, lang = "tr") {
  rules <- list(
    list(pattern = "en az \u00fc\u00e7|at least three",
         tip = c(tr = "Gizil SEM i\u00e7in fakt\u00f6r ba\u015f\u0131na en az \u00fc\u00e7 farkl\u0131 madde girin. Toplam puanlar i\u00e7in g\u00f6zlenen yol analizini kullan\u0131n.",
                 en = "Enter at least three distinct indicators per latent factor. Use observed path analysis for total scores.")),
    list(pattern = "yinelenemez|cannot be repeated|benzersiz|Her sat\u0131r",
         tip = c(tr = "\u00d6l\u00e7\u00fcm sat\u0131rlar\u0131n\u0131 `Yap\u0131 =~ g1 + g2` bi\u00e7iminde yaz\u0131n; her yap\u0131 ad\u0131 bir kez ge\u00e7meli.",
                 en = "Write measurement lines as `Construct =~ i1 + i2`; each construct name may appear once.")),
    list(pattern = "1\u20135 X|1-5 X|Tam bir X|Exactly one X|en fazla bir W",
         tip = c(tr = "Tuvalde 1\u20135 X, 1\u20135 Y ve en fazla bir W olmal\u0131. Fazla W'yi kald\u0131r\u0131n veya rol\u00fc d\u00fczeltin.",
                 en = "Use 1\u20135 X, 1\u20135 Y and at most one W. Remove extra W nodes or fix roles.")),
    list(pattern = "Her X'ten|from each X|Her Y'ye|to each Y|en az bir yol|X'ten Y'ye",
         tip = c(tr = "Her X'ten en az bir Y'ye ve her Y'ye en az bir X'ten yol \u00e7izin.",
                 en = "Draw at least one path from each X to a Y, and to each Y from an X.")),
    list(pattern = "D\u00f6ng\u00fcl\u00fc|cyclic|cycle",
         tip = c(tr = "D\u00f6ng\u00fcl\u00fc yollar\u0131 kald\u0131r\u0131n; CAfA yaln\u0131zca d\u00f6ng\u00fcs\u00fcz modelleri analiz eder.",
                 en = "Remove cyclic paths; CAfA analyses acyclic models only.")),
    list(pattern = "W'yi d\u00fczenledi\u011fi|W, var olan|moderator|d\u00fczenleyici",
         tip = c(tr = "W eklediyseniz W \u21e2 Yolu d\u00fczenle ile bir oka ba\u011flay\u0131n; ba\u011flamayacaksan\u0131z W'yi tuvalden silin.",
                 en = "If you added W, link it to a path with W \u21e2 Moderate path; otherwise remove W from the canvas.")),
    list(pattern = "\u00d6nce veri|load data|veri y\u00fckleyin",
         tip = c(tr = "Veri y\u00f6netimi sayfas\u0131ndan dosya y\u00fckleyin veya \u00d6rnek veriyle ba\u015fla demeyi deneyin.",
                 en = "Load a file on the Data page or start with the example dataset.")),
    list(pattern = "say\u0131sal|numeric|Sabit de\u011fi\u015fken|complete.?case|eksik|missing|\\bNA\\b|tam g\u00f6zlem|omitted",
         tip = c(tr = "Modele yaln\u0131zca say\u0131sal s\u00fctunlar girer. Eksik g\u00f6zlemleri azalt\u0131n veya ilgili de\u011fi\u015fkenleri kontrol edin.",
                 en = "Only numeric columns enter the model. Reduce missingness or check the relevant variables.")),
    list(pattern = "negatif varyans|negative variance|variance.*negative|theta.*negative|psi.*negative|kabul edilemeyen|inadmissible|non.?positive.?definite|not positive definite|Heywood",
         tip = c(tr = "Negatif varyans / kabul edilemeyen \u00e7\u00f6z\u00fcm: g\u00f6stergeleri, \u00f6rneklem b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fc ve \u00f6l\u00e7\u00fcm modelini inceleyin.",
                 en = "Negative variance / inadmissible solution: check the indicators, sample size, and measurement model.")),
    list(pattern = "kald\u0131ra\u00e7.*HC3|leverage.*HC3",
         tip = c(tr = "Tan\u0131lamada y\u00fcksek kald\u0131ra\u00e7l\u0131 g\u00f6zlemleri ve yorday\u0131c\u0131lar\u0131n da\u011f\u0131l\u0131m\u0131n\u0131 inceleyin. Klasik OLS standart hatalar\u0131n\u0131n uygunlu\u011funu ayr\u0131ca de\u011ferlendirin.",
                 en = "Inspect high-leverage observations and predictor distributions. Assess whether classical OLS standard errors are appropriate.")),
    list(pattern = "tekil|singular|yak\u0131nsamad\u0131|did not converge|convergence|identification|underidentified|df\\s*<\\s*0",
         tip = c(tr = "Model yak\u0131nsamad\u0131 veya tan\u0131mlanamad\u0131. Yollar\u0131/g\u00f6stergeleri azalt\u0131n, N'yi kontrol edin; gizilde \u00f6l\u00e7\u00fcm s\u00f6zdizimini g\u00f6zden ge\u00e7irin.",
                 en = "The model did not converge or is under-identified. Reduce paths/indicators, check N; for latent models review the measurement syntax.")),
    list(pattern = "\u00f6l\u00e7\u00fcm modeli|measurement|g\u00f6stergeler veya de\u011fi\u015fkenler veride yok|payla\u015f\u0131lamaz",
         tip = c(tr = "Gizil SEM'de X/M/Y/W i\u00e7in \u00f6l\u00e7\u00fcm sat\u0131r\u0131 yaz\u0131n; g\u00f6sterge adlar\u0131 verideki s\u00fctunlarla birebir e\u015fle\u015fmeli ve payla\u015f\u0131lmamal\u0131.",
                 en = "In latent SEM define measurement lines for X/M/Y/W; indicator names must match data columns and cannot be shared.")),
    list(pattern = "Gizil modellerin|latent.*OLS|OLS tan\u0131lar\u0131",
         tip = c(tr = "OLS tan\u0131lar\u0131 yaln\u0131zca g\u00f6zlenen modeller i\u00e7indir. Gizil SEM sonu\u00e7lar\u0131nda uyum ve y\u00fcklere bak\u0131n.",
                 en = "OLS diagnostics are for observed models only. In latent SEM inspect fit and loadings in Results.")),
    list(pattern = "i\u00e7e aktar|re-import|Dosya se\u00e7",
         tip = c(tr = "Ay\u0131r\u0131c\u0131/ondal\u0131k ayar\u0131n\u0131 kontrol edip \u0130\u00e7e aktarmay\u0131 uygula d\u00fc\u011fmesine bas\u0131n.",
                 en = "Check delimiter/decimal settings and press Apply re-import.")),
    list(pattern = "Diyagram g\u00f6r\u00fcnt\u00fcs\u00fc|diagram image|PNG",
         tip = c(tr = "Birka\u00e7 saniye bekleyip yeniden deneyin veya SVG indirin (her zaman haz\u0131rd\u0131r).",
                 en = "Wait a few seconds and retry, or download SVG (always ready).")),
    list(pattern = "SEM bootstrap",
         tip = c(tr = "\u00d6l\u00e7\u00fcm modelini ve veriyi kontrol edin. Paralel bootstrap ba\u015far\u0131s\u0131zsa \u00e7ekirdek say\u0131s\u0131n\u0131 1 se\u00e7ip yeniden deneyin.",
                 en = "Check the measurement model and data. If parallel bootstrapping failed, set the core count to 1 and try again.")),
    list(pattern = "lavaan|sem\\(|optimizer|EQS|GLS|WLS",
         tip = c(tr = "SEM kestirimi ba\u015far\u0131s\u0131z. \u00d6l\u00e7\u00fcm modelini, eksik veriyi ve \u00f6rneklem b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fc kontrol edin; gerekirse g\u00f6zlenen yol analizine d\u00f6n\u00fcn.",
                 en = "SEM estimation failed. Check the measurement model, missing data and sample size; or switch to observed path analysis."))
  )
  for (rule in rules) {
    if (grepl(rule$pattern, message, ignore.case = TRUE, perl = TRUE)) {
      tip <- if (identical(lang, "en")) rule$tip[["en"]] else rule$tip[["tr"]]
      return(tip)
    }
  }
  if (identical(lang, "en")) "Check the model canvas, variable roles and data, then try again."
  else "Tuvaldeki roller, yollar ve veriyi kontrol edip yeniden deneyin."
}

# Translate raw lavaan / engine failures into stable Turkish stop messages (UX only).
format_sem_error <- function(e) {
  raw <- if (inherits(e, "condition")) conditionMessage(e) else as.character(e)
  raw <- paste(raw, collapse = " ")
  if (grepl("negative|Heywood|inadmissible|not positive definite|non-positive-definite|theta|psi", raw, ignore.case = TRUE)) {
    return("SEM kabul edilemeyen \u00e7\u00f6z\u00fcm \u00fcretti (negatif varyans / kovaryans). \u00d6l\u00e7\u00fcm modelini, g\u00f6stergeleri ve \u00f6rneklem b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fc inceleyin.")
  }
  if (grepl("conver|max.*iter|optim", raw, ignore.case = TRUE)) {
    return("SEM yak\u0131nsamad\u0131; \u00f6l\u00e7\u00fcm modelini ve veriyi inceleyin.")
  }
  if (grepl("identif|degrees of freedom|df", raw, ignore.case = TRUE)) {
    return("Model tan\u0131mlanam\u0131yor (identification). G\u00f6sterge veya yol say\u0131s\u0131n\u0131 g\u00f6zden ge\u00e7irin; \u00f6rneklemi kontrol edin.")
  }
  if (grepl("missing|NA|incomplete", raw, ignore.case = TRUE)) {
    return("Eksik veya ge\u00e7ersiz veri nedeniyle SEM \u00e7al\u0131\u015ft\u0131r\u0131lamad\u0131. Say\u0131sal s\u00fctunlar\u0131 ve eksik g\u00f6zlemleri kontrol edin.")
  }
  if (grepl("singular|system is exactly singular|Lapack", raw, ignore.case = TRUE)) {
    return("Tekil matris: de\u011fi\u015fkenler do\u011frusal ba\u011f\u0131ml\u0131 veya \u00f6rneklem yetersiz olabilir. De\u011fi\u015fkenleri sadele\u015ftirin.")
  }
  paste0("SEM kestirimi ba\u015far\u0131s\u0131z: ", raw)
}

validation_alert <- function(message, tip = NULL, level = c("error", "warning", "success")) {
  level <- match.arg(level)
  cls <- switch(level, error = "cafa-notice cafa-warning cafa-alert-error",
                warning = "cafa-notice cafa-warning",
                success = "cafa-notice cafa-success")
  shiny::div(class = cls, role = if (identical(level, "error")) "alert" else "status",
    shiny::tags$strong(if (identical(level, "error")) "Model uyar\u0131s\u0131" else if (identical(level, "warning")) "Dikkat" else "Haz\u0131r"),
    shiny::tags$p(message),
    if (!is.null(tip) && nzchar(tip)) shiny::tags$p(class = "cafa-alert-tip", tip))
}

plan_summary_lines <- function(spec, lang = "tr") {
  if (is.null(spec)) return(character())
  kind <- switch(spec$kind,
    mediation = tx(lang, "arac\u0131l\u0131k", "mediation"),
    moderation = tx(lang, "d\u00fczenleyicilik", "moderation"),
    conditional = tx(lang, "ko\u015fullu arac\u0131l\u0131k", "conditional mediation"),
    regression = tx(lang, "do\u011frudan regresyon", "direct regression"),
    tx(lang, "model", "model"))
  xs <- paste(spec$x, collapse = ", ")
  ys <- paste(spec$y, collapse = ", ")
  lines <- c(
    paste0(tx(lang, "Bu \u00e7izim \u015funu test eder: ", "This drawing tests: "), kind, "."),
    paste0(tx(lang, "Ba\u011f\u0131ms\u0131z (X): ", "Independent (X): "), xs, "."),
    paste0(tx(lang, "Ba\u011f\u0131ml\u0131 (Y): ", "Dependent (Y): "), ys, ".")
  )
  if (length(spec$m)) lines <- c(lines, paste0(tx(lang, "Arac\u0131 (M): ", "Mediator (M): "), paste(spec$m, collapse = ", "), "."))
  if (length(spec$w)) lines <- c(lines, paste0(tx(lang, "D\u00fczenleyici (W): ", "Moderator (W): "), spec$w, "."))
  if (length(spec$cov)) lines <- c(lines, paste0(tx(lang, "Kovaryatlar t\u00fcm denklemlere eklenir: ", "Covariates enter every equation: "), paste(spec$cov, collapse = ", "), "."))
  n_direct <- sum(lengths(spec$paths) == 1L)
  n_indirect <- sum(lengths(spec$paths) > 1L)
  lines <- c(lines, paste0(tx(lang, "Ayr\u0131 raporlanacak yol say\u0131s\u0131: ", "Paths to be reported separately: "),
                           n_direct, " ", tx(lang, "do\u011frudan", "direct"), ", ",
                           n_indirect, " ", tx(lang, "dolayl\u0131", "indirect"), "."))
  if (length(spec$x) > 1L || length(spec$y) > 1L) {
    lines <- c(lines, tx(lang,
      "Birden fazla X veya Y oldu\u011fu i\u00e7in her X\u2013Y \u00e7iftinin etkileri ayr\u0131 listelenir.",
      "With multiple X or Y, effects are listed separately for each X\u2013Y pair."))
  }
  lines <- c(lines, tx(lang,
    "Analizin kayna\u011f\u0131 her zaman tuvaldir; \u015fablon yaln\u0131zca ba\u015flang\u0131\u00e7t\u0131r.",
    "The canvas is always the analysis source; templates are only a starting point."))
  lines
}

sample_size_notice <- function(n, omitted, lang = "tr") {
  if (is.null(n)) return(NULL)
  if (n < 100) {
    return(tx(lang,
      paste0("N = ", n, " (eksik nedeniyle \u00e7\u0131kan: ", omitted, "). K\u00fc\u00e7\u00fck \u00f6rneklemde bootstrap aral\u0131klar\u0131 geni\u015f olabilir; bulgular\u0131 temkinli yorumlay\u0131n."),
      paste0("N = ", n, " (omitted for missing: ", omitted, "). With small samples bootstrap intervals can be wide; interpret cautiously.")))
  }
  if (n < 200) {
    return(tx(lang,
      paste0("N = ", n, ". Orta \u00f6l\u00e7ekli \u00f6rneklem; karma\u015f\u0131k modellerde g\u00fc\u00e7 s\u0131n\u0131rl\u0131 olabilir."),
      paste0("N = ", n, ". Moderate sample size; power may be limited in complex models.")))
  }
  NULL
}

# Phase 3: What / Why / What-next interpretation cards + checklist shell.
diag_interpret_ui <- function(lang = "tr") {
  field <- function(label, text) {
    shiny::div(class = "interpret-field",
      shiny::div(class = "interpret-field-label", label),
      shiny::p(text))
  }
  card <- function(tone, title, kicker, what, why, next_step, action = NULL) {
    shiny::div(class = paste("interpret-card", tone),
      shiny::div(class = "interpret-card-head",
        shiny::span(class = "interpret-kicker", kicker),
        shiny::h4(title)),
      field(tx(lang, "Ne inceleniyor?", "What is checked?"), what),
      field(tx(lang, "Neden \u00f6nemli?", "Why it matters"), why),
      field(tx(lang, "Sorun varsa ne yapmal\u0131?", "If it fails, what next?"), next_step),
      action)
  }
  shiny::tagList(
    shiny::p(class = "interpret-intro",
      tx(lang,
        "Tek bir anlaml\u0131 test analizi bozmaz. A\u015fa\u011f\u0131da her varsay\u0131m i\u00e7in neye bakaca\u011f\u0131n\u0131z, neden \u00f6nemli oldu\u011fu ve ne yapabilece\u011finiz \u00f6zetlenir.",
        "One significant test does not break an analysis. Below: what to look at, why it matters, and what you can do.")),
    shiny::div(class = "interpret-grid",
      card("tone-normal",
        tx(lang, "Normallik", "Normality"),
        "Shapiro_p \u00b7 Q\u2013Q",
        tx(lang,
          "Hata paylar\u0131n\u0131n (art\u0131klar\u0131n) yakla\u015f\u0131k normal da\u011f\u0131l\u0131p da\u011f\u0131lmad\u0131\u011f\u0131.",
          "Whether residuals are roughly normally distributed."),
        tx(lang,
          "A\u015f\u0131r\u0131 sapma, g\u00fcven aral\u0131klar\u0131n\u0131 ve p-de\u011ferlerini yan\u0131lt\u0131c\u0131 k\u0131labilir\u2014\u00f6zellikle k\u00fc\u00e7\u00fck \u00f6rneklemde.",
          "Severe departure can distort intervals and p-values\u2014especially in small samples."),
        tx(lang,
          "Q\u2013Q grafi\u011fine bak\u0131n. Orta sapmalar \u00e7o\u011fu yol modelinde kritik olmayabilir; a\u015f\u0131r\u0131 u\u00e7lar varsa etkili g\u00f6zlemleri inceleyin. Dolayl\u0131 etkinin kendisinin normal da\u011f\u0131lmas\u0131 gerekmez (bootstrap kullan\u0131l\u0131r).",
          "Check the Q\u2013Q plot. Mild departures are often tolerable in path models; inspect influential points if tails are extreme. Indirect effects need not be normal (bootstrap is used).")),
      card("tone-var",
        tx(lang, "De\u011fi\u015fen varyans", "Heteroscedasticity"),
        "BP_LM_p \u00b7 Residuals / Scale\u2013Location",
        tx(lang,
          "Hata paylar\u0131n\u0131n b\u00fcy\u00fckl\u00fc\u011f\u00fcn\u00fcn tahmin edilen de\u011ferlere g\u00f6re yakla\u015f\u0131k sabit kal\u0131p kalmad\u0131\u011f\u0131.",
          "Whether residual spread stays roughly constant across fitted values."),
        tx(lang,
          "\u0130hlalde standart hatalar ve p-de\u011ferleri yan\u0131lt\u0131c\u0131 olabilir; asl\u0131nda yokken anlaml\u0131 etki bulmu\u015f (veya tersi) gibi g\u00f6r\u00fcnebilirsiniz.",
          "If violated, standard errors and p-values can mislead\u2014you may think an effect is significant when it is not (or the reverse)."),
        tx(lang,
          "BP LM p < .05 ise Ayarlar\u2019da HC3 standart hatalar\u0131n\u0131 deneyin. Grafikte huni veya kavis aray\u0131n.",
          "If BP LM p < .05, try HC3 standard errors in Settings. Look for funnel or curved patterns in the plots."),
        shiny::div(class = "interpret-action",
          shiny::actionButton("goto_hc3",
            tx(lang, "BP anlaml\u0131ysa: HC3 ayar\u0131na git", "If BP is significant: go to HC3 settings"),
            class = "btn-default btn-sm"))),
      card("tone-vif",
        tx(lang, "\u00c7oklu ba\u011flant\u0131", "Multicollinearity"),
        "Maks_VIF",
        tx(lang,
          "Yorday\u0131c\u0131 de\u011fi\u015fkenlerin birbirine a\u015f\u0131r\u0131 benzeyip benzemedi\u011fi.",
          "Whether predictors overlap too strongly with each other."),
        tx(lang,
          "Y\u00fcksek VIF, katsay\u0131lar\u0131n karars\u0131z ve yorumunun g\u00fc\u00e7 olmas\u0131na yol a\u00e7abilir; hangi de\u011fi\u015fkenin etki etti\u011fi belirsizle\u015fir.",
          "High VIF makes coefficients unstable and hard to interpret\u2014it becomes unclear which predictor is doing the work."),
        tx(lang,
          "Maks_VIF \u2248 5\u201310 \u00fcst\u00fcnde dikkat edin. Gereksiz yinelenen \u00f6l\u00e7\u00fcmleri \u00e7\u0131kar\u0131n veya birle\u015ftirin. Etkile\u015fimli modellerde VIF merkezlemeye duyarl\u0131d\u0131r.",
          "Watch Max_VIF above about 5\u201310. Drop or combine redundant measures. With interactions, VIF depends on centering."))),
    shiny::div(class = "user-checklist",
      shiny::div(class = "user-checklist-head",
        shiny::span(class = "user-checklist-icon", "\u2713", `aria-hidden` = "true"),
        shiny::div(
          shiny::h4(tx(lang, "Kullan\u0131c\u0131 Onay Listesi", "User checklist")),
          shiny::p(tx(lang,
            "Bu ko\u015fullar otomatik test edilemez; \u00e7al\u0131\u015fma tasar\u0131m\u0131n\u0131za g\u00f6re i\u015faretleyin.",
            "These conditions cannot be tested automatically; mark them from your study design.")))),
      shiny::div(class = "user-checklist-items",
        shiny::checkboxInput("independence",
          tx(lang,
            "G\u00f6zlemlerin ba\u011f\u0131ms\u0131zl\u0131\u011f\u0131n\u0131 tasar\u0131mla de\u011ferlendirdim.",
            "I assessed independence of observations using the study design.")),
        shiny::checkboxInput("causal",
          tx(lang,
            "Zamansal s\u0131ralama, \u00f6l\u00e7\u00fcm g\u00fcvenilirli\u011fi ve kar\u0131\u015ft\u0131r\u0131c\u0131lar\u0131 de\u011ferlendirdim.",
            "I assessed temporal order, measurement reliability, and confounders."))),
      shiny::p(class = "user-checklist-note",
        tx(lang,
          "Arac\u0131l\u0131k tek ba\u015f\u0131na nedensellik kan\u0131t\u0131 de\u011fildir. Bu aray\u00fcz k\u00fcmelenmi\u015f/tekrarl\u0131 veriler i\u00e7in yap\u0131land\u0131r\u0131lmam\u0131\u015ft\u0131r.",
          "Mediation alone does not establish causality. This interface is not configured for clustered or repeated data."))))
}

# Collapsible "how to read" guide above diagnostic plots (UI only).
diag_plot_guide_ui <- function(lang = "tr") {
  item <- function(title, body) {
    shiny::div(class = "plot-guide-item",
      shiny::div(class = "plot-guide-title", title),
      shiny::p(body))
  }
  shiny::tags$details(class = "plot-guide", open = "open",
    shiny::tags$summary(
      shiny::span(class = "plot-guide-badge", "?", `aria-hidden` = "true"),
      shiny::span(tx(lang,
        "Nas\u0131l Okunur? (Grafik Yorumlama Rehberi)",
        "How to read (chart guide)"))),
    shiny::div(class = "plot-guide-body",
      shiny::p(class = "plot-guide-lead",
        tx(lang,
          "A\u015fa\u011f\u0131daki d\u00f6rt grafik ayn\u0131 denklemin farkl\u0131 a\u00e7\u0131lardan kontrol\u00fcd\u00fcr. M\u00fckemmel grafik nadirdir; belirgin bi\u00e7imleri aray\u0131n.",
          "The four plots check the same equation from different angles. Perfect plots are rare; look for clear patterns.")),
      shiny::div(class = "plot-guide-grid",
        item(
          tx(lang, "1 \u00b7 Residuals vs Fitted", "1 \u00b7 Residuals vs Fitted"),
          tx(lang,
            "Do\u011frusall\u0131k ve varyans: Noktalar\u0131n k\u0131rm\u0131z\u0131 yatay \u00e7izgi etraf\u0131nda rastgele da\u011f\u0131lmas\u0131n\u0131 bekleriz. Noktalar belirgin bir kavis veya huni \u015fekli \u00e7izmemelidir.",
            "Linearity and variance: Points should scatter randomly around the red horizontal line\u2014no clear curve or funnel shape.")),
        item(
          tx(lang, "2 \u00b7 Q\u2013Q (Normallik)", "2 \u00b7 Q\u2013Q (Normality)"),
          tx(lang,
            "Siyah noktalar\u0131n kesikli \u00e7apraz \u00e7izgiye olabildi\u011fince yak\u0131n ve hizal\u0131 olmas\u0131, hata paylar\u0131n\u0131n \u2018normal\u2019 da\u011f\u0131ld\u0131\u011f\u0131n\u0131 g\u00f6sterir.",
            "The closer the black points stay to the dashed diagonal, the more normal the residuals look.")),
        item(
          tx(lang, "3 \u00b7 Scale\u2013Location", "3 \u00b7 Scale\u2013Location"),
          tx(lang,
            "Varyans\u0131n kararl\u0131l\u0131\u011f\u0131: Noktalar\u0131n k\u0131rm\u0131z\u0131 \u00e7izgi boyunca yatay ve rastgele kalmas\u0131n\u0131 bekleriz. Yukar\u0131 a\u00e7\u0131lan bir huni, de\u011fi\u015fen varyansa i\u015faret edebilir.",
            "Stable variance: Points should stay roughly level around the red line. An upward funnel can signal heteroscedasticity.")),
        item(
          tx(lang, "4 \u00b7 Cook\u2019s distance", "4 \u00b7 Cook\u2019s distance"),
          tx(lang,
            "Bu grafikteki dikey \u00e7ubuklar, analiz sonucunu tek ba\u015f\u0131na a\u015f\u0131r\u0131 etkileyen (sapan) verileri g\u00f6sterir. \u00c7izgisi \u00e7ok y\u00fcksek olan g\u00f6zlem numaralar\u0131 dikkatle incelenmelidir.",
            "Vertical bars flag observations that can pull the fit alone. Very tall bars deserve careful inspection\u2014not automatic deletion.")))))
}

# Pedagogical tooltips for diagnostics table headers (UI only; column names unchanged).
diag_column_tip <- function(col, lang = "tr") {
  tips <- list(
    Denklem = c(
      tr = "Bu sat\u0131r\u0131n hangi regresyon denklemini temsil etti\u011fini g\u00f6sterir (sonu\u00e7 ~ yorday\u0131c\u0131lar).",
      en = "Which regression equation this row refers to (outcome ~ predictors)."),
    N = c(
      tr = "Analize giren g\u00f6zlem say\u0131s\u0131 (eksik verisi olan sat\u0131rlar d\u0131\u015far\u0131da).",
      en = "Number of observations used in the equation (rows with missing data excluded)."),
    Atlanan = c(
      tr = "Eksik veri nedeniyle bu denklemden \u00e7\u0131kar\u0131lan sat\u0131r say\u0131s\u0131.",
      en = "Rows dropped from this equation because of missing data."),
    Shapiro_p = c(
      tr = "Normallik: Hata paylar\u0131n\u0131n (art\u0131klar\u0131n) normal da\u011f\u0131l\u0131p da\u011f\u0131lmad\u0131\u011f\u0131n\u0131 test eder. (\u0130deal olan: p > .05). N > 5000 iken hesaplanmaz.",
      en = "Normality: Tests whether residuals are roughly normal. (Ideal: p > .05). Omitted when N > 5000."),
    BP_LM_p = c(
      tr = "De\u011fi\u015fen varyans: Hata paylar\u0131n\u0131n her d\u00fczeyde e\u015fit olup olmad\u0131\u011f\u0131n\u0131 kontrol eder (Breusch\u2013Pagan). (\u0130deal olan: p > .05).",
      en = "Heteroscedasticity: Checks whether residual variance is roughly constant (Breusch\u2013Pagan). (Ideal: p > .05)."),
    Maks_VIF = c(
      tr = "\u00c7oklu ba\u011flant\u0131: Yorday\u0131c\u0131lar\u0131n birbirine \u00e7ok benzeyip benzemedi\u011fini \u00f6l\u00e7er. (\u0130deal olan: < 5; 10\u2019un \u00fcst\u00fc ciddi uyar\u0131).",
      en = "Multicollinearity: How strongly predictors overlap. (Ideal: < 5; above 10 is a serious warning)."),
    Cook_4n = c(
      tr = "Etkili g\u00f6zlemler: Cook uzakl\u0131\u011f\u0131 4/N e\u015fi\u011fini a\u015fan g\u00f6zlem say\u0131s\u0131. Bunlar\u0131 inceleyin; otomatik silme kural\u0131 de\u011fildir.",
      en = "Influential cases: Count of observations with Cook\u2019s distance above 4/N. Inspect them; do not delete automatically."),
    Artik_3 = c(
      tr = "A\u015f\u0131r\u0131 art\u0131klar: |Standartla\u015ft\u0131r\u0131lm\u0131\u015f art\u0131k| > 3 olan g\u00f6zlem say\u0131s\u0131. Modelin k\u00f6t\u00fc a\u00e7\u0131klad\u0131\u011f\u0131 noktalar\u0131 i\u015faret eder.",
      en = "Extreme residuals: Count of |standardized residual| > 3. Flags poorly fit observations for review.")
  )
  entry <- tips[[col]]
  if (is.null(entry)) return(NULL)
  if (identical(lang, "en")) entry[["en"]] else entry[["tr"]]
}

# Display-only APA-style formatting (does not mutate backend values).
fmt_diag_display <- function(x, col) {
  if (length(x) != 1L) x <- x[[1]]
  if (is.na(x)) return("\u2014")
  if (col %in% c("Shapiro_p", "BP_LM_p")) {
    x <- suppressWarnings(as.numeric(x))
    if (is.na(x)) return("\u2014")
    if (x < 0.001) return("< .001")
    return(sprintf("%.3f", x))
  }
  if (identical(col, "Maks_VIF")) {
    x <- suppressWarnings(as.numeric(x))
    if (is.na(x)) return("\u2014")
    return(sprintf("%.2f", x))
  }
  if (col %in% c("N", "Atlanan", "Cook_4n", "Artik_3")) {
    x <- suppressWarnings(as.numeric(x))
    if (is.na(x)) return("\u2014")
    return(format(as.integer(round(x)), scientific = FALSE, trim = TRUE))
  }
  as.character(x)
}

diag_summary_table <- function(df, lang = "tr") {
  if (is.null(df) || !nrow(df)) {
    return(shiny::p(class = "cafa-hint",
      tx(lang, "G\u00f6sterilecek tan\u0131 sat\u0131r\u0131 yok.", "No diagnostic rows to show.")))
  }
  header_cell <- function(col) {
    tip <- diag_column_tip(col, lang)
    label <- shiny::span(class = "diag-th-name", col)
    if (is.null(tip)) return(shiny::tags$th(scope = "col", label))
    info <- shiny::tags$button(
      type = "button", class = "col-info",
      `aria-label` = tip,
      `data-bs-toggle` = "tooltip",
      `data-bs-placement` = "bottom",
      `data-bs-custom-class` = "diag-bs-tooltip",
      `data-bs-title` = tip,
      tabindex = "0", "i")
    shiny::tags$th(scope = "col", shiny::span(class = "diag-th", label, info))
  }
  shiny::tags$table(class = "table cafa-table diag-tip-table",
    shiny::tags$thead(shiny::tags$tr(lapply(names(df), header_cell))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) {
      shiny::tags$tr(lapply(seq_along(df), function(j) {
        col <- names(df)[j]
        shiny::tags$td(
          class = if (is.numeric(df[[j]])) "num" else "text",
          fmt_diag_display(df[[j]][i], col))
      }))
    })))
}
