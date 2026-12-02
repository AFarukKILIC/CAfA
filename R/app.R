run_app <- function(launch.browser = NULL, desktop = FALSE) {
  if(isTRUE(desktop) && !identical(launch.browser,FALSE)) return(launch_desktop())
  if(is.null(launch.browser)) return(create_app())
  shiny::runApp(create_app(), launch.browser=launch.browser,host="127.0.0.1")
}

app_assets <- function() {
  installed <- system.file("www",package="CAfA")
  if(nzchar(installed) && !dir.exists("inst/www")) return(installed)
  normalizePath("inst/www",mustWork=TRUE)
}

app_card <- function(title, ..., subtitle=NULL, class=NULL) {
  shiny::div(class=paste("cafa-card",class),
    shiny::div(class="cafa-card-header",title,shiny::span(class="card-kicker",subtitle)),
    shiny::div(class="cafa-card-body",...))
}

about_details_ui <- function() {
  shiny::tagList(
    app_card("CAfA'daki yenilikler",
      shiny::p("CAfA 0.6.1, PROCESS gerektirmeyen yerle\u015fik bir analiz motoru i\u00e7erir."),
      shiny::tags$ul(
        shiny::tags$li("G\u00f6zlenen de\u011fi\u015fkenlerde h\u0131zl\u0131 OLS + bootstrap; gizil de\u011fi\u015fkenlerde \u00e7ok \u00e7ekirdekli lavaan bootstrap."),
        shiny::tags$li("\u015eablon zorunlulu\u011fu yok: \u00e7izdi\u011finiz her d\u00f6ng\u00fcs\u00fcz arac\u0131l\u0131k, d\u00fczenleyicilik ve ko\u015fullu arac\u0131l\u0131k modeli analiz edilir."),
        shiny::tags$li("Katsay\u0131l\u0131 yol diyagram\u0131, d\u00fczenlenen arac\u0131l\u0131k indeksi, Johnson\u2013Neyman b\u00f6lgeleri ve ko\u015fullu etki grafi\u011fi.")),class="about-warning"),
    shiny::div(class="about-grid",
      app_card("Geli\u015ftirici",
        shiny::p(shiny::strong("Abdullah Faruk KILIC")),
        shiny::p("Trakya \u00dcniversitesi, E\u011fitim Fak\u00fcltesi"),
        shiny::p("E\u011fitimde \u00d6l\u00e7me ve De\u011ferlendirme"),
        shiny::a("afarukkilic@trakya.edu.tr",href="mailto:afarukkilic@trakya.edu.tr"),
        shiny::p(class="mt-3",shiny::strong("Katk\u0131da bulunan"),shiny::br(),"Alperen YANDI",
          shiny::br(),shiny::a("alperenyandi@gmail.com",href="mailto:alperenyandi@gmail.com")),class="about-primary"),
      app_card("S\u00fcr\u00fcm",
        shiny::p(shiny::strong("CAfA 0.6.1")),
        shiny::p("Bu Shiny uygulamas\u0131n\u0131n geli\u015ftirilmesinde Claude Fable 5.2, Codex GPT-6.1 Sol ve Codex GPT-6.2 Sol modellerinden destek al\u0131nm\u0131\u015ft\u0131r."),
        shiny::p("\u0130statistiksel hesaplamalar R ile yap\u0131l\u0131r; gizil de\u011fi\u015fken modelleri lavaan ile kestirilir."),
        shiny::p("CAfA kaynak kodu GPL-3 lisansl\u0131d\u0131r."),class="about-success"),
      app_card("Nas\u0131l at\u0131f yap\u0131l\u0131r?",
        shiny::p("Kilic, A. F. (2026). CAfA: Conditional Analysis for All (Version 0.6.1) [R package]."),
        shiny::p("Gizil de\u011fi\u015fken analizlerinde lavaan paketine de at\u0131f yap\u0131n: citation('lavaan')."),class="about-info")))
}

page_heading <- function(step,title,description,...) {
  shiny::div(class="page-head",shiny::div(shiny::div(class="eyebrow",step),shiny::h1(title),shiny::p(description)),shiny::div(class="inline-actions",...))
}

model_editor_ui <- function() {
  t <- shiny::tags
  button <- function(id,label,tool=NULL) t$button(id=id,type="button",class=paste("tool-btn",if(identical(tool,"move")) "active"),`data-tool`=tool,label)
  shiny::div(class="cafa-card",id="model-editor",tabindex="-1",
    shiny::div(class="cafa-card-header","Model tuvali",shiny::span(class="card-kicker","De\u011fi\u015fken ekleyin \u00b7 Yol \u00e7izin \u00b7 Analiz edin")),
    shiny::div(class="editor-layout",
      shiny::div(class="variable-panel",
        shiny::div(class="variable-panel-head",
          shiny::h3("DE\u011e\u0130\u015eKENLER"),
          shiny::p(class="variable-panel-hint",
            shiny::span(class="variable-panel-hint-icon","i",`aria-hidden`="true"),
            shiny::span("De\u011fi\u015fkenleri se\u00e7erek tuvale aktar")),
          shiny::p(class="variable-panel-subhint",
            "S\u00fcr\u00fckleyin veya t\u0131klay\u0131n; rol\u00fc a\u00e7\u0131lan pencereden se\u00e7in."),
          t$input(id="variable-search",class="variable-search",placeholder="De\u011fi\u015fken ara\u2026",`aria-label`="De\u011fi\u015fken ara")),
        shiny::div(id="variable-palette",class="variable-palette",role="list")),
      shiny::div(class="canvas-column",
        shiny::div(class="editor-toolbar",button("editor-move","Ta\u015f\u0131 / Se\u00e7","move"),button("editor-path","\u2192 Yol \u00e7iz","path"),
          shiny::conditionalPanel("input.engine === 'latent'",class="covariance-tools",button("editor-cov","\u2194 Kovaryans","covariance")),
          button("editor-mod","W \u21e2 Yolu d\u00fczenle","moderation"),button("editor-delete","Sil","delete"),shiny::span(class="tool-spacer"),button("editor-undo","Geri al"),button("editor-clear","Temizle")),
        shiny::div(class="editor-canvas",
          t$svg(id="model-svg",viewBox="0 0 900 540",role="group",`aria-label`="Etkile\u015fimli model \u00e7izim alan\u0131",
            t$defs(t$marker(id="cafa-arrow",viewBox="0 0 10 10",refX="9",refY="5",markerWidth="7",markerHeight="7",orient="auto-start-reverse",t$path(d="M 0 0 L 10 5 L 0 10 z",fill="#64748b")),
                   t$marker(id="cafa-mod-arrow",viewBox="0 0 10 10",refX="9",refY="5",markerWidth="7",markerHeight="7",orient="auto",t$path(d="M 0 0 L 10 5 L 0 10 z",fill="#8b5cf6"))),t$g(id="graph-content")),
          shiny::div(id="editor-empty",class="editor-empty",
            shiny::strong("Tuval kontrol listesi"),
            shiny::tags$ol(class="editor-checklist",
              shiny::tags$li("Veriyi y\u00fckleyin"),
              shiny::tags$li("De\u011fi\u015fkeni s\u00fcr\u00fckleyip rol\u00fcn\u00fc se\u00e7in (X, M, Y\u2026)"),
              shiny::tags$li("Yol \u00e7iz ile oklar\u0131 \u00e7izin"),
              shiny::tags$li("\u0130sterseniz d\u00fczenleyici (W) ekleyip W \u21e2 Yolu d\u00fczenle ile bir oka ba\u011flay\u0131n"),
              shiny::tags$li("Model kontrol\u00fcnde \u00f6zeti okuyup Analizi \u00e7al\u0131\u015ft\u0131r\u0131n")))),
        shiny::div(class="canvas-footer",shiny::span(id="editor-message",role="status"),shiny::span(id="editor-count")),
        shiny::div(class="selection-panel",shiny::span(id="selection-label","De\u011fi\u015fken se\u00e7ilmedi"),
          button("editor-remove","Se\u00e7ileni sil"),shiny::span(class="tool-spacer"),button("editor-save","JSON"),button("editor-svg","SVG")))),
    shiny::div(id="role-modal",class="role-modal",hidden="hidden",
      shiny::div(class="role-modal-card",role="dialog",`aria-modal`="true",`aria-labelledby`="role-modal-title",
        shiny::h3(id="role-modal-title","Bu de\u011fi\u015fkenin rol\u00fc nedir?"),
        shiny::p(id="role-modal-var",class="role-modal-var"),
        shiny::div(class="role-modal-actions",
          t$button(type="button",class="role-pick",`data-role`="X","Ba\u011f\u0131ms\u0131z (X)"),
          t$button(type="button",class="role-pick",`data-role`="Y","Ba\u011f\u0131ml\u0131 (Y)"),
          t$button(type="button",class="role-pick",`data-role`="M","Arac\u0131 (M)"),
          t$button(type="button",class="role-pick",`data-role`="W","D\u00fczenleyici (W)"),
          t$button(type="button",class="role-pick",`data-role`="C","Kovaryat (C)")),
        t$button(type="button",id="role-modal-cancel",class="role-modal-cancel","\u0130ptal"))))
}

# A self-contained R script that reproduces the last analysis.
analysis_script <- function(r) {
  options <- r$options[!vapply(r$options,is.null,logical(1))]
  latent <- identical(r$engine,"latent")
  options <- options[intersect(names(options),if(latent) c("boot","conf","seed","ci","cores","estimator") else c("boot","conf","seed","se","center","probe","ci"))]
  call <- as.call(c(list(quote(CAfA::run_analysis),data=quote(data),graph=r$graph),if(latent) list(latent=TRUE,measurement=r$measurement),options))
  c("# CAfA - reproduce the last analysis",
    "# Import the same data with the same delimiter, decimal and missing-value settings.",
    "library(CAfA)", 'data <- CAfA::read_data("path/to/data.csv")',
    paste0("result <- ",paste(deparse(call,width.cutoff=100L),collapse="\n")),
    "print(result)")
}

workflow_strip <- function(active = c("data", "model", "results", "summary")) {
  active <- match.arg(active)
  step <- function(id, label, page) {
    shiny::tags$button(type = "button",
      class = paste("workflow-step", if (identical(id, active)) "active"),
      `data-page` = page, label)
  }
  shiny::div(class = "workflow-strip", role = "navigation", `aria-label` = "Analiz ad\u0131mlar\u0131",
    step("data", "1 \u00b7 Veri", "data"),
    shiny::span(class = "workflow-sep", "\u2192"),
    step("model", "2 \u00b7 Model", "builder"),
    shiny::span(class = "workflow-sep", "\u2192"),
    step("results", "3 \u00b7 \u00c7\u0131kt\u0131", "results"),
    shiny::span(class = "workflow-sep", "\u2192"),
    step("summary", "4 \u00b7 \u00d6zet", "summary"))
}

create_app <- function() {
  if (is.null(getOption("shiny.maxRequestSize"))) options(shiny.maxRequestSize = 50 * 1024^2)
  shiny::addResourcePath("cafa-assets", app_assets())
  logo_mark <- shiny::span(class = "cafa-logo-mark", `aria-hidden` = "true")
  theme <- bslib::bs_theme(
    version = 5,
    base_font = "'Segoe UI', 'Helvetica Neue', Arial, sans-serif",
    primary = "#2563eb", secondary = "#64748b",
    bg = "#f1f5f9", fg = "#1e293b",
    `font-size-base` = "0.875rem",
    `border-radius` = "0.65rem")
  nav <- function(value, number, label, primary = FALSE) {
    shiny::tags$button(type = "button", `data-page` = value,
      class = paste(if (value == "data") "active", if (primary) "nav-primary"),
      shiny::span(class = "nav-number", number), label)
  }
  templates <- stats::setNames(c(4, 6, 1, 7, 14, 58, 8, 15, 59), c(
    "Paralel arac\u0131l\u0131k (birden \u00e7ok M)", "Seri arac\u0131l\u0131k (s\u0131ral\u0131 M)", "D\u00fczenleyicilik (W, arac\u0131 yok)",
    "X \u2192 M yolu d\u00fczenlenir", "M \u2192 Y yolu d\u00fczenlenir", "X \u2192 M ve M \u2192 Y d\u00fczenlenir",
    "X \u2192 M ve X \u2192 Y d\u00fczenlenir", "M \u2192 Y ve X \u2192 Y d\u00fczenlenir", "T\u00fcm yollar d\u00fczenlenir"))
  export_actions <- shiny::div(class = "inline-actions export-actions",
    shiny::downloadButton("word", "Word (.docx)", class = "btn-outline-primary"),
    shiny::downloadButton("report", "Rapor (.txt)", class = "btn-outline-secondary"),
    shiny::downloadButton("diagram_png", "Diyagram (.png)", class = "btn-outline-secondary"),
    shiny::downloadButton("diagram", "Diyagram (.svg)", class = "btn-outline-secondary"),
    shiny::downloadButton("syntax", "R beti\u011fi", class = "btn-outline-secondary"))
  ui <- shiny::fluidPage(theme = theme, title = "CAfA \u00b7 Conditional Analysis for All",
    shiny::tags$head(
      shiny::tags$script(src = "cafa-assets/theme.js?v=0.6.1"),
      shiny::tags$link(rel = "stylesheet", href = "cafa-assets/cafa.css?v=0.6.1"),
      shiny::tags$link(rel = "stylesheet", href = "cafa-assets/themes.css?v=0.6.1"),
      shiny::tags$script(src = "cafa-assets/editor.js?v=0.6.1", defer = NA),
      shiny::tags$script(src = "cafa-assets/language.js?v=0.6.1", defer = NA),
      shiny::tags$script(src = "cafa-assets/export.js?v=0.6.1", defer = NA),
      shiny::tags$script(src = "cafa-assets/tour.js?v=0.6.1", defer = NA),
      shiny::tags$script(src = "cafa-assets/tips.js?v=0.6.1", defer = NA)),
    shiny::div(id = "language-gate", class = "language-gate", role = "dialog", `aria-modal` = "true", `aria-labelledby` = "language-title",
      shiny::div(class = "language-card",
        shiny::h1(id = "language-title", class = "language-brand",
          shiny::tags$img(src = "cafa-assets/cafa-logo-3d.png", alt = "CAfA", width = 128, height = 128)),
        shiny::p("Choose your language / Dilinizi se\u00e7in"),
        shiny::div(class = "language-choices",
          shiny::tags$button(type = "button", `data-choose-language` = "tr", disabled = "disabled", "T\u00fcrk\u00e7e"),
          shiny::tags$button(type = "button", `data-choose-language` = "en", disabled = "disabled", "English")),
        shiny::p(id = "language-error", role = "status"))),
    shiny::div(id = "cafa-tour", class = "cafa-tour", hidden = "hidden", role = "dialog", `aria-modal` = "true", `aria-labelledby` = "tour-title",
      shiny::div(class = "cafa-tour-card", shiny::h2(id = "tour-title", "CAfA'ya ho\u015f geldiniz"),
        shiny::p(id = "tour-body", "Be\u015f ad\u0131mda do\u011fru analize ula\u015f\u0131rs\u0131n\u0131z."),
        shiny::div(class = "tour-steps",
          shiny::span(class = "tour-dot active", "1"), shiny::span(class = "tour-dot", "2"),
          shiny::span(class = "tour-dot", "3"), shiny::span(class = "tour-dot", "4"), shiny::span(class = "tour-dot", "5")),
        shiny::div(class = "tour-actions",
          shiny::tags$button(type = "button", id = "tour-skip", class = "btn btn-default", "Atla"),
          shiny::tags$button(type = "button", id = "tour-next", class = "btn btn-primary", "Devam")))),
    shiny::div(class = "mobile-banner", role = "status",
      "CAfA masa\u00fcst\u00fc i\u00e7in tasarland\u0131; k\u00fc\u00e7\u00fck ekranda tuval s\u0131n\u0131rl\u0131 kalabilir. Tam deneyim i\u00e7in geni\u015f ekran kullan\u0131n."),
    shiny::div(class = "cafa-shell",
      shiny::tags$aside(class = "cafa-sidebar",
        shiny::div(class = "cafa-brand", logo_mark,
          shiny::div(shiny::div(class = "brand-name", "CAfA"), shiny::div(class = "brand-sub", "Conditional Analysis for All"))),
        shiny::div(shiny::p(class = "nav-caption", "Veri"),
          shiny::tags$nav(class = "cafa-nav", `aria-label` = "Veri", nav("data", "1", "Veri y\u00f6netimi"))),
        shiny::uiOutput("sidebar_data_badge"),
        shiny::div(shiny::p(class = "nav-caption", "Analiz ak\u0131\u015f\u0131"),
          shiny::tags$nav(class = "cafa-nav", `aria-label` = "Analiz ak\u0131\u015f\u0131",
            nav("builder", "2", "Model kurucu", primary = TRUE),
            nav("results", "3", "\u0130statistiksel \u00e7\u0131kt\u0131", primary = TRUE),
            nav("summary", "4", "\u00d6zet bulgular", primary = TRUE))),
        shiny::div(shiny::p(class = "nav-caption", "Yard\u0131mc\u0131"),
          shiny::tags$nav(class = "cafa-nav", `aria-label` = "Yard\u0131mc\u0131",
            nav("assumptions", "5", "Varsay\u0131mlar"),
            nav("settings", "6", "Ayarlar"),
            nav("about", "7", "Hakk\u0131nda"))),
        shiny::div(class = "sidebar-foot", shiny::tags$b("CAfA 0.6.1"), shiny::tags$br(),
          "Arac\u0131l\u0131k \u00b7 D\u00fczenleyicilik", shiny::tags$br(), "Yol analizi / Gizil SEM", shiny::tags$br(),
          shiny::tags$button(type = "button", id = "tour-restart", class = "tour-restart", "Rehberi yeniden a\u00e7"))),
      shiny::tags$main(class = "cafa-main",
        shiny::div(class = "cafa-topbar",
          shiny::span(class = "topbar-label", shiny::tags$b("CAfA"), " / Conditional Analysis for All"),
          shiny::div(class = "language-switch", `aria-label` = "Language / Dil",
            shiny::tags$button(type = "button", `data-page-language` = "tr", "TR"),
            shiny::tags$button(type = "button", `data-page-language` = "en", "EN")),
          shiny::div(class = "theme-picker",
            shiny::tags$label(`for` = "cafa-theme", "Tema"),
            shiny::tags$select(id = "cafa-theme",
              shiny::tags$option(value = "classic", "Klasik"),
              shiny::tags$option(value = "academic", "Akademik"),
              shiny::tags$option(value = "dark", "Koyu"))),
          shiny::span(class = "topbar-pill", "Yerel \u00e7al\u0131\u015fma alan\u0131")),
        shiny::tabsetPanel(id = "pages", selected = "data",
          shiny::tabPanel("Veri", value = "data",
            workflow_strip("data"),
            page_heading("Veri", "Verinizi analize haz\u0131rlay\u0131n",
              "Veriyi y\u00fckleyin, de\u011fi\u015fken t\u00fcrlerini ve eksik g\u00f6zlemleri inceleyin.",
              shiny::actionButton("demo_path", "\u00d6rnek: toplam puan / yol", class = "btn-primary"),
              shiny::actionButton("demo_latent", "\u00d6rnek: \u00e7ok g\u00f6stergeli SEM", class = "btn-outline-secondary")),
            shiny::uiOutput("metrics"), shiny::uiOutput("import_state"),
            shiny::div(class = "data-grid",
              app_card("Veri i\u00e7e aktarma", shiny::div(class = "help-row", help_details("import")),
                shiny::div(id = "cafa-dropzone", class = "cafa-dropzone",
                  shiny::div(class = "cafa-dropzone-ui", `aria-hidden` = "true",
                    shiny::div(class = "cafa-dropzone-icon"),
                    shiny::strong(class = "cafa-dropzone-title", "S\u00fcr\u00fckleyip b\u0131rak\u0131n veya t\u0131klayarak dosya se\u00e7in"),
                    shiny::span(class = "cafa-dropzone-formats", "CSV \u00b7 TXT \u00b7 XLS/XLSX \u00b7 SAV")),
                  shiny::fileInput("file", NULL,
                    accept = c(".csv", ".txt", ".xlsx", ".xls", ".sav"),
                    buttonLabel = "G\u00f6zat", placeholder = "Dosya se\u00e7ilmedi")),
                shiny::selectInput("sep", "CSV / TXT ay\u0131r\u0131c\u0131",
                  choices = stats::setNames(c(",", ";", "\t", ""), c("Virg\u00fcl", "Noktal\u0131 virg\u00fcl", "Sekme", "Bo\u015fluk"))),
                shiny::selectInput("dec", "Ondal\u0131k i\u015fareti",
                  choices = stats::setNames(c(".", ","), c("Nokta", "Virg\u00fcl"))),
                shiny::selectInput("encoding", "Metin kodlamas\u0131", c("UTF-8", "Windows-1254", "latin1")),
                shiny::textInput("sheet", "Excel sayfas\u0131 (ad veya s\u0131ra)", "1"),
                shiny::actionButton("reimport", "\u0130\u00e7e aktarmay\u0131 uygula", class = "btn-primary full-width upload-cta"),
                shiny::p(class = "sidebar-note", "CSV \u00b7 TXT \u00b7 XLS/XLSX \u00b7 SAV")),
              shiny::div(
                app_card("Veri \u00f6nizlemesi",
                  shiny::div(class = "table-scroll preview-table-wrap", shiny::tableOutput("preview")),
                  subtitle = "\u0130lk 15 sat\u0131r"),
                app_card("De\u011fi\u015fken s\u00f6zl\u00fc\u011f\u00fc",
                  shiny::div(class = "table-scroll preview-table-wrap", shiny::tableOutput("missing")))))),

          shiny::tabPanel("Model", value = "builder",
            workflow_strip("model"),
            page_heading("Model kurucu", "Modelinizi \u00e7izin.",
              "Analiz t\u00fcr\u00fcn\u00fc tuval belirler: arac\u0131 eklerseniz arac\u0131l\u0131k, bir yola W ba\u011flarsan\u0131z d\u00fczenleyicilik.",
              shiny::actionButton("builder_demo_path", "\u00d6rnek yol modeli", class = "btn-outline-secondary"),
              shiny::actionButton("builder_demo_latent", "\u00d6rnek gizil model", class = "btn-outline-secondary")),
            app_card("De\u011fi\u015fken t\u00fcr\u00fc",
              subtitle = "Analiz motorunu se\u00e7in \u00b7 varsay\u0131lan: g\u00f6zlenen yol analizi",
              shiny::div(class = "help-row", help_details("engine")),
              shiny::div(class = "module-options engine-cards",
                shiny::radioButtons(
                  "engine",
                  label = NULL,
                  selected = "path",
                  choiceValues = list("path", "latent"),
                  choiceNames = list(
                    shiny::tagList(
                      shiny::span(class = "engine-card-title", "G\u00f6zlenen De\u011fi\u015fkenler (Yol Analizi)"),
                      shiny::span(class = "engine-card-kicker", "Toplam puan / \u00f6l\u00e7ek skoru"),
                      shiny::span(class = "engine-card-desc",
                        "Toplam veya \u00f6l\u00e7ek skorlar\u0131yla \u00e7al\u0131\u015f\u0131yorsan\u0131z bunu se\u00e7in. \u00d6l\u00e7\u00fcm modeli gerekmez; OLS + bootstrap yol analizi kullan\u0131l\u0131r.")
                    ),
                    shiny::tagList(
                      shiny::span(class = "engine-card-title", "Gizil De\u011fi\u015fkenler (Tam Gizil Model)"),
                      shiny::span(class = "engine-card-kicker", "Madde g\u00f6stergeleri"),
                      shiny::span(class = "engine-card-desc",
                        "Her yap\u0131 i\u00e7in madde g\u00f6stergeleriyle \u00f6l\u00e7\u00fcm modeli kuracaksan\u0131z bunu se\u00e7in. lavaan ile full latent SEM kestirilir.")
                    )
                  )
                )
              ),
              shiny::conditionalPanel(
                "input.engine == 'latent'",
                shiny::div(class = "measurement-panel",
                  shiny::textAreaInput(
                    "measurement",
                    "\u00d6l\u00e7\u00fcm modeli (fakt\u00f6r ba\u015f\u0131na en az \u00fc\u00e7 madde)",
                    value="", rows=5, placeholder="X =~ X1 + X2 + X3\nY =~ Y1 + Y2 + Y3"),
                  shiny::actionButton("apply_measurement", "Yap\u0131lar\u0131 de\u011fi\u015fken listesine ekle"),
                  shiny::p(class = "cafa-hint",
                    "X, M, Y ve W gizil yap\u0131lard\u0131r; kovaryatlar g\u00f6zlenendir. Her gizil yap\u0131ya en az \u00fc\u00e7 farkl\u0131 madde girin."),
                  shiny::p(class="cafa-hint","X\u2013X ve Y\u2013Y \u00e7iftlerinde kovaryans i\u00e7in \u2194 kullan\u0131n. \u00c7izilmeyen kovaryanslar s\u0131f\u0131ra sabitlenir; Y\u2013Y i\u00e7in bu, art\u0131k kovaryans\u0131d\u0131r.")))),
            shiny::div(class = "help-row", help_details("roles"), help_details("multi")),
            shiny::div(class = "graph-legend",
              shiny::span(shiny::span(class = "legend-dot"), "Arac\u0131 de\u011fi\u015fken"),
              shiny::span(shiny::span(class = "legend-dot", style = "background:#8b5cf6"), "D\u00fczenlenen yol"),
              shiny::span("X \u2192 Y: do\u011frudan etki"),
              shiny::span("C: t\u00fcm denklemlere otomatik eklenen kovaryat")),
            shiny::div(class = "builder-workspace",
              shiny::div(class = "builder-stage", model_editor_ui()),
              shiny::div(class = "analysis-rail",
                shiny::div(class = "analysis-rail-alert", shiny::uiOutput("builder_alert")),
                app_card("Analizi \u00e7al\u0131\u015ft\u0131r", class = "control-card control-card-run",
                  shiny::uiOutput("plan_summary"),
                  shiny::uiOutput("run_summary"),
                  shiny::uiOutput("n_notice"),
                  shiny::div(class = "run-actions",
                    shiny::actionButton("run", "Analizi \u00e7al\u0131\u015ft\u0131r",
                      class = "btn-primary btn-lg full-width run-cta"),
                    shiny::actionButton("diagnose", "Varsay\u0131mlar\u0131 incele",
                      class = "btn-outline-secondary full-width diagnose-btn")),
                  shiny::p(id = "run-disabled-hint", class = "sidebar-note run-disabled-hint", hidden = "hidden",
                    "Model uyar\u0131s\u0131 giderilmeden analiz \u00e7al\u0131\u015ft\u0131r\u0131lamaz."),
                  shiny::p(class = "sidebar-note", "Bootstrap ve standart hata se\u00e7enekleri Ayarlar\u2019dad\u0131r.")),
                app_card("Model kontrol\u00fc", shiny::uiOutput("graph_status"), class = "control-card control-card-status"))),
            shiny::div(class = "builder-secondary",
              app_card("Bir \u015fablonla ba\u015flay\u0131n",
                shiny::tags$details(class = "template-details",
                  shiny::tags$summary("\u015eablon rollerini se\u00e7"),
                  shiny::div(
                    shiny::selectInput("model", "Ne t\u00fcr model?", choices = templates, selected = 4),
                    shiny::uiOutput("template_preview"),
                    shiny::fluidRow(
                      shiny::column(6, shiny::selectInput("x", "Ba\u011f\u0131ms\u0131z (X)", character())),
                      shiny::column(6, shiny::selectInput("y", "Ba\u011f\u0131ml\u0131 (Y)", character()))),
                    shiny::conditionalPanel("input.model != '1'",
                      shiny::selectizeInput("m", "Arac\u0131lar (M) \u00b7 seri modelde se\u00e7im s\u0131ras\u0131", character(), multiple = TRUE)),
                    shiny::conditionalPanel("!['4','6'].includes(input.model)",
                      shiny::selectInput("w", "D\u00fczenleyici (W)", character())),
                    shiny::selectizeInput("cov", "Kovaryatlar", character(), multiple = TRUE),
                    shiny::actionButton("apply_template", "\u015eablonu tuvale uygula", class = "btn-primary"),
                    shiny::p(class = "sidebar-note",
                      "\u015eablon yaln\u0131zca ba\u015flang\u0131\u00e7t\u0131r. Analizin kayna\u011f\u0131 her zaman tuvaldir.")))),
              app_card("Proje ve model",
                shiny::downloadButton("project_save", "Projeyi kaydet (.json)", class = "btn-outline-secondary full-width"),
                shiny::fileInput("project_file", "Proje y\u00fckle", accept = ".json", buttonLabel = "Se\u00e7", placeholder = "Proje dosyas\u0131"),
                shiny::fileInput("graph_file", "Yaln\u0131zca JSON model", accept = ".json", buttonLabel = "Se\u00e7", placeholder = "Model dosyas\u0131"),
                shiny::p(class = "cafa-hint",
                  "Proje: tuval + motor + \u00f6l\u00e7\u00fcm + ayarlar. Veri dosyas\u0131 ayr\u0131 y\u00fcklenir.")))),

          shiny::tabPanel("\u0130statistiksel \u00e7\u0131kt\u0131", value = "results",
            workflow_strip("results"),
            page_heading("\u0130statistiksel \u00e7\u0131kt\u0131", "Tablolar, diyagram ve ko\u015fullu grafikler",
              "Ayr\u0131nt\u0131l\u0131 kestirimler burada. Yorum i\u00e7in \u00d6zet bulgular sayfas\u0131na ge\u00e7in.", export_actions),
            output_shell(id = "results-output-shell",
              shiny::uiOutput("result_state"),
              shiny::conditionalPanel("output.has_results",
                shiny::tags$details(class = "export-details",
                  shiny::tags$summary("D\u0131\u015fa aktarma rehberi"),
                  shiny::div(class = "help-row help-row-inline",
                    shiny::span(class = "help-inline-mark", "?", `aria-hidden` = "true"),
                    shiny::p(class = "cafa-hint", help_text("export", "tr")))),
                shiny::uiOutput("results"),
                shiny::conditionalPanel("output.has_moderation",
                  app_card("Ko\u015fullu etki grafi\u011fi",
                    shiny::selectInput("moderated_path", "D\u00fczenlenen yol", character()),
                    shiny::plotOutput("moderation_plot", height = "420px"),
                    shiny::p(class = "cafa-hint",
                      "G\u00fcven band\u0131 s\u0131f\u0131r\u0131 kesmiyorsa o W d\u00fczeyinde etki desteklenir."))),
                app_card("Analiz kayd\u0131", shiny::uiOutput("analysis_info")),
                app_card("Yeniden \u00e7al\u0131\u015ft\u0131rma beti\u011fi",
                  shiny::div(class = "cafa-syntax", shiny::verbatimTextOutput("syntax_preview")),
                  shiny::p(class = "cafa-hint", "Betikteki veri yolunu kendi dosyan\u0131zla de\u011fi\u015ftirin."))))),

          shiny::tabPanel("\u00d6zet bulgular", value = "summary",
            workflow_strip("summary"),
            page_heading("\u00d6ZET BULGULAR", "Bulgular\u0131n\u0131z\u0131 kontrol edebilirsiniz",
              "Bu sayfa yorum i\u00e7indir. Tablolar ve diyagram \u0130statistiksel \u00e7\u0131kt\u0131\u2019dad\u0131r.",
              shiny::actionButton("goto_results", "\u0130statistiksel \u00e7\u0131kt\u0131ya git", class = "btn-outline-secondary")),
            output_shell(id = "summary-output-shell",
              shiny::uiOutput("summary_state"),
              shiny::uiOutput("interpretation"))),

          shiny::tabPanel("Varsay\u0131mlar", value = "assumptions",
            page_heading("Varsay\u0131mlar", "Varsay\u0131mlar\u0131 inceleyin.",
              "Tuvaldeki modelin her regresyon denklemi i\u00e7in ayn\u0131 tam g\u00f6zlem \u00f6rneklemi kullan\u0131l\u0131r.",
              shiny::actionButton("diagnose_again", "Tan\u0131lar\u0131 yenile", class = "btn-outline-primary")),
            shiny::uiOutput("diag_state"),
            shiny::uiOutput("diag_actions"),
            shiny::conditionalPanel("output.has_diagnostics",
              app_card("Denklem baz\u0131nda tan\u0131lar",
                subtitle = "S\u00fctun adlar\u0131n\u0131n yan\u0131ndaki i i\u015faretine gelin",
                shiny::div(class = "table-scroll diag-table-scroll", shiny::uiOutput("diag_table"))),
              app_card("Art\u0131klar ve etkili g\u00f6zlemler",
                subtitle = "\u00d6nce rehberi okuyun, sonra grafikleri inceleyin",
                shiny::selectInput("equation", "Denklem", character()),
                diag_plot_guide_ui("tr"),
                shiny::div(class = "diag-plot-frame",
                  shiny::plotOutput("diag_plot", height = "620px"))),
              app_card("Tan\u0131lar\u0131 yorumlama",
                subtitle = "Ne? Neden? Sonra ne?",
                diag_interpret_ui("tr")))),

          shiny::tabPanel("Ayarlar", value = "settings",
            page_heading("Ayarlar", "Hesaplamay\u0131 yap\u0131land\u0131r\u0131n.",
              "\u00c7o\u011fu \u00e7al\u0131\u015fma i\u00e7in \u00f6nerilen varsay\u0131lanlar\u0131 koruyun."),
            shiny::div(class = "settings-grid",
              app_card("\u00d6nerilen varsay\u0131lanlar", shiny::div(class = "help-row", help_details("boot")),
                shiny::numericInput("boot", "Bootstrap \u00f6rneklemi", 5000, min = 100, max = 100000, step = 1000),
                shiny::numericInput("conf", "G\u00fcven d\u00fczeyi (%)", 95, min = 80, max = 99.9)),
              app_card("\u0130leri se\u00e7enekler", shiny::div(class = "help-row", help_details("se")),
                shiny::numericInput("seed", "Rastgelelik tohumu", 2026, min = 0),
                shiny::selectInput("ci", "Bootstrap g\u00fcven aral\u0131\u011f\u0131",
                  c("Y\u00fczdelik" = "perc", "Yanl\u0131l\u0131\u011f\u0131 d\u00fczeltilmi\u015f (BC)" = "bc")),
                shiny::selectInput("se", "Standart hata (g\u00f6zlenen)",
                  c("OLS" = "ols", "HC3 (de\u011fi\u015fen varyansa dayan\u0131kl\u0131)" = "hc3")),
                shiny::selectInput("probe", "Ko\u015fullu etkiler i\u00e7in W de\u011ferleri",
                  c("Ortalama ve \u00b11 standart sapma" = "sd", "16., 50. ve 84. y\u00fczdelikler" = "pct")),
                shiny::checkboxInput("center", "Etkile\u015fimdeki de\u011fi\u015fkenleri ortalamaya g\u00f6re merkezle", FALSE),
                shiny::selectInput("estimator", "Kestirim y\u00f6ntemi (gizil)",
                  c("ML \u00b7 s\u00fcrekli g\u00f6stergeler" = "ML",
                    "MLR \u00b7 s\u00fcrekli g\u00f6stergeler (robust)" = "MLR",
                    "WLSMV \u00b7 s\u0131ral\u0131 (ordinal) g\u00f6stergeler" = "WLSMV",
                    "ULSMV \u00b7 s\u0131ral\u0131 (ordinal) g\u00f6stergeler" = "ULSMV")),
                shiny::numericInput("cores", "\u0130\u015flemci \u00e7ekirde\u011fi (0 = otomatik)", 0, min = 0, max = 64, step = 1),
                shiny::p(class = "cafa-hint",
                  "HC3: BP LM anlaml\u0131ysa. BC aral\u0131k: yanl\u0131l\u0131k d\u00fczeltmesi istersek. WLSMV/ULSMV: s\u0131ral\u0131 g\u00f6stergeler.")))),

          shiny::tabPanel("Hakk\u0131nda", value = "about",
            page_heading("Hakk\u0131nda", "Conditional Analysis for All",
              "Arac\u0131l\u0131k, d\u00fczenleyicilik ve ko\u015fullu s\u00fcre\u00e7 analizi i\u00e7in g\u00f6rsel bir \u00e7al\u0131\u015fma alan\u0131."),
            about_details_ui(),
            app_card("Kapsam",
              shiny::p("G\u00f6zlenen de\u011fi\u015fken modelleri OLS + bootstrap; gizil modeller lavaan ile kestirilir. 1\u20135 X, 1\u20135 Y, en fazla 10 arac\u0131, en fazla bir W."),
              shiny::p(class = "cafa-hint", "Y ve arac\u0131lar s\u00fcrekli, t\u00fcm de\u011fi\u015fkenler say\u0131sal olmal\u0131d\u0131r."),
              shiny::p(class = "cafa-hint", "CAfA PROCESS kodunu i\u00e7ermez. Y\u00f6ntem: Hayes (2022).")))))))
  shiny::shinyApp(ui, app_server)
}
