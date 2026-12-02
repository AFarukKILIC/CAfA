app_server <- function(input,output,session) {
  dataset <- shiny::reactiveVal(NULL)
  result <- shiny::reactiveVal(NULL)
  diagram_serial <- 0L
  diagnostics <- shiny::reactiveVal(NULL)
  graph <- shiny::reactiveVal(empty_graph())
  pending_project <- NULL
  import_info <- shiny::reactiveVal(NULL)
  import_dirty <- shiny::reactiveVal(FALSE)
  lang <- shiny::reactive(if(identical(input$language,"en")) "en" else "tr")
  run_error <- shiny::reactiveVal(NULL)
  notify_error <- function(e) {
    if(inherits(e,"shiny.silent.error")) return(invisible(NULL))
    msg <- conditionMessage(e)
    tip <- error_guidance(msg,shiny::isolate(lang()))
    run_error(list(message=msg,tip=tip,time=Sys.time()))
    shiny::showNotification(
      shiny::HTML(paste0(
        "<div class='cafa-toast-error'><strong>", htmltools::htmlEscape(msg), "</strong>",
        "<p>", htmltools::htmlEscape(tip), "</p></div>")),
      type = "error", duration = NULL, closeButton = TRUE)
  }
  clear_run_error <- function() run_error(NULL)
  navigate <- function(page) {
    shiny::updateTabsetPanel(session,"pages",selected=page)
    session$sendCustomMessage("cafa-page",list(page=page))
  }
  shiny::observeEvent(input$navigate,navigate(input$navigate))
  send_graph <- function(g) {
    graph(g)
    clear_run_error()
    session$sendCustomMessage("cafa-graph",list(graph=g))
  }
  engine <- shiny::reactiveVal("path")
  measurement <- shiny::reactiveVal("")
  latent <- shiny::reactive(identical(engine(),"latent"))
  shiny::observeEvent(input$engine, {
    if (!identical(engine(), input$engine)) {
      engine(input$engine)
      clear_run_error()
    }
  }, priority = 100)
  shiny::observeEvent(input$measurement, {
    if (!identical(measurement(), input$measurement)) {
      measurement(input$measurement)
      clear_run_error()
    }
  }, priority = 100)
  set_model_controls <- function(mode, syntax) {
    # Server state must be available before the browser echoes the input updates.
    engine(mode)
    measurement(syntax)
    shiny::updateRadioButtons(session,"engine",selected=mode)
    shiny::updateTextAreaInput(session,"measurement",value=syntax)
  }
  validate_project_graph <- function(proj) {
    columns <- names(dataset())
    if(identical(proj$engine,"latent")) columns <- union(names(parse_measurement(proj$measurement)),columns)
    if(length(proj$graph$nodes)) validate_graph(proj$graph,columns)
  }
  model_columns <- shiny::reactive({
    if(is.null(dataset())) return(character())
    if(latent()) {
      mm <- tryCatch(parse_measurement(measurement()), error = function(e) list())
      union(names(mm), names(dataset()))
    } else names(dataset())
  })
  send_columns <- function() {
    d <- dataset()
    columns <- if(is.null(d)) list() else lapply(names(d),function(n) list(name=n,numeric=is.numeric(d[[n]]),missing=sum(is.na(d[[n]]))))
    if(latent() && !is.null(d)) {
      mm <- tryCatch(parse_measurement(measurement()), error = function(e) list())
      if(length(mm)) {
        columns <- c(lapply(names(mm),function(n) list(name=n,numeric=TRUE,missing=0L)),columns[!names(d) %in% names(mm)])
      }
    }
    session$sendCustomMessage("cafa-columns",list(columns=columns))
  }
  update_choices <- function(reset=FALSE) {
    nm <- model_columns()
    pick <- function(id,default) if(reset) {if(default %in% nm) default else nm[1]} else shiny::isolate(input[[id]])
    for(id in c("x","y","w")) shiny::updateSelectInput(session,id,choices=nm,selected=pick(id,toupper(id)))
    shiny::updateSelectizeInput(session,"m",choices=nm,selected=if(reset) intersect("M",nm) else shiny::isolate(input$m))
    shiny::updateSelectizeInput(session,"cov",choices=nm,selected=if(reset) character() else shiny::isolate(input$cov))
  }
  shiny::observeEvent(list(engine(),measurement(),input$apply_measurement),tryCatch({send_columns(); update_choices()},error=notify_error),ignoreInit=TRUE)
  shiny::observeEvent(input$graph_ready,{
    tryCatch(send_columns(),error=notify_error); session$sendCustomMessage("cafa-graph",list(graph=graph()))
  })
  set_data <- function(d, demo_graph = NULL) {
    dataset(d)
    result(NULL); diagnostics(NULL)
    update_choices(reset = TRUE)
    send_columns()
    if (!is.null(demo_graph)) {
      send_graph(demo_graph)
    } else if (!is.null(pending_project)) {
      tryCatch({
        validate_project_graph(pending_project)
        send_graph(pending_project$graph)
        pending_project <<- NULL
        navigate("builder")
      }, error = function(e) {
        send_graph(empty_graph())
        notify_error(e)
      })
    } else send_graph(empty_graph())
  }
  import_file <- function() {
    if(is.null(input$file)) stop("\u00d6nce veri dosyas\u0131 se\u00e7in.")
    sheet <- if(grepl("^[0-9]+$",input$sheet)) as.integer(input$sheet) else input$sheet
    d <- read_data(input$file$datapath,type=tools::file_ext(input$file$name),sep=input$sep,dec=input$dec,sheet=sheet,encoding=input$encoding)
    fname <- if (is.null(input$file$name) || !nzchar(input$file$name)) "dosya" else as.character(input$file$name)
    import_info(list(name=fname,sep=input$sep,dec=input$dec,sheet=sheet,encoding=input$encoding))
    import_dirty(FALSE)
    set_data(d)
    l <- shiny::isolate(lang())
    shiny::showNotification(
      shiny::HTML(paste0(
        "<div class='cafa-toast-success' role='status'>",
        "<span class='cafa-toast-icon' aria-hidden='true'>\u2713</span>",
        "<div class='cafa-toast-body'><strong>",
        htmltools::htmlEscape(tx(l, "Veri ba\u015far\u0131yla y\u00fcklendi", "Data loaded successfully")),
        "</strong><span class='cafa-toast-file'>",
        htmltools::htmlEscape(fname),
        "</span></div></div>")),
      type = "message", duration = 4, closeButton = TRUE)
  }
  shiny::observeEvent(input$file,tryCatch(import_file(),error=notify_error))
  shiny::observeEvent(input$reimport,tryCatch(import_file(),error=notify_error))
  shiny::observeEvent(list(input$sep,input$dec,input$encoding,input$sheet),{
    if(!is.null(input$file) && !isTRUE(shiny::isolate(import_info()$demo))) import_dirty(TRUE)
  },ignoreInit=TRUE)

  load_demo <- function(mode=c("path","latent")) {
    mode <- match.arg(mode)
    set.seed(42); n <- 250; X <- stats::rnorm(n); W <- stats::rnorm(n)
    M <- .6*X+.25*X*W+stats::rnorm(n); M2 <- .3*X+.4*M+stats::rnorm(n)
    Y <- .2*X+.5*M+.2*M*W+stats::rnorm(n)
    pending_project <<- NULL
    import_info(list(name=paste0("CAfA example ",mode," (seed 42)"),demo=TRUE,mode=mode))
    import_dirty(FALSE)
    d <- data.frame(X=X,M=M,M2=M2,Y=Y,W=W)
    for(v in c("X","M","Y","W")) for(j in 1:3) d[[paste0(v,j)]] <- d[[v]] + stats::rnorm(n,sd=.4)
    syntax <- if (identical(mode,"latent")) "X =~ X1 + X2 + X3\nM =~ M1 + M2 + M3\nY =~ Y1 + Y2 + Y3\nW =~ W1 + W2 + W3" else measurement()
    set_model_controls(mode, syntax)
    set_data(d, model_graph(7L,"X","Y","M","W"))
    navigate("builder")
  }
  shiny::observeEvent(input$demo_path,load_demo("path"))
  shiny::observeEvent(input$demo_latent,load_demo("latent"))
  shiny::observeEvent(input$builder_demo_path,load_demo("path"))
  shiny::observeEvent(input$builder_demo_latent,load_demo("latent"))
  shiny::observeEvent(input$graph_state,{
    tryCatch({
      state <- input$graph_state
      if(!is.character(state) || length(state)!=1L || is.na(state) || nchar(state,type="bytes")>500000L) stop("Model \u00e7izimi \u00e7ok b\u00fcy\u00fck.")
      g <- jsonlite::fromJSON(state,simplifyVector=FALSE)
      if (!identical(graph(), g)) {
        graph(g)
        clear_run_error()
      }
    },error=notify_error)
  })
  shiny::observeEvent(input$graph_file,{
    tryCatch({
      if(is.null(dataset())) stop("Modeli y\u00fcklemeden \u00f6nce veriyi y\u00fckleyin.")
      if(input$graph_file$size>500000L) stop("Model dosyas\u0131 500 KB'den k\u00fc\u00e7\u00fck olmal\u0131.")
      g <- jsonlite::fromJSON(paste(readLines(input$graph_file$datapath,warn=FALSE,encoding="UTF-8"),collapse="\n"),simplifyVector=FALSE)
      validate_graph(g,model_columns())
      send_graph(g)
      shiny::showNotification("Model tuvale y\u00fcklendi.",type="message")
    },error=notify_error)
  })
  shiny::observeEvent(input$apply_template,{
    tryCatch({
      if(is.null(dataset())) stop("\u00d6nce veri y\u00fckleyin.")
      g <- model_graph(as.integer(input$model),input$x,input$y,input$m,input$w,input$cov)
      graph_spec(g,model_columns())
      send_graph(g)
    },error=notify_error)
  })
  shiny::observeEvent(input$project_file,{
    tryCatch({
      if(is.null(input$project_file)) return()
      path <- input$project_file$datapath
      if (!isTRUE(file.info(path)$size <= 500000L)) stop("Proje dosyas\u0131 500 KB'den k\u00fc\u00e7\u00fck olmal\u0131.")
      raw <- paste(readLines(path,warn=FALSE,encoding="UTF-8"),collapse="\n")
      proj <- jsonlite::fromJSON(raw,simplifyVector=FALSE)
      if(!is.list(proj) || !isTRUE(proj$version == 1)) stop("Proje dosyas\u0131 desteklenmiyor.")
      if (is.null(proj$engine)) proj$engine <- engine()
      if (!identical(proj$engine,"path") && !identical(proj$engine,"latent")) stop("Proje analiz motoru desteklenmiyor.")
      if (is.null(proj$measurement)) proj$measurement <- measurement()
      if (!is.character(proj$measurement) || length(proj$measurement)!=1L || is.na(proj$measurement) ||
          (!is.null(proj$graph) && !is.list(proj$graph))) stop("Proje dosyas\u0131 desteklenmiyor.")
      if(!is.null(dataset())) validate_project_graph(proj)
      set_model_controls(proj$engine,proj$measurement)
      clear_run_error()
      if(is.list(proj$options)) {
        o <- proj$options
        if(!is.null(o$boot)) shiny::updateNumericInput(session,"boot",value=o$boot)
        if(!is.null(o$conf)) shiny::updateNumericInput(session,"conf",value=o$conf)
        if(!is.null(o$seed)) shiny::updateNumericInput(session,"seed",value=o$seed)
        if(!is.null(o$ci)) shiny::updateSelectInput(session,"ci",selected=o$ci)
        if(!is.null(o$se)) shiny::updateSelectInput(session,"se",selected=o$se)
        if(!is.null(o$probe)) shiny::updateSelectInput(session,"probe",selected=o$probe)
        if(!is.null(o$center)) shiny::updateCheckboxInput(session,"center",value=isTRUE(o$center))
        if(!is.null(o$estimator)) shiny::updateSelectInput(session,"estimator",selected=o$estimator)
        if("cores" %in% names(o)) shiny::updateNumericInput(session,"cores",value=if(is.null(o$cores)) 0 else o$cores)
      }
      if(is.null(dataset()) && length(proj$graph$nodes)) {
        pending_project <<- proj
        shiny::showNotification(tx(lang(),"Proje ayarlar\u0131 y\u00fcklendi. Tuvali a\u00e7mak i\u00e7in veriyi y\u00fckleyin.","Project settings loaded. Load the data to open the canvas."),type="message")
        navigate("data")
      } else {
        pending_project <<- NULL
        if(!is.null(proj$graph)) send_graph(if(length(proj$graph$nodes)) proj$graph else empty_graph())
        shiny::showNotification("Proje y\u00fcklendi.",type="message")
        navigate("builder")
      }
    },error=notify_error)
  })
  graph_check <- shiny::reactive({
    if(is.null(dataset())) return(list(error="\u00d6nce veri y\u00fckleyin veya \u00f6rnek modeli a\u00e7\u0131n."))
    tryCatch({
      if(latent()) {
        mm <- parse_measurement(measurement())
        if(!length(mm)) stop("Gizil SEM i\u00e7in \u00f6l\u00e7\u00fcm modeli yaz\u0131n (her sat\u0131r: Yap\u0131 =~ g\u00f6sterge\u2026).",call.=FALSE)
      }
      s <- graph_spec(graph(),model_columns())
      if(latent()) {
        constructs <- c(s$x,s$m,s$y,s$w)
        mm <- parse_measurement(measurement())
        missing_mm <- setdiff(constructs, names(mm))
        if(length(missing_mm)) {
          stop(paste0("\u00d6l\u00e7\u00fcm modeli eksik yap\u0131lar: ", paste(missing_mm, collapse=", "),
                      ". X, M, Y ve W i\u00e7in \u00f6l\u00e7\u00fcm sat\u0131r\u0131 tan\u0131mlay\u0131n."), call.=FALSE)
        }
      }
      design <- if(latent()) NULL else path_design(dataset(),s,isTRUE(input$center))
      list(spec=s,design=design,error=NULL)
    },error=function(e) list(error=conditionMessage(e)))
  })
  analysis_options <- shiny::reactive(list(boot=input$boot,conf=input$conf,seed=input$seed,se=input$se,center=isTRUE(input$center),probe=input$probe,ci=input$ci,estimator=if(is.null(input$estimator)) "ML" else input$estimator,
                                          cores=if(isTRUE(input$cores>=1)) as.integer(input$cores) else NULL))
  is_stale <- shiny::reactive({
    r <- result(); if(is.null(r)) return(FALSE)
    relevant <- function(o) if(latent()) o[c("boot","conf","seed","ci","cores","estimator")] else o[c("boot","conf","seed","se","center","probe","ci")]
    !identical(latent(),identical(r$engine,"latent")) || (latent() && !identical(measurement(),r$measurement)) ||
      !identical(graph_check()$spec,r$spec) || !identical(relevant(analysis_options()),relevant(r$options))
  })
  shiny::observe({
    checked <- graph_check()
    enabled <- is.null(checked$error) && !is.null(dataset()) && !isTRUE(import_dirty())
    session$sendCustomMessage("cafa-run-enabled", list(enabled = isTRUE(enabled)))
  })
  set_analysis_busy <- function(busy) {
    session$sendCustomMessage("cafa-analysis-busy", list(busy = isTRUE(busy)))
  }
  perform_run <- function() {
    set_analysis_busy(TRUE)
    on.exit(set_analysis_busy(FALSE), add = TRUE)
    tryCatch({
      clear_run_error()
      if(is.null(dataset())) stop("\u00d6nce veri y\u00fckleyin veya \u00f6rnek modeli a\u00e7\u0131n.", call.=FALSE)
      if(isTRUE(import_dirty())) stop("\u0130\u00e7e aktarma ayarlar\u0131 de\u011fi\u015fti; \u00f6nce \u0130\u00e7e aktarmay\u0131 uygula d\u00fc\u011fmesine bas\u0131n.")
      checked <- graph_check(); if(!is.null(checked$error)) stop(checked$error,call.=FALSE)
      opts <- analysis_options()
      shiny::withProgress(message=if(latent()) "Gizil model ve bootstrap hesaplan\u0131yor\u2026" else "Model ve bootstrap hesaplan\u0131yor\u2026",value=.3,{
        r <- tryCatch(
          do.call(run_analysis, c(list(data = dataset(), graph = graph(), latent = latent(), measurement = measurement()), opts)),
          error = function(e) stop(conditionMessage(e), call. = FALSE)
        )
      })
      r$options <- opts; r$graph <- graph(); r$import <- import_info()
      diagram_serial <<- diagram_serial+1L
      r$diagram_id <- as.character(diagram_serial)
      result(r)
      shiny::updateSelectInput(session,"moderated_path",choices=names(r$moderation))
      shiny::showNotification(tx(lang(),"Analiz tamamland\u0131. \u0130statistiksel \u00e7\u0131kt\u0131 a\u00e7\u0131l\u0131yor.",
        "Analysis complete. Opening statistical output."), type = "message", duration = 4)
      navigate("results")
    },error=notify_error)
  }
  shiny::observeEvent(input$run,perform_run())
  shiny::observeEvent(input$rerun_stale,perform_run())
  shiny::observeEvent(input$goto_results,navigate("results"))
  perform_diagnostics <- function() {
    tryCatch({
      if(latent()) stop("Gizil modellerin y\u00fckleri, uyum indeksleri ve varyanslar\u0131 analiz sonu\u00e7lar\u0131nda sunulur; OLS tan\u0131lar\u0131 yaln\u0131zca g\u00f6zlenen modeller i\u00e7indir.")
      checked <- graph_check(); if(!is.null(checked$error)) stop(checked$error,call.=FALSE)
      d <- model_diagnostics(dataset(),graph(),center=isTRUE(input$center))
      diagnostics(d)
      shiny::updateSelectInput(session,"equation",choices=stats::setNames(names(d$fits),d$summary$Denklem))
      navigate("assumptions")
    },error=notify_error)
  }
  shiny::observeEvent(input$diagnose,perform_diagnostics())
  shiny::observeEvent(input$diagnose_again,perform_diagnostics())
  shiny::observeEvent(input$goto_hc3,{
    shiny::updateSelectInput(session,"se",selected="hc3")
    navigate("settings")
    shiny::showNotification("Standart hata HC3 olarak ayarland\u0131. Analizi yeniden \u00e7al\u0131\u015ft\u0131r\u0131n.",type="message")
  })

  output$metrics <- shiny::renderUI({
    shiny::req(dataset())
    metric <- function(value,label) shiny::div(class="metric",shiny::tags$b(value),shiny::span(label))
    shiny::div(class="metric-row",metric(nrow(dataset()),"G\u00f6zlem"),metric(ncol(dataset()),"De\u011fi\u015fken"),metric(sum(is.na(dataset())),"Eksik h\u00fccre"),metric(sum(vapply(dataset(),is.numeric,logical(1))),"Say\u0131sal de\u011fi\u015fken"))
  })
  output$import_state <- shiny::renderUI({
    if(!isTRUE(import_dirty())) return(NULL)
    shiny::div(class="cafa-notice cafa-warning","\u0130\u00e7e aktarma ayarlar\u0131 de\u011fi\u015fti. \u00d6nizleme eski kalabilir \u2014 \u0130\u00e7e aktarmay\u0131 uygula d\u00fc\u011fmesine bas\u0131n.",
      shiny::actionButton("reimport_banner","\u015eimdi uygula",class="btn-primary",style="margin-top:8px"))
  })
  shiny::observeEvent(input$reimport_banner,tryCatch(import_file(),error=notify_error))
  output$preview <- shiny::renderTable({
    d <- utils::head(shiny::req(dataset()), 15)
    for (nm in names(d)) {
      if (is.numeric(d[[nm]])) d[[nm]] <- round(as.numeric(d[[nm]]), 3)
    }
    d
  }, striped = TRUE, hover = TRUE, bordered = FALSE, digits = 3, rownames = FALSE,
     class = "table table-striped table-hover cafa-table preview-table")
  output$missing <- shiny::renderTable({
    shiny::req(dataset())
    data.frame(
      Degisken = names(dataset()),
      Tur = vapply(dataset(), function(v) class(v)[1], character(1)),
      Eksik = vapply(dataset(), function(v) sum(is.na(v)), integer(1)))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, rownames = FALSE,
     class = "table table-striped table-hover cafa-table preview-table")
  output$template_preview <- shiny::renderUI({
    lab <- switch(as.character(input$model),
      "4"="X \u2192 M1,M2\u2026 ve her M \u2192 Y (+ do\u011frudan X \u2192 Y)",
      "6"="X \u2192 M1 \u2192 M2 \u2192 \u2026 \u2192 Y (seri)",
      "1"="X \u2192 Y; W bu yolu d\u00fczenler",
      "7"="X \u2192 M \u2192 Y; W, X \u2192 M yolunu d\u00fczenler",
      "14"="X \u2192 M \u2192 Y; W, M \u2192 Y yolunu d\u00fczenler",
      "58"="W hem X \u2192 M hem M \u2192 Y yollar\u0131n\u0131 d\u00fczenler",
      "8"="W, X \u2192 M ve X \u2192 Y yollar\u0131n\u0131 d\u00fczenler",
      "15"="W, M \u2192 Y ve X \u2192 Y yollar\u0131n\u0131 d\u00fczenler",
      "59"="W t\u00fcm yollar\u0131 d\u00fczenler",
      "")
    shiny::p(class="template-preview",lab)
  })
  output$builder_alert <- shiny::renderUI({
    l <- lang()
    re <- run_error()
    if (!is.null(re)) return(validation_alert(re$message, re$tip, "error"))
    if (isTRUE(import_dirty())) {
      return(validation_alert(
        tx(l, "\u0130\u00e7e aktarma ayarlar\u0131 de\u011fi\u015fti; \u00f6nizleme eski kalabilir.", "Import settings changed; the preview may be stale."),
        tx(l, "\u0130\u00e7e aktarmay\u0131 uygula d\u00fc\u011fmesine bas\u0131n.", "Press Apply re-import."),
        "warning"))
    }
    NULL
  })
  output$graph_status <- shiny::renderUI({
    checked <- graph_check(); l <- lang()
    if (!is.null(checked$error)) {
      return(shiny::div(
        validation_alert(checked$error, error_guidance(checked$error, l), "error"),
        shiny::p(class = "cafa-hint",
          "1\u20135 X, 1\u20135 Y, istedi\u011finiz kadar arac\u0131 ve en fazla bir W ile d\u00f6ng\u00fcs\u00fcz her model analiz edilebilir.")))
    }
    s <- checked$spec
    kind <- c(
      regression = tx(l, "Regresyon", "Regression"),
      mediation = tx(l, "Arac\u0131l\u0131k", "Mediation"),
      moderation = tx(l, "D\u00fczenleyicilik", "Moderation"),
      conditional = tx(l, "Ko\u015fullu arac\u0131l\u0131k", "Conditional mediation")
    )[[s$kind]]
    indirect <- sum(lengths(s$paths) > 1L)
    meta <- paste0(
      if (!is.na(s$model)) paste0(tx(l, "\u015eablon", "Template"), " ", s$model, " \u00b7 "),
      indirect, " ", tx(l, "dolayl\u0131 yol", "indirect paths"),
      if (!is.null(checked$design)) paste0(
        " \u00b7 N = ", nrow(checked$design$D),
        if (checked$design$omitted) paste0(
          " (", checked$design$omitted, " ",
          tx(l, "sat\u0131r eksik veri nedeniyle d\u0131\u015far\u0131da", "rows omitted for missing data"), ")")))
    shiny::div(class = "model-ready",
      shiny::div(class = "eyebrow", tx(l, "Model haz\u0131r", "Model ready")),
      shiny::div(class = "status-title", kind),
      shiny::p(class = "cafa-hint", meta),
      if (!is.null(checked$design)) {
        shiny::tags$ul(class = "path-list", lapply(checked$design$eqs, function(eq) shiny::tags$li(equation_text(eq))))
      } else {
        shiny::p(class = "cafa-hint",
          tx(l, "G\u00f6sterge do\u011frulamas\u0131 ve yak\u0131nsama kontrol\u00fc analiz s\u0131ras\u0131nda yap\u0131l\u0131r.",
             "Indicators and convergence are checked during estimation."))
      },
      shiny::div(class = "model-auto-note", role = "note",
        shiny::span(class = "model-auto-note-icon", "i", `aria-hidden` = "true"),
        shiny::span(
          tx(l, "W'nin ana etkisi, etkile\u015fimler ve kovaryatlar denklemlere otomatik eklenir.",
             "The main effect of W, interactions and covariates are added to the equations automatically."))))
  })
  output$plan_summary <- shiny::renderUI({
    checked <- graph_check(); l <- lang()
    if(!is.null(checked$error)) return(shiny::p(class="cafa-hint",tx(l,"\u00d6nce tuvaldeki uyar\u0131y\u0131 giderin.","Resolve the canvas warning first.")))
    shiny::div(class="plan-box plan-status-card",
      shiny::div(class="plan-status-head",
        shiny::span(class="plan-status-icon","i",`aria-hidden`="true"),
        shiny::span(class="eyebrow",tx(l,"\u00c7al\u0131\u015ft\u0131rmadan \u00f6nce","Before you run"))),
      shiny::tags$ul(lapply(plan_summary_lines(checked$spec,l),shiny::tags$li)))
  })
  output$run_summary <- shiny::renderUI({
    l <- lang()
    shiny::p(class="run-settings-meta",paste0(input$boot," bootstrap \u00b7 %",input$conf," ",tx(l,"g\u00fcven","confidence")," \u00b7 ",
      if(latent()) paste0(input$estimator," / lavaan \u00b7 ",bootstrap_cores(analysis_options()$cores,if(isTRUE(input$boot>=1)) input$boot else 0)," ",tx(l,"\u00e7ekirdek","cores")) else if(identical(input$se,"hc3")) "OLS + HC3" else "OLS"))
  })
  output$n_notice <- shiny::renderUI({
    checked <- graph_check(); if(!is.null(checked$error) || is.null(checked$design)) return(NULL)
    note <- sample_size_notice(nrow(checked$design$D),checked$design$omitted,lang())
    if(is.null(note)) return(NULL)
    shiny::div(class="cafa-notice cafa-warning",note)
  })
  output$sidebar_data_badge <- shiny::renderUI({
    d <- dataset(); l <- lang()
    if(is.null(d)) return(shiny::div(class="sidebar-badge muted",tx(l,"Veri y\u00fcklenmedi","No data loaded")))
    eng <- if(latent()) tx(l,"Gizil SEM","Latent SEM") else tx(l,"Yol analizi","Path analysis")
    shiny::div(class="sidebar-badge",
      shiny::tags$span(paste0("N = ", nrow(d))),
      shiny::tags$span(paste(ncol(d),tx(l,"de\u011fi\u015fken","variables"))),
      shiny::tags$span(eng))
  })
  output$has_results <- shiny::reactive(!is.null(result()))
  shiny::outputOptions(output, "has_results", suspendWhenHidden = FALSE)
  output$has_diagnostics <- shiny::reactive(!is.null(diagnostics()))
  shiny::outputOptions(output, "has_diagnostics", suspendWhenHidden = FALSE)
  result_banner <- function(btn_id, empty_icon = "chart") {
    l <- lang()
    if (is.null(result())) {
      return(empty_state_card(
        title = tx(l, "Hen\u00fcz Analiz Yap\u0131lmad\u0131", "No analysis yet"),
        subtitle = tx(l,
          "L\u00fctfen Model Kurucu sekmesinden modelinizi \u00e7izip Analizi \u00e7al\u0131\u015ft\u0131r\u0131n.",
          "Draw your model on the Model builder tab, then run the analysis."),
        icon = empty_icon,
        page = "builder",
        cta_label = tx(l, "Model kurucuya git", "Go to model builder"),
        lang = l))
    }
    if (is_stale()) shiny::div(class = "cafa-notice cafa-warning",
      shiny::tags$strong(tx(l, "Sonu\u00e7lar g\u00fcncel de\u011fil.", "Results are out of date.")),
      tx(l, " Model veya ayarlar de\u011fi\u015fti; a\u015fa\u011f\u0131daki \u00e7\u0131kt\u0131 \u00f6nceki analize aittir.",
         " The model or settings changed; the output below belongs to the previous analysis."),
      shiny::div(style = "margin-top:10px",
        shiny::actionButton(btn_id, tx(l, "\u015eimdi yeniden \u00e7al\u0131\u015ft\u0131r", "Re-run now"), class = "btn-primary")))
    else shiny::div(class = "cafa-notice cafa-success",
      tx(l, "Analiz tamamland\u0131. \u00c7\u0131kt\u0131 ve ayarlar mevcut modele aittir.",
         "Analysis complete. Output and settings match the current model."))
  }
  output$result_state <- shiny::renderUI(result_banner("rerun_stale", "chart"))
  output$summary_state <- shiny::renderUI({
    if (!is.null(result()) && !is_stale()) return(NULL)
    result_banner("rerun_stale_summary", "doc")
  })
  shiny::observeEvent(input$rerun_stale_summary,perform_run())
  output$interpretation <- shiny::renderUI({
    r <- result(); l <- lang()
    if (is.null(r)) return(NULL)
    summary <- tryCatch(generate_summary_findings(r, l), error = function(e) NULL)
    if(is.null(summary)) {
      return(validation_alert(
        tx(l, "\u00d6zet \u00fcretilemedi.", "Summary could not be produced."),
        tx(l, "\u0130statistiksel \u00e7\u0131kt\u0131 tablolar\u0131n\u0131 kontrol edin.", "Check the statistical output tables."),
        "error"))
    }
    prose <- function(paras) shiny::div(class = "interpret-prose", lapply(paras, shiny::tags$p))
    shiny::div(class = "summary-findings",
      shiny::div(class = "summary-grid",
        app_card(tx(l, "Bilimsel \u00f6zet (APA)", "Scientific summary (APA)"),
          subtitle = tx(l, "Yay\u0131na haz\u0131r yap\u0131land\u0131r\u0131lm\u0131\u015f metin", "Publication-ready structured text"),
          prose(summary$scientific)),
        app_card(tx(l, "Sade \u00f6zet", "Plain-language summary"),
          subtitle = tx(l, "Ger\u00e7ek hayatta ne anlama geliyor?", "What does this mean in practice?"),
          prose(summary$plain))),
      shiny::p(class = "summary-source", summary$source))
  })
  output$diag_state <- shiny::renderUI({
    l <- lang()
    if (is.null(diagnostics())) {
      return(empty_state_card(
        title = tx(l, "Hen\u00fcz Tan\u0131 Yok", "No diagnostics yet"),
        subtitle = tx(l,
          "Model Kurucu\u2019da modeli \u00e7izin, ard\u0131ndan Varsay\u0131mlar\u0131 incele ile OLS tan\u0131lar\u0131n\u0131 \u00fcretin.",
          "Draw the model in Model builder, then generate OLS diagnostics with Inspect assumptions."),
        icon = "check",
        page = "builder",
        cta_label = tx(l, "Model kurucuya git", "Go to model builder"),
        lang = l))
    }
    if (!identical(graph_check()$spec, diagnostics()$spec) || !identical(isTRUE(input$center), diagnostics()$center)) {
      shiny::div(class = "cafa-notice cafa-warning",
        tx(l, "\u00c7izim veya merkezleme ayar\u0131 de\u011fi\u015fti. Tan\u0131lar\u0131 yenileyin.",
           "The drawing or centering setting changed. Refresh the diagnostics."))
    } else {
      shiny::div(class = "cafa-notice",
        tx(l, "Tan\u0131lar tuvaldeki modele aittir. Tasar\u0131mla ilgili ko\u015fullar\u0131 ayr\u0131ca de\u011ferlendirin.",
           "Diagnostics match the canvas model. Evaluate design assumptions separately."))
    }
  })
  output$diag_actions <- shiny::renderUI({
    d <- diagnostics(); if(is.null(d) || is.null(d$summary)) return(NULL)
    bp <- suppressWarnings(as.numeric(d$summary$BP_LM_p))
    if(!length(bp) || all(is.na(bp)) || !any(bp < 0.05, na.rm=TRUE)) return(NULL)
    shiny::div(class="cafa-notice cafa-warning","En az bir denklemde BP LM anlaml\u0131 (p < .05): de\u011fi\u015fen varyans i\u015fareti. HC3 standart hatalar\u0131 deneyebilirsiniz.",
      shiny::div(style="margin-top:8px",shiny::actionButton("goto_hc3_banner","HC3 ayar\u0131na git",class="btn-primary")))
  })
  shiny::observeEvent(input$goto_hc3_banner,{
    shiny::updateSelectInput(session,"se",selected="hc3"); navigate("settings")
  })
  output$results <- shiny::renderUI({
    r <- result(); if (is.null(r)) return(NULL)
    l <- lang()
    shiny::tagList(
      app_card(tx(l,"Yol diyagram\u0131","Path diagram"),subtitle=tx(l,"Standartla\u015ft\u0131r\u0131lmam\u0131\u015f katsay\u0131lar \u00b7 * p < .05, ** p < .01, *** p < .001","Unstandardized coefficients \u00b7 * p < .05, ** p < .01, *** p < .001"),
        shiny::div(class="diagram-frame",`data-diagram-id`=r$diagram_id,shiny::HTML(result_svg(r$graph,r))),
        shiny::tags$ul(class="result-notes",lapply(result_notes(r,l),shiny::tags$li))),
      lapply(result_sections(r,l),function(sec) app_card(sec$title,if(!is.null(sec$table)) shiny::div(class="table-scroll",html_table(sec$table,sec$sig)),if(!is.null(sec$note)) shiny::p(class="cafa-hint",sec$note))))
  })
  output$has_moderation <- shiny::reactive(!is.null(result()) && length(result()$moderation)>0L)
  shiny::outputOptions(output,"has_moderation",suspendWhenHidden=FALSE)
  output$moderation_plot <- shiny::renderPlot({
    r <- shiny::req(result()); m <- r$moderation[[shiny::req(input$moderated_path)]]; shiny::req(m)
    plot_moderation(m,input$moderated_path,r$settings$conf,lang())
  },res=110)
  output$analysis_info <- shiny::renderUI({
    r <- result(); if (is.null(r)) return(NULL)
    l <- lang(); s <- r$settings
    nz <- function(x, fallback) if (is.null(x) || (length(x) == 1L && is.na(x))) fallback else x
    rows <- list(
      c(tx(l, "Motor", "Engine"), if (identical(r$engine, "latent")) tx(l, "Tam Gizil Model", "Full latent SEM") else tx(l, "G\u00f6zlenen yol analizi", "Observed path analysis")),
      c("N", as.character(r$n)),
      c(tx(l, "Eksik nedeniyle \u00e7\u0131kan", "Omitted for missing"), as.character(nz(r$omitted, 0L))),
      c("Bootstrap", as.character(nz(s$boot, "\u2014"))),
      c(tx(l, "G\u00fcven (%)", "Confidence (%)"), as.character(nz(s$conf, "\u2014"))),
      c(tx(l, "GA t\u00fcr\u00fc", "CI type"), if (identical(s$ci, "bc")) tx(l, "Yanl\u0131l\u0131k d\u00fczeltilmi\u015f", "Bias-corrected") else tx(l, "Y\u00fczdelik", "Percentile")),
      c(tx(l, "Zaman", "Time"), format(r$timestamp))
    )
    if (!identical(r$engine, "latent")) {
      rows <- c(rows, list(c(tx(l, "Standart hata", "Standard error"), if (identical(s$se, "hc3")) "HC3" else "OLS")))
    } else {
      rows <- c(rows, list(c(tx(l, "Kestirim", "Estimator"), as.character(nz(s$estimator, "ML")))))
    }
    shiny::tagList(
      shiny::tags$ul(class = "analysis-info-list",
        lapply(rows, function(row) shiny::tags$li(shiny::tags$strong(paste0(row[[1]], ": ")), row[[2]]))),
      if (!is.null(r$syntax) && nzchar(r$syntax)) shiny::tagList(
        shiny::h5(tx(l, "lavaan s\u00f6zdizimi", "lavaan syntax")),
        shiny::pre(class = "analysis-info-syntax", r$syntax))
    )
  })
  output$syntax_preview <- shiny::renderText({
    r <- result(); if (is.null(r)) return("")
    paste(analysis_script(r), collapse = "\n")
  })
  output$diag_table <- shiny::renderUI({
    d <- diagnostics(); if (is.null(d)) return(NULL)
    diag_summary_table(d$summary, lang())
  })
  output$diag_plot <- shiny::renderPlot({
    d <- diagnostics(); shiny::req(d, input$equation)
    fit <- d$fits[[input$equation]]; shiny::req(fit)
    old <- graphics::par(mfrow = c(2, 2)); on.exit(graphics::par(old))
    graphics::plot(fit, which = c(1, 2, 3, 4))
  })
  output$project_save <- shiny::downloadHandler(filename=function() paste0("CAfA-project-",Sys.Date(),".json"),content=function(file) {
    proj <- list(version=1L,engine=if(latent()) "latent" else "path",measurement=measurement(),options=analysis_options(),graph=graph(),saved=format(Sys.time(),tz="UTC"))
    writeLines(enc2utf8(jsonlite::toJSON(proj,auto_unbox=TRUE,pretty=TRUE,null="null",digits=NA)),file,useBytes=TRUE)
  })
  output$syntax <- shiny::downloadHandler(filename=function() paste0("CAfA-analysis-",Sys.Date(),".R"),content=function(file) {shiny::req(result());writeLines(enc2utf8(analysis_script(result())),file,useBytes=TRUE)})
  output$diagram <- shiny::downloadHandler(filename=function() paste0("CAfA-diagram-",Sys.Date(),".svg"),content=function(file) {r <- shiny::req(result());writeLines(enc2utf8(result_svg(r$graph,r)),file,useBytes=TRUE)})
  diagram_png <- function(file, r) {
    payload <- input$diagram_png
    png <- if(is.list(payload) && identical(payload$id,r$diagram_id)) payload$image else NULL
    if(!is.character(png) || length(png)!=1L || !startsWith(png,"data:image/png;base64,")) stop(tx(lang(),
      "Diyagram g\u00f6r\u00fcnt\u00fcs\u00fc hen\u00fcz haz\u0131r de\u011fil; birka\u00e7 saniye sonra yeniden deneyin veya SVG indirin.",
      "The diagram image is still rendering. Try again in a few seconds or download the SVG."),call.=FALSE)
    writeBin(jsonlite::base64_dec(sub("^data:image/png;base64,","",png)),file)
  }
  output$diagram_png <- shiny::downloadHandler(filename=function() paste0("CAfA-diagram-",Sys.Date(),".png"),
    content=function(file) diagram_png(file,shiny::req(result())))
  output$word <- shiny::downloadHandler(filename=function() paste0("CAfA-",Sys.Date(),".docx"),content=function(file) {
    r <- shiny::req(result())
    image <- tempfile(fileext=".png"); on.exit(unlink(image),add=TRUE)
    result_docx(r,file,lang(),image=if(isTRUE(tryCatch({diagram_png(image,r);TRUE},error=function(e) FALSE))) image)
  })
  output$report <- shiny::downloadHandler(filename=function() paste0("CAfA-",Sys.Date(),".txt"),content=function(file) {
    r <- shiny::req(result())
    writeLines(enc2utf8(c(format_result(r,lang()),"",interpret_result_lines(r,lang()),"",paste("Data:",paste(utils::capture.output(utils::str(r$import,give.attr=FALSE,no.list=TRUE)),collapse=" ")),"",analysis_script(r))),file,useBytes=TRUE)
  })
}
