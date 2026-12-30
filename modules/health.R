# Data checks and reversible cleaning. All state lives inside the upload session.
nx_profile <- function(d) {
  rows <- lapply(names(d), function(key) {
    x <- d[[key]]
    ok <- !is.na(x)
    if (is.numeric(x)) ok <- is.finite(x)
    if (is.character(x) || is.factor(x)) ok <- ok & nzchar(trimws(as.character(x)))
    v <- x[ok]
    k <- length(unique(v))
    flags <- NA_integer_
    if (is.numeric(v) && length(v) >= 4) {
      q <- quantile(v,c(.25,.75),names=FALSE)
      flags <- sum(v < q[1]-1.5*diff(q) | v > q[2]+1.5*diff(q))
    }
    note <- if (!k) "No usable values" else if (k==1) "Constant" else
      if (k==length(v) && (is.character(v) || is.factor(v))) "Possible ID" else
      if (any(!ok)) "Review gaps" else if (isTRUE(flags>0)) "Check extremes" else "—"
    data.frame(Column=key, Type=class(x)[1], Missing=sum(is.na(x)),
      Other=sum(!ok & !is.na(x)), Distinct=k, Extremes=flags, Review=note)
  })
  do.call(rbind,rows)
}

nx_clean <- function(d, trim=FALSE, groups=character(), dedup=FALSE,
                     missing="keep", columns=character()) {
  if (!all(c(groups,columns) %in% names(d))) stop("Choose columns from this dataset.")
  if (trim) for (key in names(d)) {
    x <- d[[key]]
    if (is.character(x) || is.factor(x)) {
      x <- trimws(as.character(x))
      x[x==""] <- NA_character_
      d[[key]] <- x
    }
  }
  for (key in groups) d[[key]] <- factor(d[[key]])
  duplicates <- if (dedup) duplicated(d) else rep(FALSE,nrow(d))
  d <- d[!duplicates,,drop=FALSE]
  removed <- filled <- 0L
  if (missing!="keep") {
    if (!length(columns)) stop("Select the columns to check for missing values.")
    if (missing=="drop") {
      keep <- complete.cases(d[columns])
      removed <- sum(!keep)
      d <- d[keep,,drop=FALSE]
    } else {
      for (key in columns) {
        x <- d[[key]]
        if (!is.numeric(x) || !any(is.finite(x)))
          stop(paste("Choose a numeric column with observed values instead of",key))
        filled <- filled + sum(is.na(x))
        x[is.na(x)] <- if (missing=="mean") mean(x[is.finite(x)]) else median(x[is.finite(x)])
        d[[key]] <- x
      }
    }
  }
  if (!nrow(d)) stop("This would remove every row. Choose fewer columns or keep missing values.")
  list(data=d, message=sprintf("%d repeated rows removed · %d incomplete rows removed · %d cells filled",
    sum(duplicates), removed, filled))
}

healthUI <- function(id) {
  ns <- NS(id)
  div(class="nx-dashboard",
    div(class="nx-muted","WORKSPACE / DATA PREPARATION"), h2("Data Health Centre"),
    uiOutput(ns("state")),
    conditionalPanel("output.has_data", ns=ns,
      uiOutput(ns("metrics")),
      div(class="nx-card", h4("Column review"),
        p("Other counts blank text and infinite numbers. Extremes fall outside the 1.5 × IQR fences for numeric columns with at least four values. Check flagged entries before changing anything."),
        DT::DTOutput(ns("profile"))),
      div(class="nx-card", h4("Clean a working copy"),
        p("Changes start from the active data. Switching data sources resets this working copy."),
        fluidRow(column(6,
          checkboxInput(ns("trim"),"Trim spaces and treat empty text as missing",FALSE),
          selectizeInput(ns("groups"),"Treat codes as categories",NULL,multiple=TRUE),
          checkboxInput(ns("dedup"),"Keep only the first copy of identical rows",FALSE),
          helpText("Identical measurements can be genuine repeats. Check before removing them.")),
          column(6,selectInput(ns("missing"),"Missing values",c("Leave unchanged"="keep",
            "Remove rows with gaps in selected columns"="drop","Fill with column median"="median",
            "Fill with column mean"="mean")),
            conditionalPanel("input.missing != 'keep'",ns=ns,
              selectizeInput(ns("columns"),"Columns to check",NULL,multiple=TRUE),
              helpText("Removing rows may bias results. Filling values reduces variability and can distort inference. Use with care.")))),
        div(class="nx-actions", actionButton(ns("preview"),"Preview changes",class="btn-primary"),
          actionButton(ns("restore"),"Restore original"),downloadButton(ns("clean_csv"),"Download active CSV")))))
}

healthServer <- function(input,output,session,original) {
  ns <- session$ns
  active <- reactiveVal(NULL)
  pending <- reactiveVal(NULL)
  log <- reactiveVal(character())
  observeEvent(original(), {
    active(NULL); log(character())
    if (!is.null(pending())) removeModal()
    pending(NULL)
  },ignoreNULL=FALSE,priority=500)
  current <- reactive({
    d <- original()
    if (is.null(active())) d else active()
  })
  output$has_data <- reactive(!is.null(current()))
  outputOptions(output,"has_data",suspendWhenHidden=FALSE)
  output$state <- renderUI({
    d <- current()
    if (is.null(d)) return(div(class="nx-card",p("Choose a file or demo in Upload & Summary to start.")))
    div(class="nx-note",strong(if(length(log())) "Working copy" else "Original data"),
      p(sprintf("%d of %d rows active. Every analysis uses this version.",nrow(d),nrow(original()))),
      if(length(log())) tags$details(tags$summary("Changes applied"),tags$ol(lapply(log(),tags$li))))
  })
  profile <- reactive(nx_profile(req(current())))
  output$profile <- DT::renderDT({
    DT::datatable(profile(),rownames=FALSE,options=list(scrollX=TRUE,pageLength=8))
  })
  output$metrics <- renderUI({
    d <- req(current()); info <- profile()
    card <- function(title,n) div(class="nx-card nx-metric",div(class="nx-muted",title),div(class="nx-value",n))
    div(class="nx-grid",card("Missing cells",sum(info$Missing)),
      card("Repeated rows",sum(duplicated(d))),card("Constant or empty columns",sum(info$Distinct<2)))
  })
  observeEvent(current(),{
    d <- current()
    updateSelectizeInput(session,"groups",choices=names(d),selected=character())
    updateCheckboxInput(session,"trim",value=FALSE)
    updateCheckboxInput(session,"dedup",value=FALSE)
    updateSelectInput(session,"missing",selected="keep")
  })
  observe({
    d <- req(current())
    keys <- if (identical(input$missing,"drop")) names(d) else
      setdiff(names(d)[vapply(d,is.numeric,logical(1))],input$groups)
    updateSelectizeInput(session,"columns",choices=keys,selected=character())
  })
  observeEvent(input$preview,{
    d <- req(current())
    p <- tryCatch(nx_clean(d,input$trim,input$groups,input$dedup,input$missing,input$columns),
      error=function(e) {showNotification(conditionMessage(e),type="warning"); NULL})
    if (is.null(p)) return()
    if (identical(p$data,d)) return(showNotification("These settings leave the data unchanged."))
    p$message <- paste(c(if(input$trim) "Trimmed text",
      if(length(input$groups)) paste("Categories",paste(input$groups,collapse=", ")),
      if(input$missing!="keep") paste(input$missing,paste(input$columns,collapse=", ")),p$message),collapse=" · ")
    pending(p)
    showModal(modalDialog(title="Review changes",size="l",p(p$message),
      strong(sprintf("Rows %d → %d   |   Missing cells %d → %d",nrow(d),nrow(p$data),sum(is.na(d)),sum(is.na(p$data)))),
      p("First six rows after cleaning"),div(style="overflow:auto",tableOutput(ns("sample"))),
      footer=tagList(actionButton(ns("cancel"),"Cancel"),actionButton(ns("apply"),"Apply to all tabs",class="btn-primary"))))
  })
  output$sample <- renderTable(head(req(pending())$data),striped=TRUE)
  observeEvent(input$cancel,{pending(NULL);removeModal()})
  observeEvent(input$apply,{
    p <- req(pending())
    active(p$data); log(c(log(),p$message)); pending(NULL); removeModal()
    showNotification("Working copy updated across all tabs.")
  })
  observeEvent(input$restore,{
    active(NULL); pending(NULL); log(character())
    showNotification("Original data restored.")
  })
  output$clean_csv <- downloadHandler(function() paste0("NEXORA_data_",Sys.Date(),".csv"),
    function(file) readr::write_csv(req(current()),file,na=""))
  current
}
