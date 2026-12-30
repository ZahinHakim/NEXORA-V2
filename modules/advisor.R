# Rule-based guidance. Recommendations depend on the question and selected columns.
nx_groups <- function(d) names(d)[vapply(d,function(x) {
  if (!is.character(x) && !is.factor(x)) return(FALSE)
  x <- x[!is.na(x)]
  length(unique(x))>=2 && anyDuplicated(x)>0
},logical(1))]

nx_advise <- function(d,goal,v,group=NULL) {
  fail <- function(msg) list(reason=msg)
  if (!length(v) || !all(v %in% names(d)) || anyDuplicated(v) ||
      !all(vapply(d[v],is.numeric,logical(1)))) return(fail("Choose numeric outcomes."))
  y <- as.matrix(d[v]); keep <- rowSums(!is.finite(y))==0
  p <- length(v)
  if (goal=="groups") {
    if (length(group)!=1 || !group %in% nx_groups(d))
      return(fail("Choose a category with repeated groups. Convert numeric group codes in Data Health Centre first."))
    g <- as.character(d[[group]])
    if (any(!is.na(g) & trimws(g)=="")) return(fail("Trim blank group labels in Data Health Centre first."))
    keep <- keep & !is.na(g)
    sizes <- table(g[keep]); k <- length(sizes)
    if (k!=length(unique(na.omit(g))) || k<2 || any(sizes<2))
      return(fail("Each group needs at least two complete rows. Check the selected columns for gaps."))
    if (p==1 && k>2) return(fail("The two-sample t-test only compares two groups. Use a box plot to explore these groups. MANOVA needs multiple meaningful outcomes."))
    if (nrow(y[keep,,drop=FALSE])-k < p) return(fail("Too few complete rows for this many groups and outcomes."))
    id <- if (p==1) "t2" else if (k==2) "h2" else "manova"
    why <- sprintf("You selected %d outcome(s) across %d independent groups. Confirm that each observation is independent.",p,k)
    z <- y[keep,,drop=FALSE]
    for (j in seq_len(p)) z[,j] <- z[,j]-ave(z[,j],g[keep],FUN=mean)
  } else {
    z <- y[keep,,drop=FALSE]
    if (goal=="relation") {
      if (p!=2) return(fail("Choose two different numeric columns, predictor first and response second."))
      if (sum(keep)<3) return(fail("At least three complete pairs are required."))
      id <- "reg"; why <- paste("Explore how",v[2],"varies with",v[1],". Check the scatter plot for a linear trend.")
    } else {
      if (sum(keep)<=p) return(fail("You need more complete rows than outcomes."))
      id <- if (p==1) "t1" else "h1"
      why <- "Compare the selected means with targets you specify. Enter a meaningful reference for each outcome."
    }
  }
  if (any(apply(z,2,sd)==0)) return(fail("There is no variation in at least one outcome within this comparison."))
  if (p>1 && id!="reg" && qr(scale(z))$rank<p)
    return(fail("Some outcomes repeat the same information. Remove a dependent column."))
  title <- switch(id,t1="One-sample t-test",t2="Independent two-sample t-test",
    h1="One-sample Hotelling’s T²",h2="Two-sample Hotelling’s T²",manova="One-way MANOVA",
    reg="Regression & Correlation")
  list(id=id,title=title,why=why,v=v,group=if(goal=="groups") group else NULL,n=sum(keep))
}

advisorUI <- function() {
  div(class="nx-dashboard",div(class="nx-muted","WORKSPACE / GUIDANCE"),
    h2("Smart Analysis Advisor"),p("Choose a question. NEXORA will check the available data and suggest a starting point."),
    fluidRow(column(5,div(class="nx-card",h4("What is your goal?"),
      radioButtons("goal",NULL,c("Compare averages with target values"="reference",
        "Compare independent groups"="groups","Explore a relationship"="relation")),
      uiOutput("advisor_fields"))),
      column(7,div(class="nx-card",uiOutput("advice"),
        div(class="nx-actions",actionButton("advisor_health","Review data health"),
          actionButton("advisor_upload","Upload or try a demo"))))))
}

advisorServer <- function(input,output,session,data) {
  navigate <- function(tab) updateNavbarPage(session,"nav_bar",selected=tab)
  observeEvent(input$advisor_health,navigate("Data Health Centre"))
  observeEvent(input$advisor_upload,navigate("Upload & Summary"))
  output$advisor_fields <- renderUI({
    d <- req(data()); goal <- req(input$goal)
    nums <- names(d)[vapply(d,is.numeric,logical(1))]
    if (!length(nums)) return(p("No numeric columns found. Check your file."))
    tagList(selectizeInput("adv_vars",if(goal=="relation") "Select X first, then Y" else "Numeric outcomes",
      nums,selected=character(),multiple=TRUE),
      if(goal=="groups") selectInput("adv_group","Group by",nx_groups(d)))
  })
  advice <- reactive({
    d <- data()
    if (is.null(d)) return(list(reason="Upload a dataset or choose a demo to see a recommendation."))
    nx_advise(d,req(input$goal),input$adv_vars,input$adv_group)
  })
  output$advice <- renderUI({
    a <- advice()
    if (is.null(a$id)) return(div(class="nx-note",h4("Next step"),p(a$reason)))
    tagList(div(class="nx-muted","SUGGESTED METHOD"),h3(a$title),p(a$why),
      div(class="nx-note",strong(sprintf("%d of %d usable rows",a$n,nrow(data()))),
        p(paste(a$v,collapse=" · ")),if(length(a$group)) p("Grouped by ",a$group)),
      p("This checks the column types and available rows. Review the study design and statistical assumptions before interpreting results."),
      actionButton("open_analysis","Open with these variables",class="btn-primary"))
  })
  preset <- reactiveVal(NULL)
  observeEvent(data(),preset(NULL),ignoreNULL=FALSE,priority=100)
  observeEvent(input$open_analysis,{
    a <- advice(); req(a$id)
    a$click <- input$open_analysis
    preset(a)
    if (a$id=="reg") {
      navigate("Regression & Correlation")
      updateSelectInput(session,"xvar",selected=a$v[1])
      updateSelectInput(session,"yvar",selected=a$v[2])
    } else if (a$id %in% c("t1","t2")) {
      navigate("Hypothesis Testing")
      updateSelectInput(session,"hypothesis-test_type",selected=if(a$id=="t1") "one_sample" else "two_sample")
    } else {
      navigate("Multivariate Inference")
      updateTabsetPanel(session,"inference_method",selected=if(a$id=="manova") "One-way MANOVA" else "Hotelling T²")
      if (a$id!="manova") updateSelectInput(session,"multi-test_type",selected=if(a$id=="h1") "one" else "two")
    }
  })
  function(ids,key,default=NULL) {
    a <- preset()
    if (is.null(a) || !a$id %in% ids || !length(a[[key]])) default else a[[key]]
  }
}
