library(shiny)
# Complete-case Hotelling tests, using the classical pooled two-sample model.
mv_data <- function(d, vars) {
  if(length(vars)<2 || anyDuplicated(vars) || !all(vars %in% names(d))) stop("Select at least two different numerical variables.")
  x <- d[,vars,drop=FALSE]
  if(!all(vapply(x,is.numeric,logical(1)))) stop("Responses must be numerical.")
  x <- as.matrix(x); x <- x[rowSums(!is.finite(x))==0,,drop=FALSE]
  if(nrow(x)<2) stop("Not enough complete observations.")
  x
}
mv_quad <- function(S,d) {
  if(any(!is.finite(S)) || any(diag(S)<=0)) stop("Covariance matrix is singular; choose different variables.")
  scale <- sqrt(diag(S)); C <- S/outer(scale,scale); z <- d/scale
  if(rcond(C)<1e-12) stop("Covariance matrix is nearly singular; choose different variables.")
  as.numeric(crossprod(z,solve(C,z)))
}
mv_alpha <- function(a) {if(length(a)!=1 || !is.finite(a) || a<=0 || a>=1) stop("Enter a significance level between 0 and 1.")}
hotelling_one_sample <- function(data,variables,mu0,alpha=.05) {
  mv_alpha(alpha); x <- mv_data(data,variables); n <- nrow(x); p <- ncol(x)
  if(n<=p) stop("Sample size must exceed the number of responses.")
  if(length(mu0)!=p || any(!is.finite(mu0))) stop("Enter one reference mean for each response.")
  m <- colMeans(x); S <- cov(x); T2 <- n*mv_quad(S,m-mu0); f <- (n-p)/(p*(n-1))*T2
  list(test="One-Sample Hotelling's T²",T2=T2,F_statistic=f,df1=p,df2=n-p,p_value=pf(f,p,n-p,lower.tail=FALSE),alpha=alpha,n=n,means=data.frame(Variable=variables,Observed=m,Reference=mu0,Difference=m-mu0,row.names=NULL),matrices=list("Sample covariance matrix"=S),target="the specified reference means",excluded=nrow(data)-n)
}
hotelling_two_sample <- function(data,variables,group_var,group1,group2,alpha=.05) {
  mv_alpha(alpha)
  if(length(group_var)!=1 || !group_var %in% names(data) || length(group1)!=1 || length(group2)!=1 || group1==group2) stop("Choose a grouping variable and two different groups.")
  g <- as.character(data[[group_var]]); a <- data[which(g==group1),,drop=FALSE]; b <- data[which(g==group2),,drop=FALSE]
  x <- mv_data(a,variables); y <- mv_data(b,variables); n1 <- nrow(x); n2 <- nrow(y); p <- ncol(x); n <- n1+n2
  if(n<=p+1) stop("Combined sample size is insufficient.")
  m1 <- colMeans(x); m2 <- colMeans(y); S1 <- cov(x); S2 <- cov(y); S <- ((n1-1)*S1+(n2-1)*S2)/(n-2)
  T2 <- n1*n2/n*mv_quad(S,m1-m2); f <- (n-p-1)/(p*(n-2))*T2
  means <- data.frame(Variable=variables,Group1=m1,Group2=m2,Difference=m1-m2,row.names=NULL); names(means)[2:3] <- c(group1,group2)
  list(test="Two-Sample Hotelling's T²",T2=T2,F_statistic=f,df1=p,df2=n-p-1,p_value=pf(f,p,n-p-1,lower.tail=FALSE),alpha=alpha,n=paste(group1,n1,"|",group2,n2),means=means,matrices=setNames(list(S1,S2,S),c(paste(group1,"covariance"),paste(group2,"covariance"),"Pooled covariance matrix")),target=paste(group1,"and",group2),excluded=nrow(a)+nrow(b)-n)
}
mv_table <- function(d) div(class="nx-scroll",tags$table(class="table table-hover",tags$thead(tags$tr(lapply(names(d),tags$th))),tags$tbody(lapply(seq_len(nrow(d)),function(i) tags$tr(lapply(d,function(v) tags$td(if(is.numeric(v)) format(signif(v[i],7),trim=TRUE) else as.character(v[i]))))))))
multivariateUI <- function(id) {
 ns <- NS(id)
 tagList(div(class="nx-muted","Workspace / Multivariate Inference"),h2("Multivariate Inference"),p("Compare several numerical outcomes at once, rather than testing each separately."),
 sidebarLayout(sidebarPanel(width=4,h4("Analysis settings"),selectInput(ns("test_type"),"What would you like to compare?",c("One sample against reference means"="one","Two independent groups"="two")),uiOutput(ns("vars")),conditionalPanel("input.test_type == 'one'",ns=ns,uiOutput(ns("means"))),conditionalPanel("input.test_type == 'two'",ns=ns,uiOutput(ns("groups")),uiOutput(ns("levels"))),numericInput(ns("alpha"),"Significance level (alpha)",.05,min=.001,max=.10,step=.01),p(class="nx-muted","0.05 is a common choice. Choose this before examining results."),actionButton(ns("run"),"Run statistical test",class="btn-primary w-100"),hr(),h4("Before interpreting"),tags$ul(tags$li("Independent observations"),tags$li("Approximate multivariate normality"),tags$li("Non-singular covariance"),tags$li("Equal population covariance for the two-sample test")),p(class="nx-muted","These assumptions are not automatically verified.")),mainPanel(width=8,uiOutput(ns("readiness")),uiOutput(ns("results")),uiOutput(ns("export_ui")))))
}
multivariateServer <- function(id,dataset,preset) {
 moduleServer(id,function(input,output,session){
 ns <- session$ns
 output$vars <- renderUI({d <- dataset(); req(d); v <- names(d)[vapply(d,is.numeric,logical(1))]; validate(need(length(v)>=2,"At least two numerical variables are needed.")); selectizeInput(ns("variables"),"Numerical outcomes",v,selected=preset(c("h1","h2"),"v",head(v,2)),multiple=TRUE)})
 output$means <- renderUI({req(input$variables,all(input$variables %in% names(dataset()))); tagList(p("Enter a meaningful reference mean for each outcome."),lapply(input$variables,function(v) numericInput(ns(paste0("mu_",match(v,names(dataset())))),paste("Reference mean:",v),NA_real_)))})
 output$groups <- renderUI({
   d <- req(dataset())
   g <- mv_group_choices(d)
   validate(need(length(g)>0, "Choose data with at least two groups and repeated labels."))
   selectInput(ns("group_var"),"Grouping variable",g,selected=preset("h2","group",g[1]))
 })
 output$levels <- renderUI({
   d <- req(dataset())
   req(input$group_var, input$group_var %in% names(d))
   g <- unique(as.character(d[[input$group_var]]))
   g <- g[!is.na(g) & nzchar(trimws(g))]
   req(length(g)>=2)
   tagList(selectInput(ns("group1"),"First group",g),
           selectInput(ns("group2"),"Second group",g,selected=g[2]))
 })
 settings <- reactive({
   d <- dataset()
   v <- input$variables
   one <- identical(input$test_type,"one")
   mu <- if (one) vapply(v,function(z) {
     a <- input[[paste0("mu_",match(z,names(d)))]]
     if (length(a)!=1) NA_real_ else as.numeric(a)
   },numeric(1))
   list(data=d,vars=v,type=input$test_type,alpha=input$alpha,mu=mu,
        group=if(!one) input$group_var, g1=if(!one) input$group1, g2=if(!one) input$group2)
 })
 current <- mv_bind_run(input,output,settings,"run",function(s) {
   r <- if (s$type=="one") hotelling_one_sample(s$data,s$vars,s$mu,s$alpha) else
     hotelling_two_sample(s$data,s$vars,s$group,s$g1,s$g2,s$alpha)
   mv_check(mv_probability(r$p_value) && is.finite(r$T2), "Unable to calculate a reliable test. Review the selected outcomes.")
   r
 })
 summary_data <- reactive({r <- current(); data.frame(Statistic=c("Test","Sample size","Excluded incomplete rows","Hotelling T²","F statistic","Numerator df","Denominator df","P-value","Alpha","Decision"),Result=c(r$test,r$n,r$excluded,signif(r$T2,8),signif(r$F_statistic,8),r$df1,r$df2,format(r$p_value,digits=7),r$alpha,if(r$p_value<r$alpha) "Reject H0" else "Fail to reject H0"))})
 output$results <- renderUI({
   r <- current()
   method <- settings()$type
   tagList(h3(r$test),
     div(class="nx-grid",lapply(list(c("Hotelling T²",format(signif(r$T2,6))),
       c("F statistic",format(signif(r$F_statistic,6))),c("P-value",format(r$p_value,digits=4))),
       function(a) div(class="nx-card",div(class="nx-muted",a[1]),div(class="nx-value",a[2])))),
     build_mv_conclusion("Statistical interpretation","Hotelling T²",r$T2,
       paste(r$df1,r$df2,sep=", "),r$p_value,r$alpha,method,r$target,r$F_statistic),
     div(class="nx-card",h4("Statistical summary"),mv_table(summary_data())),div(class="nx-card",h4("Mean vectors"),mv_table(r$means)),div(class="nx-card",h4("Covariance matrices"),p("Diagonal entries show variance; other entries show covariance between outcomes."),lapply(names(r$matrices),function(n){m <- r$matrices[[n]]; h <- data.frame(Variable=rownames(m),as.data.frame(m),check.names=FALSE); tagList(h5(n),mv_table(h))})))})
 output$export_ui <- renderUI({req(input$run>0); current(); downloadButton(ns("download"),"Download statistical summary (CSV)")})
 output$download <- downloadHandler(filename=function() paste0("NEXORA_Hotelling_",Sys.Date(),".csv"),content=function(file) write.csv(summary_data(),file,row.names=FALSE))
 })
}
