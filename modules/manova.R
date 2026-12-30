library(shiny)
# NEXORA V2 — Syirah's one-way MANOVA module, revised for integration.
# Pure statistical function: independent of Shiny and reusable for testing.
nx_manova_fit <- function(data, vars, group, alpha = .05) {
  if (!is.data.frame(data) || anyDuplicated(names(data))) stop('Use a dataset with unique column names.')
  if (length(vars) < 2 || anyDuplicated(vars) || !all(vars %in% names(data))) stop('Select at least two distinct numerical responses.')
  if (length(group) != 1 || !group %in% names(data) || group %in% vars) stop('Select a separate grouping variable.')
  if (length(alpha) != 1 || !is.finite(alpha) || alpha <= 0 || alpha >= 1) stop('Alpha must be between 0 and 1.')
  if (!all(vapply(data[vars], is.numeric, logical(1)))) stop('Responses must be numerical.')
  raw_group <- data[[group]]
  if (!(is.factor(raw_group) || is.character(raw_group) || is.logical(raw_group))) stop('Grouping variable must be categorical.')
  y <- as.matrix(data[vars]); g <- as.character(raw_group)
  keep <- rowSums(!is.finite(y)) == 0 & !is.na(g) & nzchar(trimws(g))
  y <- y[keep,,drop=FALSE]; g <- factor(g[keep]); n <- nrow(y); p <- ncol(y); k <- nlevels(g)
  if (k < 2) stop('At least two groups are required after removing incomplete rows.')
  if (any(table(g) < 2)) stop('Each group needs at least two complete observations.')
  if (n-k < p) stop('Insufficient residual degrees of freedom: N minus number of groups must be at least the number of responses.')
  s <- apply(y,2,sd)
  if (any(!is.finite(s) | s <= 0)) stop('Remove constant response variables.')
  # Matrix response avoids unsafe formula construction from uploaded column names.
  fit <- stats::manova(y ~ g)
  residual_scaled <- sweep(as.matrix(residuals(fit)),2,s,'/')
  if (qr(residual_scaled,tol=1e-7)$rank < p) stop('Residual covariance is singular; remove redundant or perfectly correlated responses.')
  tests <- c('Pillai','Wilks','Hotelling-Lawley','Roy')
  mt <- do.call(rbind,lapply(tests,function(test) {
    a <- summary(fit,test=test)$stats
    data.frame(Test=test, Statistic=unname(a[1,test]), F_value=unname(a[1,'approx F']), Num_Df=unname(a[1,'num Df']), Den_Df=unname(a[1,'den Df']), P_value=unname(a[1,'Pr(>F)']))
  }))
  if (any(!is.finite(mt$P_value))) stop('MANOVA p-values could not be calculated for these data.')
  mt$Decision <- ifelse(mt$P_value < alpha,'Reject H0','Fail to reject H0')
  av <- summary.aov(fit)
  at <- do.call(rbind,lapply(seq_along(vars),function(i) {
    a <- av[[i]]
    data.frame(Response=vars[i], Term=c('Group','Residuals'), Df=a[1:2,'Df'], Sum_Sq=a[1:2,'Sum Sq'], Mean_Sq=a[1:2,'Mean Sq'], F_value=a[1:2,'F value'], P_value=a[1:2,'Pr(>F)'])
  }))
  idx <- at$Term=='Group'; at$Holm_P <- NA_real_; at$Holm_P[idx] <- p.adjust(at$P_value[idx],method='holm')
  at$Decision <- ifelse(is.na(at$Holm_P),'',ifelse(at$Holm_P < alpha,'Reject H0','Fail to reject H0'))
  means <- aggregate(as.data.frame(y),list(Group=g),mean); means$N <- as.integer(table(g)[as.character(means$Group)])
  list(manova=mt,anova=at,means=means,n=n,excluded=nrow(data)-n,groups=k,alpha=alpha,group=group,vars=vars,small=any(table(g)<=p))
}

mv_manova_ui <- function(id) {
  ns <- NS(id)
  tagList(h2('One-way MANOVA'),p('Compare multiple numerical outcomes across two or more independent groups.'),
    sidebarLayout(sidebarPanel(width=4,h4('Analysis settings'),uiOutput(ns('response_ui')),uiOutput(ns('group_ui')),
      numericInput(ns('alpha'),'Significance level (alpha)',.05,min=.001,max=.999,step=.01),
      actionButton(ns('run_manova'),'Run MANOVA',class='btn-primary w-100'),hr(),
      h4('Before interpreting'),p('Assumes independent observations, approximate multivariate normality within groups and similar population covariance matrices. These assumptions are not automatically verified.')),
      mainPanel(width=8,uiOutput(ns('readiness')),uiOutput(ns('results')),uiOutput(ns('export_ui')))))
}

mv_manova_server <- function(id,dataset,preset) {
  moduleServer(id,function(input,output,session) {
    ns <- session$ns
    output$response_ui <- renderUI({d <- dataset(); req(d); v <- names(d)[vapply(d,is.numeric,logical(1))]; validate(need(length(v)>=2,'At least two numerical columns are required.')); selectizeInput(ns('response_vars'),'Numerical responses',v,selected=preset("manova","v",head(v,2)),multiple=TRUE)})
    output$group_ui <- renderUI({
      d <- req(dataset())
      v <- mv_group_choices(d)
      validate(need(length(v)>0, "Choose data with at least two groups and repeated labels."))
      selectInput(ns("group_var"),"Grouping variable",v,selected=preset("manova","group",v[1]))
    })
    settings <- reactive({
      list(data=dataset(),vars=input$response_vars,group=input$group_var,
           alpha=input$alpha,type="manova")
    })
    current <- mv_bind_run(input,output,settings,"run_manova",function(s) {
      nx_manova_fit(s$data,s$vars,s$group,s$alpha)
    })
    show_table <- function(d) {
      div(class='nx-scroll',tags$table(class='table table-hover',tags$thead(tags$tr(lapply(names(d),tags$th))),tags$tbody(lapply(seq_len(nrow(d)),function(i) tags$tr(lapply(d,function(v) tags$td(if(is.na(v[i])) '' else if(is.numeric(v)) format(signif(v[i],7),trim=TRUE) else as.character(v[i]))))))))
    }
    output$results <- renderUI({
      r <- current(); pillai <- r$manova[1,]; reject <- pillai$P_value < r$alpha
      sig <- r$anova$Response[r$anova$Term=='Group' & !is.na(r$anova$Holm_P) & r$anova$Holm_P<r$alpha]
      tagList(div(class='nx-grid',lapply(list(c('Complete observations',r$n),c('Groups',r$groups),c('Pillai p-value',format(pillai$P_value,digits=5))),function(a) div(class='nx-card',div(class='nx-muted',a[1]),div(class='nx-value',a[2])))),
        build_mv_conclusion(paste("One-way MANOVA ·",r$group),"Pillai’s trace",pillai$Statistic,
          paste(pillai$Num_Df,pillai$Den_Df,sep=", "),pillai$P_value,r$alpha,
          method="manova",f_value=pillai$F_value),
        if(r$small) p(class="text-warning","Some groups have no more observations than outcomes. Review covariance assumptions."),
        div(class='nx-card',h4('Multivariate test statistics'),show_table(r$manova)),
        div(class='nx-card',h4('Follow-up univariate ANOVAs'),p('Raw p-values and Holm-adjusted p-values are shown. Decisions use Holm adjustment.'),show_table(r$anova),p(if(!reject) 'The primary MANOVA was not significant; treat individual follow-ups as exploratory.' else if(length(sig)) paste('Outcomes significant after Holm adjustment:',paste(sig,collapse=', ')) else 'No individual outcome is significant after Holm adjustment.'),p('ANOVA does not identify which pairs of groups differ.')),
        div(class='nx-card',h4('Group means'),show_table(r$means)))
    })
    output$export_ui <- renderUI({req(input$run_manova>0); current(); downloadButton(ns('download_results'),'Download MANOVA & ANOVA results (CSV)')})
    output$download_results <- downloadHandler(filename=function() paste0('NEXORA_MANOVA_ANOVA_',Sys.Date(),'.csv'),content=function(file){r <- current(); m <- cbind(Result_Type='MANOVA',r$manova); a <- cbind(Result_Type='ANOVA',r$anova); cols <- union(names(m),names(a)); fill <- function(d){for(v in setdiff(cols,names(d))) d[[v]] <- NA; d[,cols,drop=FALSE]}; out <- rbind(fill(m),fill(a)); out$Alpha <- r$alpha; out$Grouping_variable <- r$group; out$Complete_N <- r$n; out$Excluded_rows <- r$excluded; write.csv(out,file,row.names=FALSE,na='')})
  })
}
