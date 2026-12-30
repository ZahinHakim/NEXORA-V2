# NEXORA V2 | Multivariate visualisation | Dalili
# Source from app.R; no data loading or installation at source time.
library(shiny)
library(ggplot2)

ellipseUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class='nx-breadcrumb', 'Workspace / Multivariate Visualisation'),
    h2('Multivariate Visualisation'),
    p('Explore how numerical outcomes vary across groups.'),
    fluidRow(
      column(4, div(class='nx-card', h4('Plot settings'),
        selectInput(ns('mode'), 'Visualisation', c('95% ellipse scatter plot'='ellipse', 'Principal component analysis (PCA)'='pca')),
        uiOutput(ns('settings')),
        p(class='nx-muted', 'Choose numerical outcomes and a grouping variable. Upload data in Upload & Summary first.'))),
      column(8, div(class='nx-card', h4('Group patterns'),
        plotOutput(ns('plot'), height='480px'),
        uiOutput(ns('downloads'))),
        div(class='nx-card', h4('Understanding your results'), uiOutput(ns('explanation'))),
        div(class='nx-card', h4('Group summary'), tableOutput(ns('summary')))))
  )
}

ellipseServer <- function(id, dataset) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$settings <- renderUI({
      d <- dataset()
      validate(need(!is.null(d), 'Upload a dataset to begin.'))
      nums <- names(d)[vapply(d, is.numeric, logical(1))]
      groups <- names(d)[vapply(d, function(x) {
        k <- length(unique(x[!is.na(x)]))
        (is.character(x) || is.factor(x) || is.logical(x) || is.numeric(x)) && k >= 2 && k <= 30
      }, logical(1))]
      validate(need(length(nums)>=2, 'At least two numerical variables are required.'),
               need(length(groups)>0, 'No suitable grouping variable (2–30 distinct values).'))
      tagList(selectInput(ns('group'), 'Grouping variable', groups),
        if (input$mode == 'ellipse') tagList(
          selectInput(ns('x'), 'Horizontal axis', nums, selected=nums[1]),
          selectInput(ns('y'), 'Vertical axis', nums, selected=nums[2]),
          selectInput(ns('region'), 'Ellipse type', c('95% data ellipse (assignment)'='data', '95% confidence ellipse for group mean'='mean'))
        ) else selectizeInput(ns('vars'), 'Numerical outcomes', nums, selected=nums, multiple=TRUE))
    })
    analysis <- reactive({
      d <- dataset(); req(d, input$group, input$mode)
      vars <- if(input$mode=='ellipse') c(input$x,input$y) else input$vars
      validate(need(length(vars)>=2 && !anyDuplicated(vars), 'Choose at least two distinct numerical outcomes.'),
               need(all(c(vars,input$group) %in% names(d)), 'Select valid columns.'),
               need(!input$group %in% vars, 'Grouping variable must differ from the numerical outcomes.'),
               need(all(vapply(d[vars],is.numeric,logical(1))), 'Outcomes must be numerical.'))
      x <- as.matrix(d[vars]); keep <- rowSums(!is.finite(x))==0 & !is.na(d[[input$group]])
      x <- x[keep,,drop=FALSE]; g <- factor(d[[input$group]][keep])
      validate(need(nrow(x)>=3 && nlevels(g)>=2, 'At least two groups and three complete observations are required.'))
      variance <- NULL
      if(input$mode=='pca') {
        validate(need(all(apply(x,2,sd)>0), 'Remove constant numerical variables before PCA.'))
        fit <- prcomp(x, center=TRUE, scale.=TRUE)
        validate(need(ncol(fit$x)>=2, 'PCA requires at least two components.'))
        variance <- 100*fit$sdev^2/sum(fit$sdev^2)
        xy <- fit$x[,1:2,drop=FALSE]
        labels <- sprintf('PC%d (%.2f%%)',1:2,variance[1:2])
      } else { xy <- x; labels <- vars }
      pts <- data.frame(X=xy[,1],Y=xy[,2],Group=g)
      parts <- split(pts,g)
      valid <- vapply(parts,function(z) nrow(z)>=4 && qr(cov(z[,c('X','Y')]))$rank==2,logical(1))
      p <- ggplot(pts,aes(X,Y,colour=Group)) + geom_point(size=2.6,alpha=.72) +
        labs(x=labels[1],y=labels[2],colour=input$group) + theme_minimal(base_size=13) +
        theme(legend.position='bottom',panel.grid.minor=element_blank(),plot.title=element_text(face='bold',colour='#172B4D'))
      if(input$mode=='ellipse') {
        req(input$region)
        if(any(valid)) {
          eligible <- pts[pts$Group %in% names(valid)[valid],,drop=FALSE]
          if(input$region=='data') {
            p <- p + stat_ellipse(data=eligible,type='t',level=.95,linewidth=1)
          } else {
            # Exact normal-theory Hotelling confidence region for a bivariate mean.
            paths <- lapply(parts[valid],function(z) {
              a <- as.matrix(z[,c('X','Y')]); n <- nrow(a)
              theta <- seq(0,2*pi,length.out=181)
              radius <- sqrt(2*(n-1)/(n*(n-2))*qf(.95,2,n-2))
              path <- sweep(radius*cbind(cos(theta),sin(theta)) %*% chol(cov(a)),2,colMeans(a),'+')
              data.frame(X=path[,1],Y=path[,2],Group=z$Group[1])
            })
            p <- p + geom_path(data=do.call(rbind,paths),linewidth=1)
          }
        }
        p <- p + ggtitle(if(input$region=='data') '95% data ellipses by group' else '95% confidence regions for group means')
      } else p <- p + ggtitle('Principal component scores by group')
      stats <- do.call(rbind,lapply(parts,function(z) data.frame(Group=as.character(z$Group[1]),N=nrow(z),Mean_X=mean(z$X),Mean_Y=mean(z$Y),SD_X=sd(z$X),SD_Y=sd(z$Y))))
      rownames(stats) <- NULL
      stats$X_variable <- labels[1]; stats$Y_variable <- labels[2]
      stats$Grouping_variable <- input$group
      stats$Excluded_rows <- sum(!keep)
      if(input$mode=='ellipse') stats$Ellipse_available <- unname(valid[stats$Group])
      list(plot=p,summary=stats,points=pts,excluded=sum(!keep),skipped=names(valid)[!valid],variance=variance,mode=input$mode,region=input$region)
    })
    output$plot <- renderPlot({print(analysis()$plot)},res=110)
    output$summary <- renderTable({analysis()$summary},digits=4)
    output$explanation <- renderUI({
      a <- analysis()
      tagList(p(if(a$mode=='pca') sprintf('PC1 and PC2 explain %.2f%% of total standardised variance. Nearby points have similar scores; separation is descriptive, not a significance test.',sum(a$variance[1:2])) else if(a$region=='data') 'The 95% t-based data ellipses describe the estimated spread of observations within each group, not uncertainty in the group mean.' else 'These regions describe uncertainty in each group mean under independent, bivariate normal observations.'),
        p('Overlap or separation alone does not establish statistical significance. Use Hotelling’s T² or MANOVA for formal inference.'),
        p(sprintf('%d incomplete or non-finite rows excluded.',a$excluded)),
        if(a$mode=='ellipse' && length(a$skipped)) p(class='text-warning',paste('Ellipses omitted for groups with fewer than four observations or singular covariance:',paste(a$skipped,collapse=', '))))
    })
    output$downloads <- renderUI({analysis(); tagList(downloadButton(ns('png'),'Download PNG'), downloadButton(ns('csv'),'Download group summary CSV'))})
    output$png <- downloadHandler(filename=function() paste0('NEXORA_visualisation_',Sys.Date(),'.png'),content=function(file) ggsave(file,plot=analysis()$plot,device='png',width=10,height=7,dpi=300,bg='white'))
    output$csv <- downloadHandler(filename=function() paste0('NEXORA_group_summary_',Sys.Date(),'.csv'),content=function(file) write.csv(analysis()$summary,file,row.names=FALSE))
  })
}
