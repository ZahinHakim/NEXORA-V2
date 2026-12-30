options(shiny.maxRequestSize = 50 * 1024^2) # Increases upload limit to 50MB

library(shiny)
library(ggplot2)
library(DT)
library(readr)
library(readxl)
library(dplyr)
library(bslib)

source("modules/health.R")
source("modules/advisor.R")
source("modules/upload_summary.R")
source("modules/visualization.R")
source("modules/hypothesis.R")
source("modules/mv_ui_guard.R")
source("modules/multivariate.R")
source("modules/ellipse.R")
source("modules/manova.R")

nexora_theme <- bs_theme(version=5, bg="#F1F5FC", fg="#12375C", primary="#1976D2", base_font=font_collection("Inter", "Segoe UI", "Arial"))
metric <- function(label, id, glyph) div(class="nx-card nx-metric", div(class="nx-icon", icon(glyph)), div(class="nx-muted",label), div(class="nx-value",textOutput(id)))
tool <- function(id, label, description, glyph) div(class="nx-card nx-tool", div(class="nx-icon",icon(glyph)), h4(label), p(description), actionButton(id,"Explore",class="btn-outline-primary"))
ui <- navbarPage(
 title=div(class="nx-brand", div(class="nx-brand-mark", icon("layer-group")), div(class="nx-brand-text", "NEXORA", span(" 2.0"), tags$small("STATISTICAL WORKSPACE"))),
 windowTitle="NEXORA 2.0", id="nav_bar", theme=nexora_theme,
 header=tags$head(includeCSS("www/styles.css")),
 footer=div(class="nx-footer","NEXORA 2.0 | Advanced Statistics. Made Simple. | Hakim, Syirah, Dalili, Awatif, Naim"),
 tabPanel("Dashboard", value="Home", icon=icon("house"),
 div(class="nx-dashboard", div(class="nx-muted","Workspace / Dashboard"), h2("Main Dashboard"),
 div(class="nx-hero", div(class="nx-muted","WELCOME TO NEXORA"), h1("Advanced Statistics. Made Simple."), p("Explore, analyse and interpret your data without writing code or requiring advanced statistical knowledge."), div(class="nx-hero-art", `aria-hidden`="true", icon("chart-line")), actionButton("go_upload","Upload dataset",icon=icon("upload"),class="btn-primary"), actionButton("go_demo","Explore demo data",class="btn-outline-primary")),
 div(class="nx-grid",metric("Observations","nx_rows","database"),metric("Variables","nx_cols","table-columns"),metric("Missing values","nx_missing","circle-exclamation")),
 div(class="nx-note nx-start",div(strong("Need help getting started?"),p("Review your data or choose a method based on your question.")),
   div(class="nx-actions",actionButton("go_health","Check data health"),actionButton("go_advisor","Find an analysis",class="btn-primary"))),
 h3("What would you like to do?"),
 div(class="nx-grid",tool("go_summary","Understand my data","Explore averages, data types and missing values.","table"),tool("go_viz","Visualise my data","Discover patterns through charts.","chart-bar"),tool("go_hyp","Test a hypothesis","Check whether an average or group difference is significant.","flask"),tool("go_multi","Compare multiple outcomes","Analyse several numerical outcomes together.","layer-group"),tool("go_reg","Explore relationships","Understand how variables relate to each other.","chart-line"),tool("go_help","Find the right test","Choose a method based on your research question.","book-open")),
 div(class="nx-card",h3("Dataset overview"),uiOutput("nx_overview"))
 )),
  # ---------------- UPLOAD ----------------
  tabPanel(
    "Upload & Summary", icon=icon("database"),
    upload_summary_ui("upload")
  ),
  
  tabPanel("Data Health Centre",icon=icon("heartbeat"),healthUI("upload")),
  tabPanel("Smart Analysis Advisor",icon=icon("compass"),advisorUI()),
  # ---------------- VISUALIZATION ----------------
  tabPanel(
    "Data Visualization", icon=icon("chart-bar"),
    sidebarLayout(
      sidebarPanel(
        h4("Graph Options"),
        selectInput(
          "plot_type",
          "Choose Plot Type",
          choices = c("Histogram", "Box Plot", "Scatter Plot", "Bar Chart", "Pie Chart")
        ),
        uiOutput("plot_controls")
      ),
      mainPanel(
        div(
          class = "card",
          plotOutput("visualizationPlot", height = "600px"),
          downloadButton("download_plot", "🖼️ Download High-Res Plot (PNG)", class = "btn-primary w-100 mt-2")
        )
      )
    )
  ),
 # ---------------- MULTIVARIATE VISUALISATION ----------------
 tabPanel(
   "Multivariate Visualisation",
   icon = icon("chart-area"),
   ellipseUI("ellipse")
 ),
 
  # ---------------- HYPOTHESIS ----------------
  tabPanel(
    "Hypothesis Testing", icon=icon("flask"),
    hypothesis_ui("hypothesis")
  ),
  
  tabPanel("Multivariate Inference", icon=icon("layer-group"),
    tabsetPanel(id="inference_method",
      tabPanel("Hotelling T²", multivariateUI("multi")),
      tabPanel("One-way MANOVA", mv_manova_ui("manova"))
    )
  ),
  # ---------------- REGRESSION ----------------
  tabPanel(
    "Regression & Correlation", icon=icon("chart-line"),
    sidebarLayout(
      sidebarPanel(
        h3("Analysis Settings"),
        selectInput("xvar", "Choose X Variable (Predictor)", choices = NULL),
        selectInput("yvar", "Choose Y Variable (Response)", choices = NULL),
        radioButtons("method", "Correlation Method", choices = c("Pearson", "Spearman"), selected = "Pearson"),
        actionButton("run", "Run Analysis", class = "btn-primary w-100")
      ),
      mainPanel(
        h2("📈 Regression & Correlation Analysis"),
        div(
          class = "card",
          h4("Correlation Result"),
          uiOutput("correlation")
        ),
        div(
          class = "card",
          h4("Regression Summary & Explicit Model"),
          uiOutput("regression")
        ),
        div(
          class = "card",
          h4("Fitted Regression Scatter Plot"),
          plotOutput("scatterPlot", height = "450px")
        ),
        div(
          class = "card",
          h4("Diagnostic Residual Plots"),
          plotOutput("residualPlot", height = "450px")
        )
      )
    )
  ),
  
  # ---------------- HELP & DECISION GUIDE ----------------
  tabPanel(
    "Help", icon=icon("book-open"),
    fluidPage(
      div(
        class = "card",
        style = "margin-top: 10px; background: linear-gradient(135deg, #EFF6FF 0%, #DBEAFE 100%) !important; border: 1px solid #BFDBFE !important;",
        h3("📖 NEXORA Universal Research & Operating Guide", style = "color: #1E3A8A; font-weight: 700;"),
        p("No statistical background needed! Find your research question below to see which tool fits your dataset.", style = "color: #2563EB; font-size: 1.05rem;")
      ),
      
      div(
        class = "card",
        h4("🧪 Find the Right Analysis for Your Goal"),
        tags$table(
          class = "table table-hover table-bordered",
          style = "margin-top: 15px; background-color: #FFFFFF;",
          tags$thead(
            style = "background-color: #1E3A8A; color: #FFFFFF;",
            tags$tr(
              tags$th("Your Core Question"),
              tags$th("Required Data Columns"),
              tags$th("Example Use Cases"),
              tags$th("Recommended Tool in NEXORA")
            )
          ),
          tags$tbody(
            tags$tr(
              tags$td(tags$b("Do several numerical means match specified benchmarks?")),
              tags$td("2 or more numeric columns + reference mean vector"),
              tags$td("Compare product weight and dimensions with target values"),
              tags$td(tags$span(class = "badge bg-primary", "Multivariate Inference"), " → One-sample Hotelling T²")
            ),
            tags$tr(
              tags$td(tags$b("Do two independent groups differ across multiple outcomes?")),
              tags$td("2 or more numeric columns + grouping column with exactly 2 levels"),
              tags$td("Compare two treatments on weight and length"),
              tags$td(tags$span(class = "badge bg-primary", "Multivariate Inference"), " → Two-sample Hotelling T²")
            ),
            tags$tr(
              tags$td(tags$b("Do two or more independent groups differ across multiple outcomes?")),
              tags$td("2 or more numeric columns + categorical grouping column"),
              tags$td("Compare several diets on growth and nutritional outcomes"),
              tags$td(tags$span(class = "badge bg-primary", "Multivariate Inference"), " → One-way MANOVA")
            ),
            tags$tr(
              tags$td(tags$b("How do groups differ visually across numerical outcomes?")),
              tags$td("2 or more numeric columns + grouping column"),
              tags$td("Explore group distributions and multivariate patterns"),
              tags$td(tags$span(class = "badge bg-info", "Multivariate Visualisation"), " → Ellipses / PCA")
            ),
            tags$tr(
              tags$td(tags$b("Do two numeric factors move together, or does X predict Y?")),
              tags$td("2 Numeric Columns"),
              tags$td("• Study Hours vs. Test Score\n• Ad Spend vs. Sales Volume\n• Dosage vs. Response Rate"),
              tags$td(tags$span(class = "badge bg-success", "Regression & Correlation"), " ➔ Linear Regression")
            ),
            tags$tr(
              tags$td(tags$b("Is there a significant difference between two groups?")),
              tags$td("1 Text/Group Column + 1 Numeric Column"),
              tags$td("• Control vs. Treatment Group\n• Online vs. In-Store Buyers\n• Daytime vs. Night Shift Output"),
              tags$td(tags$span(class = "badge bg-primary", "Hypothesis Testing"), " ➔ 2-Sample t-Test (or Box Plot)")
            ),
            tags$tr(
              tags$td(tags$b("Does my average match a specific benchmark or standard?")),
              tags$td("1 Numeric Column + 1 Target Value"),
              tags$td("• Product weight vs. 500g label target\n• Patient temp vs. 37.0°C baseline\n• Class average vs. 50% pass mark"),
              tags$td(tags$span(class = "badge bg-primary", "Hypothesis Testing"), " ➔ 1-Sample t-Test")
            ),
            tags$tr(
              tags$td(tags$b("How is my numerical data spread out across values?")),
              tags$td("1 Numeric Column"),
              tags$td("• Income or age distribution\n• Daily call center wait times\n• Laboratory measurement ranges"),
              tags$td(tags$span(class = "badge bg-info", "Data Visualization"), " ➔ Histogram")
            ),
            tags$tr(
              tags$td(tags$b("What are the counts or percentage breakdowns of categories?")),
              tags$td("1 Categorical/Text Column"),
              tags$td("• Survey ratings (Low/Med/High)\n• Department classifications\n• Yes/No poll responses"),
              tags$td(tags$span(class = "badge bg-info", "Data Visualization"), " ➔ Bar Chart or Pie Chart")
            )
          )
        )
      ),
      
      div(
        class = "card",
        h4("Guided analysis"),
        p("After loading data, use Data Health Centre to inspect and preview changes. Apply updates to all tabs or restore the original. Download the working copy before switching sources."),
        p("In Smart Analysis Advisor, select a goal and outcomes. Open the suggested method, review the settings and enter any reference values before interpreting results."),
        p("Multivariate Inference checks the usable rows and selected outcomes before running. If you change your data or settings, run the analysis again to refresh the tables and CSV download."),
        h4("⚡ Standard 4-Step Workflow"),
        tags$ol(
          style = "line-height: 1.8; font-size: 1.05rem; color: #334155;",
          tags$li(tags$b("Upload: "), "Go to 'Upload & Summary' and drop your .csv or .xlsx file to review row counts and missing data."),
          tags$li(tags$b("Visualize: "), "Use 'Data Visualization' to inspect patterns or check for unexpected outliers."),
          tags$li(tags$b("Test Significance: "), "Use 'Hypothesis Testing' or Multivariate Inference to assess evidence against the null hypothesis at your chosen significance level."),
          tags$li(tags$b("Model Relationships: "), "Use 'Regression & Correlation' to calculate trend formulas (", HTML("<i>Y</i> = &beta;<sub>0</sub> + &beta;<sub>1</sub><i>X</i>"), ") and assess model fit.")
        )
      )
    )
  )
)

server <- function(input, output, session){
  
  # Home Launchpad Navigation Handlers
  observeEvent(input$go_upload, { updateNavbarPage(session, "nav_bar", selected = "Upload & Summary") })
  observeEvent(input$go_viz, { updateNavbarPage(session, "nav_bar", selected = "Data Visualization") })
  observeEvent(input$go_help, { updateNavbarPage(session, "nav_bar", selected = "Help") })
  
  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("NEXORA_Plot_", gsub(" ", "_", input$plot_type), "_", Sys.Date(), ".png")
    },
    content = function(file) {
      req(dataset())
      
      # Recreate the current active plot
      p <- generate_selected_plot(
        data = dataset(),
        plot_type = input$plot_type,
        x = input$plot_x,
        y = input$plot_y,
        bins = input$hist_bins
      )
      
      # Save high-resolution 300 DPI PNG image
      ggsave(file, plot = p, width = 10, height = 6, dpi = 300, device = "png")
    }
  )
  
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("NEXORA_Full_Analysis_Report_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      df <- dataset()
      req(df)
      
      temp_html <- tempfile(fileext = ".html")
      on.exit(unlink(temp_html), add=TRUE)
      escape <- htmltools::htmlEscape
      
      # 1. Compute Column Data Types Table
      types_rows <- sapply(colnames(df), function(col) {
        sprintf("<tr><td><b>%s</b></td><td>%s</td></tr>", escape(col), paste(class(df[[col]]), collapse = ", "))
      })
      types_section <- paste0(
        "<table class='report-table'><thead><tr><th>Column Name</th><th>Data Type</th></tr></thead><tbody>",
        paste(types_rows, collapse = ""),
        "</tbody></table>"
      )
      
      # 2. Compute Quantitative Metrics
      num_cols <- names(df)[sapply(df, is.numeric)]
      if (length(num_cols) > 0) {
        num_rows <- sapply(num_cols, function(col) {
          vals <- df[[col]]
          vals_clean <- vals[!is.na(vals)]
          if (length(vals_clean) == 0) return("")
          sprintf(
            "<tr><td><b>%s</b></td><td>%.2f</td><td>%.2f</td><td>%.2f</td><td>%.2f</td><td>%.2f</td></tr>",
            escape(col), mean(vals_clean), median(vals_clean), sd(vals_clean), min(vals_clean), max(vals_clean)
          )
        })
        num_section <- paste0(
          "<table class='report-table'>",
          "<thead><tr><th>Variable</th><th>Mean</th><th>Median</th><th>Std Dev</th><th>Min</th><th>Max</th></tr></thead>",
          "<tbody>", paste(num_rows, collapse = ""), "</tbody></table>"
        )
      } else {
        num_section <- "<p><i>No quantitative (numeric) variables found in this dataset.</i></p>"
      }
      
      # 3. Compute Qualitative Frequency Tables
      cat_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
      if (length(cat_cols) > 0) {
        cat_sections <- sapply(cat_cols, function(col) {
          tbl_df <- as.data.frame(table(df[[col]], useNA = "no"))
          if (nrow(tbl_df) == 0) return("")
          names(tbl_df) <- c("Category", "Count")
          tbl_df <- tbl_df[order(-tbl_df$Count), ]
          total_n <- sum(tbl_df$Count)
          
          rows <- apply(head(tbl_df, 6), 1, function(r) {
            pct <- round((as.numeric(r[2]) / total_n) * 100, 1)
            sprintf("<tr><td>%s</td><td>%s</td><td>%.1f%%</td></tr>", escape(r[1]), r[2], pct)
          })
          
          paste0(
            "<h4 style='margin-bottom: 5px; color: #1E3A8A;'>Column: ", escape(col), "</h4>",
            "<table class='report-table'><thead><tr><th>Category</th><th>Count</th><th>Percentage</th></tr></thead>",
            "<tbody>", paste(rows, collapse = ""), "</tbody></table>"
          )
        })
        cat_section <- paste(cat_sections, collapse = "")
      } else {
        cat_section <- "<p><i>No qualitative (categorical) variables found in this dataset.</i></p>"
      }
      
      # 4. Assemble Full HTML Document
      report_content <- paste0(
        "<!DOCTYPE html>",
        "<html><head>",
        '<meta charset="UTF-8">',
        "<style>",
        "@page { size: A4; margin: 15mm; }",
        "body { font-family: Arial, sans-serif; color: #1E293B; background: #FFFFFF; font-size: 13px; }",
        "h1 { color: #1E3A8A; font-size: 22px; border-bottom: 2px solid #2563EB; padding-bottom: 6px; margin-bottom: 10px; }",
        "h3 { color: #1E3A8A; margin-top: 0; margin-bottom: 10px; border-bottom: 1px solid #E2E8F0; padding-bottom: 4px; }",
        ".card { background: #F8FAFC; border: 1px solid #CBD5E1; padding: 14px; border-radius: 8px; margin-bottom: 16px; page-break-inside: avoid; }",
        ".report-table { width: 100%; border-collapse: collapse; margin-top: 6px; margin-bottom: 10px; background: #FFFFFF; }",
        ".report-table th, .report-table td { border: 1px solid #CBD5E1; padding: 6px 10px; text-align: left; }",
        ".report-table th { background-color: #1E3A8A; color: #FFFFFF; font-weight: 600; }",
        "</style></head><body>",
        
        "<h1>⚡ NEXORA Automated Data Summary Report</h1>",
        "<p style='color: #64748B;'><b>Generated on:</b> ", Sys.time(), "</p>",
        
        "<div class='card'><h3>📊 Dataset Overview</h3>",
        "<p><b>Total Observations (Rows):</b> ", nrow(df), "<br>",
        "<b>Total Variables (Columns):</b> ", ncol(df), "<br>",
        "<b>Total Missing Values:</b> ", sum(is.na(df)), "</p></div>",
        
        "<div class='card'><h3>📋 Column Variables & Data Types</h3>", types_section, "</div>",
        
        "<div class='card'><h3>📈 Quantitative Summary Metrics</h3>", num_section, "</div>",
        
        "<div class='card'><h3>🗂️ Qualitative Frequency Tables</h3>", cat_section, "</div>",
        
        "</body></html>"
      )
      
      con <- file(temp_html, open = "wt", encoding = "UTF-8")
      writeLines(report_content, con, useBytes = TRUE)
      close(con)
      
      pagedown::chrome_print(input = temp_html, output = file)
    }
  )
  
  dataset <- upload_summary_server("upload")
  observeEvent(input$go_demo, { updateNavbarPage(session,"nav_bar",selected="Upload & Summary"); updateSelectInput(session,"upload-source",selected="iris") })
  observeEvent(input$go_summary, updateNavbarPage(session,"nav_bar",selected="Upload & Summary"))
  observeEvent(input$go_hyp, updateNavbarPage(session,"nav_bar",selected="Hypothesis Testing"))
  observeEvent(input$go_multi, updateNavbarPage(session,"nav_bar",selected="Multivariate Inference"))
  observeEvent(input$go_reg, updateNavbarPage(session,"nav_bar",selected="Regression & Correlation"))
  safe_data <- reactive(tryCatch(dataset(), shiny.silent.error=function(e) NULL, error=function(e) NULL))
  output$nx_rows <- renderText(if(is.null(safe_data())) "—" else format(nrow(safe_data()),big.mark=","))
  output$nx_cols <- renderText(if(is.null(safe_data())) "—" else ncol(safe_data()))
  output$nx_missing <- renderText(if(is.null(safe_data())) "—" else sum(is.na(safe_data())))
  output$nx_overview <- renderUI({
    d <- safe_data()
    if(is.null(d)) return(div(class="nx-empty",icon("file"),h4("No dataset loaded"),p("Upload a CSV or Excel file, or explore a demo dataset.")))
    tagList(p("Preview of your active dataset (first five observations)."),div(style="overflow-x:auto",tableOutput("nx_preview")))
  })
  output$nx_preview <- renderTable(head(safe_data(),5))
  observeEvent(input$upload_health,updateNavbarPage(session,"nav_bar",selected="Data Health Centre"))
  observeEvent(input$go_health,updateNavbarPage(session,"nav_bar",selected="Data Health Centre"))
  observeEvent(input$go_advisor,updateNavbarPage(session,"nav_bar",selected="Smart Analysis Advisor"))
  preset <- advisorServer(input,output,session,safe_data)
  multivariateServer("multi", dataset, preset)
  ellipseServer("ellipse", dataset)
  mv_manova_server("manova", dataset, preset)
  
  output$plot_controls <- renderUI({
    req(dataset())
    
    nums <- get_numeric_columns(dataset())
    cats <- get_categorical_columns(dataset())
    
    switch(
      input$plot_type,
      "Histogram" = tagList(
        selectInput("plot_x", "Numeric Variable", choices = nums),
        sliderInput("hist_bins", "Number of Bins:", min = 5, max = 100, value = 30)
      ),
      "Bar Chart" = selectInput("plot_x", "Categorical Variable", choices = cats),
      "Pie Chart" = selectInput("plot_x", "Categorical Variable", choices = cats),
      "Scatter Plot" = tagList(
        selectInput("plot_x", "X Variable", choices = nums),
        selectInput("plot_y", "Y Variable", choices = nums, selected = nums[min(2, length(nums))])
      ),
      "Box Plot" = tagList(
        selectInput("plot_x", "Categorical Variable", choices = cats),
        selectInput("plot_y", "Numeric Variable", choices = nums)
      )
    )
  })
  
  observe({
    d <- safe_data()
    nums <- if (is.null(d)) character() else get_numeric_columns(d)
    
    if(length(nums) < 2){
      updateSelectInput(session, "xvar", choices = character(0))
      updateSelectInput(session, "yvar", choices = character(0))
      return()
    }
    
    updateSelectInput(session, "xvar", choices = nums)
    updateSelectInput(session, "yvar", choices = nums, selected = nums[2])
  })
  
  output$visualizationPlot <- renderPlot({
    req(dataset())
    nums <- get_numeric_columns(dataset())
    cats <- get_categorical_columns(dataset())
    
    if(input$plot_type == "Histogram")
      validate(need(length(nums) >= 1, "Dataset has no numeric variables."))
    
    if(input$plot_type == "Scatter Plot")
      validate(need(length(nums) >= 2, "Need at least two numeric variables."))
    
    if(input$plot_type %in% c("Bar Chart","Pie Chart"))
      validate(need(length(cats) >= 1, "Dataset has no categorical variables."))
    
    if(input$plot_type == "Box Plot")
      validate(need(length(nums) >= 1 && length(cats) >= 1, "Need one numeric and one categorical variable."))
    
    req(input$plot_x, input$plot_x %in% names(dataset()))
    if(input$plot_type %in% c("Box Plot","Scatter Plot")) req(input$plot_y,input$plot_y %in% nums)
    if(input$plot_type=="Histogram") req(input$hist_bins,input$plot_x %in% nums)
    generate_selected_plot(
      data = dataset(),
      plot_type = input$plot_type,
      x = input$plot_x,
      y = input$plot_y,
      bins = input$hist_bins
    )
  })
  
  hypothesis_server("hypothesis", dataset,preset)
  
  # Regression results are invalidated when data or settings change.
  reg_result <- reactiveVal(NULL)
  observeEvent(list(safe_data(), input$xvar, input$yvar, input$method), {
    reg_result(NULL)
  }, ignoreNULL = FALSE, priority = 100)

  observeEvent(input$run, {
    reg_result(NULL)
    tryCatch({
      df <- dataset()
      req(df, input$xvar, input$yvar)
      if (identical(input$xvar, input$yvar)) stop("Select two different variables.")
      x <- df[[input$xvar]]; y <- df[[input$yvar]]
      if (!is.numeric(x) || !is.numeric(y)) stop("Select two numerical variables.")
      keep <- is.finite(x) & is.finite(y)
      x <- x[keep]; y <- y[keep]
      if (length(x) < 3) stop("At least three complete observations are required.")
      if (sd(x) == 0 || sd(y) == 0) stop("Both variables must have nonzero variance.")
      reg_result(list(x=x, y=y, xn=input$xvar, yn=input$yvar,
                      method=input$method, removed=sum(!keep),
                      correlation=cor.test(x,y,method=tolower(input$method)),
                      model=lm(y ~ x)))
    }, shiny.silent.error=function(e) NULL,
       error=function(e) showNotification(conditionMessage(e), type="error"))
  })

  reg_p <- function(p) format.pval(p, digits=4, eps=0.0001)
  reg_num <- function(x) formatC(x, digits=4, format="fg", flag="#")
  reg_table <- function(d) {
    div(class="table-responsive", tags$table(class="table table-striped table-hover align-middle",
      tags$thead(tags$tr(lapply(names(d), tags$th))),
      tags$tbody(lapply(seq_len(nrow(d)), function(i)
        tags$tr(lapply(as.list(d[i,,drop=FALSE]), function(v) tags$td(as.character(v))))))))
  }
  reg_metric <- function(label, value) div(class="nx-card nx-metric",
    div(class="nx-muted", label), div(class="nx-value", value))
  reg_empty <- function() p(class="nx-muted", "Select two variables and click Run Analysis to view results.")

  output$correlation <- renderUI({
    a <- reg_result(); if(is.null(a)) return(reg_empty())
    ct <- a$correlation; r <- unname(ct$estimate)
    tagList(div(class="nx-grid", reg_metric(paste(a$method,"coefficient"),reg_num(r)),
      reg_metric("P-value",reg_p(ct$p.value)),reg_metric("Observations",length(a$x))),
      p(sprintf("The estimated association between %s and %s is %s. Correlation does not establish causation.",
        a$xn,a$yn,if(r>0) "positive" else if(r<0) "negative" else "zero")),
      if(!is.null(ct$conf.int)) p("95% confidence interval: ",paste(reg_num(ct$conf.int),collapse=" to ")))
  })
  output$regression <- renderUI({
    a <- reg_result(); if(is.null(a)) return(reg_empty())
    m <- summary(a$model); b <- coef(a$model); f <- m$fstatistic
    co <- m$coefficients; ci <- confint(a$model)
    tab <- data.frame(Term=c("Intercept",a$xn), Estimate=reg_num(co[,1]),
      `Std. error`=reg_num(co[,2]), `t-statistic`=reg_num(co[,3]),
      `P-value`=reg_p(co[,4]), `95% CI lower`=reg_num(ci[,1]),
      `95% CI upper`=reg_num(ci[,2]), check.names=FALSE)
    tagList(
      div(style="background:#EFF6FF;border:1px solid #BFDBFE;border-radius:12px;padding:16px;margin-bottom:16px;color:#1E3A8A;",
        tags$small("FITTED LINEAR EQUATION"), h4(style="overflow-wrap:anywhere;",sprintf("%s = %.4f %s %.4f × %s",a$yn,b[1],if(b[2]>=0) "+" else "−",abs(b[2]),a$xn))),
      div(class="nx-grid",reg_metric("R²",reg_num(m$r.squared)),reg_metric("Adjusted R²",reg_num(m$adj.r.squared)),reg_metric("Residual standard error",reg_num(m$sigma))),
      h4("Regression coefficients"),reg_table(tab),
      h4("Overall model significance"),reg_table(data.frame(`F-statistic`=reg_num(f[1]),`Numerator df`=unname(f[2]),`Denominator df`=unname(f[3]),`P-value`=reg_p(pf(f[1],f[2],f[3],lower.tail=FALSE)),check.names=FALSE)),
      h4("Residual summary"),reg_table(as.data.frame(as.list(setNames(reg_num(quantile(residuals(a$model))),c("Minimum","Q1","Median","Q3","Maximum"))),check.names=FALSE)),
      h4("Understanding your results"),
      p(sprintf("A one-unit increase in %s is associated with an estimated %s of %.4f units in %s. The model explains %.1f%% of the observed variation in the response.",a$xn,if(b[2]>=0) "increase" else "decrease",abs(b[2]),a$yn,100*m$r.squared)),
      p(if(co[2,4]<0.05) "At the 5% significance level, there is evidence of a nonzero linear slope." else "At the 5% significance level, there is insufficient evidence of a nonzero linear slope."),
      p(class="nx-muted",sprintf("%d observations used; %d excluded. Review diagnostic plots before drawing conclusions.",length(a$x),a$removed)))
  })
  output$scatterPlot <- renderPlot({
    a <- reg_result(); req(a)
    ggplot(data.frame(x=a$x,y=a$y),aes(x,y)) + geom_point(color="#2563EB",size=3,alpha=.7) +
      geom_smooth(method="lm",formula=y~x,color="#DC2626",se=TRUE) +
      labs(title=paste(a$xn,"vs",a$yn),x=a$xn,y=a$yn) + theme_minimal(base_size=14)
  })
  output$residualPlot <- renderPlot({
    a <- reg_result(); req(a)
    par(mfrow=c(2,2)); plot(a$model)
  })

}

shinyApp(ui = ui, server = server)