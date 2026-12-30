library(shiny)
library(DT)
library(readr)
library(readxl)
library(dplyr)
library(tidyr)

# ------------------------------------------------------------------------------
# 1. UI FUNCTION
# ------------------------------------------------------------------------------
upload_summary_ui <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    sidebarLayout(
      sidebarPanel(
        width = 4,
        h4("📁 Data Upload"),
        selectInput(ns("source"), "Data source", c("Upload a file"="upload", "Iris demo"="iris", "Motor Trend demo"="mtcars")),
        conditionalPanel(condition="input.source == 'upload'", ns=ns, fileInput(
          ns("file_upload"),
          "Choose CSV or Excel File:",
          accept = c(".csv", ".xlsx")
        )),
        uiOutput(ns("load_status")),
        actionButton("upload_health","Open Data Health Centre",class="btn-primary"),
        downloadButton("download_report", "📄 Export Summary Report", class = "btn-success w-100 mt-2"),
        hr(),
        h4("ℹ️ Dataset Overview"),
        verbatimTextOutput(ns("meta_rows_cols")),
        br(),
        verbatimTextOutput(ns("total_missing"))
      ),
      mainPanel(
        width = 8,
        tabsetPanel(
          tabPanel(
            "Preview Data",
            br(),
            DTOutput(ns("preview_table"))
          ),
          tabPanel(
            "Column Data Types",
            br(),
            DTOutput(ns("meta_types_table"))
          ),
          tabPanel(
            "Missing Values Breakdown",
            br(),
            DTOutput(ns("missing_by_column"))
          ),
          tabPanel(
            "Quantitative Summary Metrics",
            br(),
            DTOutput(ns("numeric_stats_table"))
          ),
          tabPanel(
            "Qualitative Frequency Tables",
            br(),
            uiOutput(ns("cat_var_select_ui")),
            br(),
            DTOutput(ns("freq_table"))
          )
        )
      )
    )
  )
}

# ------------------------------------------------------------------------------
# 2. SERVER FUNCTION
# ------------------------------------------------------------------------------
upload_summary_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # 1. Reactive Data Loader
    loaded <- reactive({
      if (identical(input$source,"iris")) return(list(data=datasets::iris))
      if (identical(input$source,"mtcars")) return(list(data=datasets::mtcars))
      f <- input$file_upload
      if (is.null(f)) return(list(message="Choose a file or try a demo dataset."))
      tryCatch({
        d <- switch(tolower(tools::file_ext(f$name)),
          csv=readr::read_csv(f$datapath,show_col_types=FALSE,guess_max=10000),
          xlsx=readxl::read_excel(f$datapath),
          stop("Choose a CSV or XLSX file."))
        if (ncol(d)==0 || nrow(d)==0) stop("Please include column names and at least one row.")
        warning_text <- if (inherits(d,"spec_tbl_df") && nrow(readr::problems(d))>0)
          "Some cells could not be parsed. Review missing values against the original file." else NULL
        list(data=as.data.frame(d),message=warning_text)
      },error=function(e) list(message=paste("Cannot load file.",conditionMessage(e))))
    })
    output$load_status <- renderUI({
      msg <- loaded()$message
      if (length(msg)) p(class="nx-note",msg)
    })
    original <- reactive(loaded()$data)
    uploaded_data <- healthServer(input,output,session,original)

    # 2. Outputs
    output$preview_table <- renderDT({
      df <- uploaded_data()
      req(df)
      req(is.data.frame(df))
      req(ncol(df) > 0)
      
      datatable(
        df, 
        options = list(pageLength = 10, lengthMenu = c(10, 25, 50, 100), scrollX = TRUE), 
        rownames = FALSE
      )
    })
    
    output$meta_rows_cols <- renderText({
      df <- uploaded_data()
      req(df)
      paste0("Total Rows: ", nrow(df), "\nTotal Columns: ", ncol(df))
    })
    
    output$meta_types_table <- renderDT({
      df <- uploaded_data()
      req(df)
      types_df <- data.frame(
        `Column Name` = colnames(df),
        `Data Type` = vapply(df,function(x) class(x)[1],character(1)),
        check.names = FALSE
      )
      datatable(types_df, options = list(paging = FALSE, dom = 't'), rownames = FALSE)
    })
    
    output$total_missing <- renderText({
      df <- uploaded_data()
      req(df)
      paste0("Total Missing Values in Dataset: ", sum(is.na(df)))
    })
    
    output$missing_by_column <- renderDT({
      df <- uploaded_data()
      req(df)
      missing_df <- data.frame(
        `Column Name` = colnames(df),
        `Missing Count` = colSums(is.na(df)),
        `Missing Percentage` = paste0(round((colSums(is.na(df)) / nrow(df)) * 100, 2), "%"),
        check.names = FALSE
      )
      datatable(missing_df, options = list(pageLength = 10, dom = 'tp'), rownames = FALSE)
    })
    
    output$numeric_stats_table <- renderDT({
      df <- uploaded_data()
      req(df)
      numeric_df <- df %>% select(where(is.numeric))
      
      if (ncol(numeric_df) == 0) {
        return(datatable(data.frame(Message = "No numeric variables found.")))
      }
      
      stats <- numeric_df %>%
        summarise(across(
          everything(),
          list(
            Mean = ~ mean(.x, na.rm = TRUE),
            Median = ~ median(.x, na.rm = TRUE),
            Min = ~ if(all(is.na(.x))) NA_real_ else min(.x, na.rm = TRUE),
            Max = ~ if(all(is.na(.x))) NA_real_ else max(.x, na.rm = TRUE),
            SD = ~ sd(.x, na.rm = TRUE),
            Variance = ~ var(.x, na.rm = TRUE),
            Q1 = ~ quantile(.x, 0.25, na.rm = TRUE),
            Q3 = ~ quantile(.x, 0.75, na.rm = TRUE)
          )
        )) %>%
        tidyr::pivot_longer(
          cols = everything(),
          names_to = c("Variable", "Metric"),
          names_sep = "_(?=[^_]+$)"
        ) %>%
        tidyr::pivot_wider(names_from = "Metric", values_from = "value") %>%
        mutate(across(where(is.numeric), ~ round(.x, 2)))
      
      datatable(stats, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
    })
    
    output$cat_var_select_ui <- renderUI({
      df <- uploaded_data()
      req(df)
      cat_vars <- df %>% select(where(~ is.character(.x) || is.factor(.x))) %>% colnames()
      
      if (length(cat_vars) == 0) {
        return(div(
          style = "padding: 15px; background-color: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 8px; color: #64748B; font-size: 1rem;",
          "⚠️ No categorical (text/grouping) variables found in this dataset."
        ))
      }
      
      selectInput(session$ns("cat_var_choice"), "Select Categorical Variable:", choices = cat_vars)
    })
    
    output$freq_table <- renderDT({
      df <- uploaded_data()
      req(df)
      
      cat_vars <- df %>% select(where(~ is.character(.x) || is.factor(.x))) %>% colnames()
      
      if (length(cat_vars) == 0 || is.null(input$cat_var_choice) || !(input$cat_var_choice %in% cat_vars)) {
        return(NULL)
      }
      freq_df <- data.frame(Category=df[[input$cat_var_choice]]) %>%
        count(Category,name="Frequency") %>%
        mutate(Percentage = paste0(round((Frequency / sum(Frequency)) * 100, 2), "%"))
      datatable(freq_df, options = list(pageLength = 10, dom = 'tp'), rownames = FALSE)
    })
    
    return(uploaded_data)
  })
}