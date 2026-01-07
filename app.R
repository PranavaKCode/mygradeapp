#pranava 1/07
library(shiny)
library(ggplot2)  # nicer plotting
library(DT)       # interactive data tables
library(corrplot) # correlation heatmaps

ui <- fluidPage(
  
  # app title
  titlePanel("Student Grades Analyis Dashboard"),
  
  # sidebar
  sidebarLayout(
    sidebarPanel(
      h4("Data & Visuals Controls"),
      
      #select var for Scatter X-axis
      selectInput("x_var", "Select X Variable (Predictor):", 
                  choices = NULL), 
      
      #select var Scatter Y-axis
      selectInput("y_var", "Select Y Variable (Target):", 
                  choices = NULL),
      
      hr(), # horizontal line
      
      h4("Model Builder"),
      helpText("Select predictors to regress against College.GPA"),
      
      # checkboxes for the predictors
      checkboxGroupInput("predictors", "Choose Predictors:",
                         choices = NULL),
      
      actionButton("run_model", "Update Model", class = "btn-primary")
    ),
    
    # panel for displaying outputs
    mainPanel(
      tabsetPanel(type = "tabs",
                  
                  # Tab 1: Raw Data View
                  tabPanel("Data View", 
                           h3("Raw Dataset"),
                           DTOutput("raw_table"),
                           h4("Summary Statistics"),
                           verbatimTextOutput("summary_stats")
                  ),
                  
                  # Tab 2: Visualization (Histograms & Scatter)
                  tabPanel("Visualization", 
                           fluidRow(
                             column(6, 
                                    h4("Distribution of X"),
                                    plotOutput("hist_plot")
                             ),
                             column(6, 
                                    h4("Scatterplot (X vs Y)"),
                                    plotOutput("scatter_plot")
                             )
                           ),
                           h4("Correlation Matrix"),
                           plotOutput("corr_plot", height = "400px")
                  ),
                  
                  # Tab 3: Regression Modeling
                  tabPanel("Model Results", 
                           h3("Linear Regression Analysis"),
                           verbatimTextOutput("model_formula"),
                           
                           fluidRow(
                             column(6,
                                    h4("Model Summary"),
                                    verbatimTextOutput("model_summary")
                             ),
                             column(6,
                                    h4("Model Fit Criteria"),
                                    tableOutput("fit_metrics"),
                                    p("Lower AIC/BIC indicates a better trade-off between fit and complexity.")
                             )
                           )
                  ),
                  
                  # Tab 4: Diagnostics
                  tabPanel("Diagnostics",
                           h3("Model Diagnostic Plots"),
                           helpText("1. Residuals vs Fitted (Linearity check)"),
                           helpText("2. Q-Q Plot (Normality check)"),
                           plotOutput("diagnostic_plots", height = "600px")
                  )
      )
    )
  )
)

# server logic
server <- function(input, output, session) {
  
  # we load the data once and store it.
  dataset <- reactive({
    url <- "http://chemistry.ncssm.edu/data/grades.csv"
    # Try to read, error debugging
    tryCatch({
      df <- read.csv(url, stringsAsFactors = FALSE)
      df
    }, error = function(e) {
      stop("error.")
    })
  })
  
  # ui update post data load
  observe({
    data <- dataset()
    vars <- names(data)
    
    # update dropdowns
    updateSelectInput(session, "x_var", choices = vars, selected = "HS.GPA")
    updateSelectInput(session, "y_var", choices = vars, selected = "College.GPA")
    
    # update model predictor checkboxes (exclude College.GPA usually)
    pred_choices <- setdiff(vars, "College.GPA")
    updateCheckboxGroupInput(session, "predictors", choices = pred_choices, selected = "HS.GPA")
  })
  
  # data view tab outputs
  output$raw_table <- renderDT({
    datatable(dataset(), options = list(pageLength = 5))
  })
  
  output$summary_stats <- renderPrint({
    summary(dataset())
  })
  
  # visualization tab outputs
  output$hist_plot <- renderPlot({
    req(input$x_var)
    data <- dataset()
    
    # base r simple histogram
    hist(data[[input$x_var]], 
         main = paste("Histogram of", input$x_var),
         xlab = input$x_var, 
         col = "skyblue", border = "white")
  })
  
  output$scatter_plot <- renderPlot({
    req(input$x_var, input$y_var)
    data <- dataset()
    
    # scatter plot w/ reg. line
    plot(data[[input$x_var]], data[[input$y_var]],
         main = paste(input$x_var, "vs", input$y_var),
         xlab = input$x_var, ylab = input$y_var,
         pch = 19, col = "darkgrey")
    
    # trend line
    abline(lm(data[[input$y_var]] ~ data[[input$x_var]]), col = "red", lwd = 2)
  })
  
  output$corr_plot <- renderPlot({
    data <- dataset()
    # corr. for num. cols.
    nums <- unlist(lapply(data, is.numeric))
    M <- cor(data[, nums], use = "complete.obs")
    corrplot(M, method = "color", addCoef.col = "black", type = "upper")
  })
  
  
  # reg. modeling logic
  current_model <- eventReactive(input$run_model, {
    req(input$predictors)
    data <- dataset()
    
    # formula string College.GPA ~ HS.GPA + SAT 
    f <- as.formula(paste("College.GPA ~", paste(input$predictors, collapse = "+")))
    lm(f, data = data)
  }, ignoreNULL = FALSE) # run once on startup
  
  output$model_formula <- renderPrint({
    req(input$predictors)
    paste("Formula: College.GPA ~", paste(input$predictors, collapse = " + "))
  })
  
  output$model_summary <- renderPrint({
    model <- current_model()
    summary(model)
  })
  
  output$fit_metrics <- renderTable({
    model <- current_model()
    data.frame(
      Metric = c("AIC", "BIC", "Adj. R-Squared"),
      Value = c(AIC(model), BIC(model), summary(model)$adj.r.squared)
    )
  })
  
  # diagnostics
  output$diagnostic_plots <- renderPlot({
    model <- current_model()
    par(mfrow = c(2, 2))
    plot(model)
    par(mfrow = c(1, 1)) # reset
  })
}

shinyApp(ui = ui, server = server)
