#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
library(shiny)
library(ggplot2)
library(dplyr)

ui <- fluidPage(
  titlePanel("Salary Data Multivariate Analysis"),

  sidebarLayout(
    sidebarPanel(
      selectInput(
        "analysis",
        "Select Analysis:",
        choices = c(
          "Principal Components Analysis" = "pca",
          "Factor Analysis" = "fa",
          "Model-Based Clustering (mclust)" = "cluster",
          "Discriminant Analysis (LDA)" = "lda"
        )
      ),
      conditionalPanel(
        condition = "input.analysis == 'fa'",
        numericInput("factors", "Number of Factors:", value = 1, min = 1, max = 4)
      )
    ),

    mainPanel(
      h3("Analysis Description"),
      textOutput("description"),

      tabsetPanel(
        tabPanel("Cleaning Summary",
                 tableOutput("cleaning_table")
        ),
        tabPanel("Findings",
                 tableOutput("findings_table")
        ),
        tabPanel("Plots",
                 plotOutput("plot1"),
                 plotOutput("plot2")
        )
      )
    )
  )
)

server <- function(input, output) {

  output$description <- renderText({
    switch(input$analysis,
           pca = "Principal Components Analysis reduces dimensionality and reveals latent structure among salary predictors.",
           fa = "Factor Analysis identifies latent constructs underlying the salary predictors.",
           cluster = "Model-based clustering groups individuals using Gaussian mixture models selected by BIC.",
           lda = "Linear Discriminant Analysis classifies individuals into salary-level groups using numeric predictors."
    )
  })

  analysis_result <- reactive({
    req(input$analysis)

    # CLEAN THE DATA FIRST
    data_clean <- clean_data(
      salary,
      impute_mean = TRUE,
      drop_na = FALSE,
      denoise = TRUE,
      remove_outliers = TRUE
    )

    if (input$analysis == "pca") {
      pca_analysis(data_clean)

    } else if (input$analysis == "fa") {
      factor_analysis(data_clean, factors = input$factors)

    } else if (input$analysis == "cluster") {
      cluster_mclust(data_clean)

    } else if (input$analysis == "lda") {
      lda_analysis(data_clean)
    }
  })

  # -------------------------
  # CLEANING SUMMARY TABLE
  # -------------------------
  output$cleaning_table <- renderTable({
    res <- analysis_result()
    if (!is.null(res$cleaned_data_summary)) res$cleaned_data_summary
  })

  # -------------------------
  # FINDINGS TABLE
  # -------------------------
  output$findings_table <- renderTable({
    res <- analysis_result()
    if (!is.null(res$findings_table)) res$findings_table
  })

  # -------------------------
  # PLOTS
  # -------------------------
  output$plot1 <- renderPlot({
    res <- analysis_result()

    if (!is.null(res$scree_plot)) {
      print(res$scree_plot)
    } else if (!is.null(res$cluster_plot)) {
      print(res$cluster_plot)
    } else if (!is.null(res$lda_plot)) {
      print(res$lda_plot)
    }
  })

  output$plot2 <- renderPlot({
    res <- analysis_result()

    if (!is.null(res$biplot)) {
      print(res$biplot)
    } else if (!is.null(res$accuracy_plot)) {
      print(res$accuracy_plot)
    }
  })
}

shinyApp(ui = ui, server = server)
