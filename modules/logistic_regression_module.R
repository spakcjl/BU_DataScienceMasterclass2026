# modules/logistic_regression_module.R

# =========================
# UI Function
# =========================
logisticRegressionUI <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h3("Logistic Regression Modeling"),
      helpText("Select your outcome (binary) and explanatory variables, then click 'Fit Model' to view results and interpretations."),
      helpText("For Framingham, predictor variables could be all of Age, Sex, Cholesterol, Blood Pressure, Smoking status, Diabetes, BMI"),
      # Outcome variable (binary: factor with two levels, or 0/1 numeric)
      selectInput(ns("outcomeVar"), "Outcome Variable (Binary)", choices = NULL),
      
      # Multiple predictor variables
      selectInput(ns("predictorVars"), "Predictor Variables", choices = NULL, multiple = TRUE),
      
      # Action button to fit the model
      actionButton(ns("fitModel"), "Fit Model", icon = icon("play")),
      
      br(),
      helpText("After fitting the model, check the tabs in the main panel for summary, odds ratios, interpretation, and a visualization.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Model Summary", verbatimTextOutput(ns("modelSummary"))),
        tabPanel("Odds Ratios", DT::DTOutput(ns("oddsTable"))),
        tabPanel("Interpretation", 
                 htmlOutput(ns("interpretation"))),
        tabPanel("Visualization", 
                 plotOutput(ns("logisticPlot"), height = "400px"))
      )
    )
  )
}

# =========================
# Server Function
# =========================
logisticRegressionServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    # 1) Dynamically update selectInputs based on dataset columns
    observe({
      df <- data_reactive()
      if (is.null(df) || !is.data.frame(df)) return()
      
      varNames <- names(df)
      
      # In a real app, you might filter for numeric vs. factor, etc.
      updateSelectInput(session, "outcomeVar", choices = varNames)
      updateSelectInput(session, "predictorVars", choices = varNames)
    })
    
    # 2) Reactive expression to fit the logistic model when user clicks "Fit Model"
    modelFit <- eventReactive(input$fitModel, {
      df <- data_reactive()
      req(input$outcomeVar, input$predictorVars)
      
      # Build formula: outcome ~ predictor1 + predictor2 + ...
      formulaText <- paste(input$outcomeVar, "~", paste(input$predictorVars, collapse = " + "))
      mod <- glm(as.formula(formulaText), data = df, family = binomial)
      mod
    })
    
    # 3) Display a summary of the fitted model
    output$modelSummary <- renderPrint({
      mod <- modelFit()
      req(mod)
      summary(mod)
    })
    
    # 4) Display odds ratios + confidence intervals in a DT table
    output$oddsTable <- DT::renderDT({
      mod <- modelFit()
      req(mod)
      # We'll need the broom package for tidy() and conf.int
      # install.packages("broom") if needed
      library(broom)
      tidy_mod <- tidy(mod, conf.int = TRUE, exponentiate = TRUE)  # exponentiate=TRUE -> OR
      # Rename columns for clarity
      # e.g., estimate -> OR, conf.low -> OR_LowerCI, conf.high -> OR_UpperCI
      colnames(tidy_mod) <- c("Term", "Coefficient", "Std.Error", "Statistic", "P.Value", 
                              "OR_LowerCI", "OR_UpperCI")
      # Return as a datatable
      DT::datatable(tidy_mod, options = list(pageLength = 5))
    })
    
    # 5) Provide an interpretation in plain text/HTML
    output$interpretation <- renderUI({
      mod <- modelFit()
      req(mod)
      HTML("
      <p><strong>Interpreting Logistic Regression:</strong></p>
      <ul>
        <li>An Odds Ratio (OR) > 1 indicates an increased odds of the outcome for a one-unit increase in the predictor.</li>
        <li>An OR < 1 indicates decreased odds.</li>
        <li>Confidence intervals that cross 1 are typically not statistically significant.</li>
        <li>P-values < 0.05 may indicate statistically significant predictors.</li>
      </ul>
      <p>Use these results to identify potential risk factors and assess how each predictor influences the binary outcome.</p>
      ")
    })
    
    # 6) Visualization: For demonstration, a partial effect plot of the first predictor
    output$logisticPlot <- renderPlot({
      mod <- modelFit()
      req(mod)
      df <- data_reactive()
      # If the user has selected multiple predictors, we can illustrate partial effect of the first
      if (length(input$predictorVars) < 1) return(NULL)
      
      library(ggplot2)
      predVar <- input$predictorVars[1]
      
      # We'll create a small partial effect plot by varying predVar across its range
      # and holding other variables at typical values (if numeric, median or mean).
      # For simplicity, let's do a basic approach:
      newData <- df
      # Sort by predVar for a line plot
      newData <- newData[order(newData[[predVar]]), ]
      
      # Predict the probability
      newData$.fitted <- predict(mod, newdata = newData, type = "response")
      
      ggplot(newData, aes_string(x = predVar, y = ".fitted")) +
        geom_line(color = "blue") +
        geom_point(alpha = 0.5) +
        labs(
          x = predVar,
          y = "Predicted Probability",
          title = paste("Partial Effect of", predVar),
          subtitle = "Holding other variables at their observed values (approx.)"
        ) +
        theme_minimal(base_size = 14)
    })
  })
}
