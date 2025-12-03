# modules/data_preparation_module.R

dataPreparationUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    fluidRow(
      box(
        title = "Subset Data", width = 6, status = "primary",
        textInput(ns("filterCondition"), "Filter Condition (e.g., age > 50)", value = ""),
        actionButton(ns("applyFilter"), "Apply Filter"),
        actionButton(ns("resetData"), "Reset to Full Data")
      ),
      box(
        title = "Pivot Table", width = 6, status = "info",
        rpivotTableOutput(ns("pivotTable"))
      )
    ),
    fluidRow(
      box(
        title = "Prepared Data Snapshot", width = 12, status = "warning",
        DTOutput(ns("preparedDataTable"))
      )
    )
  )
}

dataPreparationServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    # Create a reactive value for the prepared data.
    # Initially, it is set to the full dataset provided by data_reactive.
    data_prepared <- reactiveVal(data_reactive())
    
    # If the full dataset changes (e.g., after data cleaning), update the prepared data.
    observe({
      data_prepared(data_reactive())
    })
    
    # Apply Filter: Update data_prepared based on the filter condition.
    observeEvent(input$applyFilter, {
      req(input$filterCondition)
      df <- data_reactive()
      new_df <- tryCatch({
        subset(df, eval(parse(text = input$filterCondition)))
      }, error = function(e) {
        showNotification("Invalid filter condition", type = "error")
        return(df)
      })
      data_prepared(new_df)
    })
    
    # Reset: Restore data_prepared to the full dataset.
    observeEvent(input$resetData, {
      data_prepared(data_reactive())
    })
    
    # Render interactive pivot table using rpivotTable.
    output$pivotTable <- renderRpivotTable({
      rpivotTable(data_prepared())
    })
    
    # Render a snapshot of the prepared data.
    output$preparedDataTable <- renderDT({
      datatable(data_prepared(), options = list(scrollX = TRUE))
    })
    
    # Optionally, you can return the prepared data so later modules can use it.
    return(data_prepared)
  })
}
