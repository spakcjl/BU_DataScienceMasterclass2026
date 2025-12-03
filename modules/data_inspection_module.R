# modules/data_inspection_module.R

dataInspectionUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    jqui_draggable(jqui_resizable(box(title = "Data Summary", width = 6, status = "primary",
        verbatimTextOutput(ns("data_summary"))))
    ),
    jqui_draggable(jqui_resizable(box(title = "Dataset Structure", width = 6, status = "primary",
        verbatimTextOutput(ns("data_structure"))))
    ),
    jqui_draggable(jqui_resizable(box(title = "Code Preview (Overview)", width = 6, status = "info",
        verbatimTextOutput(ns("overview_code"))))
    ),
    jqui_draggable(jqui_resizable(box(title = "Interactive Data Table", width = 6, status = "info",
        DTOutput(ns("data_table"))))
    ),
    jqui_draggable(jqui_resizable(box(title = "Missing Data Visualization", width = 12, status = "warning",
        plotOutput(ns("missing_plot"))))
    )
  )
}

dataInspectionServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    # Summary of dataset
    output$data_summary <- renderPrint({
      summary(data_reactive())
    })
    
    # Structure of dataset
    output$data_structure <- renderPrint({
      str(data_reactive())
    })
    
    # Data table with horizontal scrolling
    output$data_table <- renderDT({
      datatable(data_reactive(), options = list(scrollX = TRUE))
    })
    
    # Missing data plot
    output$missing_plot <- renderPlot({
      df <- data_reactive()
      missing_df <- data.frame(
        Variable = names(df),
        MissingPercent = round(sapply(df, function(x) mean(is.na(x))) * 100, 2)
      )
      ggplot(missing_df, aes(x = reorder(Variable, MissingPercent), y = MissingPercent)) +
        geom_bar(stat = "identity", fill = "steelblue") +
        coord_flip() +
        labs(title = "Missing Data Percentage by Variable", 
             x = "Variable", y = "Missing (%)") +
        theme_minimal(base_size = 14)
    })
    
    # Code preview for inspection
    output$overview_code <- renderPrint({
      cat(
        "# Load dataset\n",
        "framingham <- read.csv('data/framingham_subset.csv', stringsAsFactors = FALSE)\n\n",
        "# Summary\n",
        "summary(framingham)\n\n",
        "# Structure\n",
        "str(framingham)\n\n",
        "# Data Table\n",
        "datatable(framingham, options = list(scrollX = TRUE))\n"
      )
    })
  })
}
