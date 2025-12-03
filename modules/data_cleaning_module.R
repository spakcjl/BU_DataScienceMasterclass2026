# Data Cleaning Module UI (Updated with tagList)
dataCleaningUI <- function(id) {
  ns <- NS(id)
  tagList(
    # Top row: Undo button (movable and resizable)
    jqui_draggable(jqui_resizable(
      fluidRow(
        column(12,
               wellPanel(
                 h4("Step 1 : Trim Whitespace (Good Practice)"),
                 actionButton(ns("trimButton"), "Trim White Spaces from Character Columns")
               )
        )
      )
    )),
    # First row: Rename, Recode, Remove Columns
    fluidRow(
      column(4,
             jqui_resizable(
               wellPanel(
                 h4("Step 2 : Rename Variables (Aesthetics/Interpretability)"),
                 selectInput(ns("oldVarName"), "Select Variable to Rename", choices = NULL),
                 textInput(ns("newVarName"), "Enter New Variable Name"),
                 actionButton(ns("renameButton"), "Rename Variable")
               )
             )
      ),
      column(4,
             jqui_resizable(
               wellPanel(
                 h4("Step 3 : Recode Values (for Interpretability/Improved Graphics)"),
                 selectInput(ns("varRecode"), "Select Variable to Recode", choices = NULL),
                 textInput(ns("oldValue"), "Value to Replace"),
                 textInput(ns("newValue"), "New Value"),
                 actionButton(ns("recodeButton"), "Recode Value")
               )
             )
      ),
      column(4,
             jqui_resizable(
               wellPanel(
                 h4("Optional : Remove Columns (duplicated or unnecessary columns)"),
                 selectInput(ns("removeCols"), "Select Columns to Remove", choices = NULL, multiple = TRUE),
                 actionButton(ns("removeColumnsButton"), "Remove Selected Columns")
               )
             )
      )
    ),
    # Second row: Change Data Types, Filter Rows, Remove Duplicates
    fluidRow(
      column(4,
             jqui_resizable(
                 wellPanel(
                   h4("Step 4 : Change Data Types(EG Choose your Grouping variables)"),
                   selectInput(ns("varChangeType"), "Select Variable", choices = NULL),
                   selectInput(ns("newType"), "Select New Data Type", 
                               choices = c("Numeric", "Character", "Factor", "Date", "Logical"),
                               selected = "Numeric"),
                   actionButton(ns("changeTypeButton"), "Change Data Type")
                 ),
                 options = list(cancel = "input, select, textarea, button")
               )
      ),
      column(4,
             jqui_draggable(jqui_resizable(
               wellPanel(
                 h4("Optional : Filter Rows"),
                 textInput(ns("filterCondition"), "Enter Filter Condition (e.g., age > 50)"),
                 actionButton(ns("filterButton"), "Apply Filter")
               )
             ))
      ),
      column(4,
             jqui_draggable(jqui_resizable(
               wellPanel(
                 h4("Optional : Remove Duplicates (Row duplicates)"),
                 actionButton(ns("removeDuplicatesButton"), "Remove Duplicate Rows")
               )
             ))
      )
    ),
    # Third row: Trim Whitespace and Data Snapshot
    fluidRow(
      column(4,
             jqui_draggable(jqui_resizable(
               wellPanel(
                 actionButton(ns("undoButton"), "Undo Last Change")
               )
             ))
      ),
    
      column(8,
             jqui_draggable(jqui_resizable(
               wellPanel(
                 h4("Data Snapshot"),
                 DT::dataTableOutput(ns("dataSnapshot"))
               )
             ))
      )
    ),
    # Fourth row: Code Preview for Data Cleaning
    fluidRow(
      column(12,
             jqui_draggable(jqui_resizable(
               wellPanel(
                 h4("Code Preview (Data Cleaning)"),
                 verbatimTextOutput(ns("cleaning_code"))
               )
             ))
      )
    )
  )
}


dataCleaningServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    
    # Initialize a history stack for undo functionality
    history <- reactiveVal(list())
    
    # Helper function to save the current state before a change
    saveState <- function() {
      current <- data_reactive()
      hist <- history()
      hist[[length(hist) + 1]] <- current
      history(hist)
    }
    
    # Update dynamic UI elements based on current data
    observe({
      df <- data_reactive()
      choices <- names(df)
      updateSelectInput(session, "oldVarName", choices = choices)
      updateSelectInput(session, "varRecode", choices = choices)
      updateSelectInput(session, "removeCols", choices = choices)
      updateSelectInput(session, "varChangeType", choices = choices)
    })
    
    # Rename Variables
    observeEvent(input$renameButton, {
      req(input$oldVarName, input$newVarName)
      saveState()  # Save state before applying the change
      df <- data_reactive()
      df <- df %>% dplyr::rename(!!input$newVarName := dplyr::all_of(input$oldVarName))
      data_reactive(df)
    })
    
    # Recode Values
    observeEvent(input$recodeButton, {
      req(input$varRecode, input$oldValue, input$newValue)
      saveState()
      df <- data_reactive()
      df[[input$varRecode]] <- ifelse(
        df[[input$varRecode]] == input$oldValue,
        input$newValue,
        df[[input$varRecode]]
      )
      data_reactive(df)
    })
    
    # Remove Columns
    observeEvent(input$removeColumnsButton, {
      req(input$removeCols)
      saveState()
      df <- data_reactive()
      df <- df[, !(names(df) %in% input$removeCols), drop = FALSE]
      data_reactive(df)
    })
    
    # Change Data Types
    observeEvent(input$changeTypeButton, {
      req(input$varChangeType, input$newType)
      saveState()
      df <- data_reactive()
      df[[input$varChangeType]] <- switch(input$newType,
                                          "Numeric" = as.numeric(df[[input$varChangeType]]),
                                          "Character" = as.character(df[[input$varChangeType]]),
                                          "Factor" = as.factor(df[[input$varChangeType]]),
                                          "Date" = as.Date(df[[input$varChangeType]]),
                                          "Logical" = as.logical(df[[input$varChangeType]])
      )
      data_reactive(df)
    })
    
    # Filter Rows
    observeEvent(input$filterButton, {
      req(input$filterCondition)
      saveState()
      df <- data_reactive()
      new_df <- tryCatch({
        subset(df, eval(parse(text = input$filterCondition)))
      }, error = function(e) {
        showNotification("Invalid filter condition", type = "error")
        df
      })
      data_reactive(new_df)
    })
    
    # Remove Duplicates
    observeEvent(input$removeDuplicatesButton, {
      saveState()
      df <- data_reactive()
      df <- df[!duplicated(df), ]
      data_reactive(df)
    })
    
    # Trim Whitespace for Character Columns
    observeEvent(input$trimButton, {
      saveState()
      df <- data_reactive()
      char_cols <- sapply(df, is.character)
      df[, char_cols] <- lapply(df[, char_cols, drop = FALSE], trimws)
      data_reactive(df)
    })
    
    output$dataSnapshot <- renderDT({
      df <- data_reactive()  # assuming data_reactive() is your reactive dataset
      snapshot_df <- data.frame(
        Variable = names(df),
        Type = sapply(df, function(x) paste(class(x), collapse = ", ")),
        Samples = sapply(df, function(x) paste(head(x, 20), collapse = ", "))
      )
      datatable(snapshot_df, options = list(scrollX = TRUE), rownames = FALSE)
    })
    
    output$cleaning_code <- renderPrint({
      cat(
        "# Data Cleaning Actions\n",
        "# Rename: df <- df %>% rename(new_name = old_name)\n",
        "# Recode: df[[var]] <- ifelse(df[[var]] == oldValue, newValue, df[[var]])\n",
        "# Filter: df <- subset(df, eval(parse(text = condition)))\n",
        "# Remove Duplicates: df <- df[!duplicated(df), ]\n",
        "# Trim Whitespace: df[, sapply(df, is.character)] <- lapply(df[, sapply(df, is.character), drop = FALSE], trimws)\n",
        "# Remove NA Rows: df <- na.omit(df)\n",
        "# Change Type: df[[var]] <- as.numeric/character/factor/Date/logical(df[[var]])\n",
        "# Undo: Revert to the previous state from the history stack\n"
      )
    })
    
    # Remove NA Rows
    observeEvent(input$removeNA_button, {
      saveState()
      df <- data_reactive()
      if (input$removeNA_var == "All Variables") {
        df <- na.omit(df)
      } else {
        df <- df[!is.na(df[[input$removeNA_var]]), ]
      }
      data_reactive(df)
    })
    
    # Undo Last Change
    observeEvent(input$undoButton, {
      hist <- history()
      if (length(hist) > 0) {
        lastState <- hist[[length(hist)]]
        data_reactive(lastState)
        history(hist[-length(hist)])
        showNotification("Undo successful", type = "message")
      } else {
        showNotification("No more undo steps available", type = "warning")
      }
    })
    
  })
}

