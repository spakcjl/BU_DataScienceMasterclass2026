# modules/data_visualisation_module.R

dataVisualizationUI <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      selectInput(ns("plotType"), "Select Plot Type", 
                 # choices = c("Scatter Plot", "Histogram", "Boxplot", "Bar Chart", "Line Chart")),
                 choices = c("Scatter Plot", "Histogram", "Boxplot", "Bar Chart")),
      # Common customization inputs
      textInput(ns("plotTitle"), "Plot Title", value = "My Plot Title"),
      textInput(ns("plotSubtitle"), "Plot Subtitle", value = "My Plot Subtitle"),
      selectInput(ns("plotTheme"), "Select Theme", 
                  choices = c("Minimal", "Classic", "Gray", "BW"), selected = "Minimal"),
      sliderInput(ns("xAxisSize"), "X-axis Label Size", min = 8, max = 24, value = 14),
      sliderInput(ns("yAxisSize"), "Y-axis Label Size", min = 8, max = 24, value = 14),
      sliderInput(ns("titleSize"), "Plot Title Size", min = 10, max = 30, value = 18),
      
      # Specific customizations:
      # Scatter Plot Options
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Scatter Plot'", ns("plotType")),
        selectInput(ns("xvar"), "Select X-axis variable", choices = NULL),
        selectInput(ns("yvar"), "Select Y-axis variable", choices = NULL),
        sliderInput(ns("pointSize"), "Point Size", min = 1, max = 10, value = 3),
        sliderInput(ns("alpha"), "Alpha (Transparency)", min = 0, max = 1, value = 0.8, step = 0.1),
        checkboxInput(ns("scatterSmoother"), "Add Loess Smoother", value = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("scatterSmoother")),
          sliderInput(ns("loessSpan_scatter"), "Loess Span", min = 0.1, max = 1, value = 0.75, step = 0.05)
        )
      ),
      # Histogram Options
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Histogram'", ns("plotType")),
        selectInput(ns("histVar"), "Select Variable for Histogram", choices = NULL),
        sliderInput(ns("binSize"), "Binwidth", min = 1, max = 50, value = 5)
      ),
      # Boxplot Options
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Boxplot'", ns("plotType")),
        selectInput(ns("box_xvar"), "Select X-axis variable", choices = NULL),
        selectInput(ns("box_yvar"), "Select Y-axis variable", choices = NULL),
        selectInput(ns("colorPalette"), "Color Palette", 
                    choices = c("Default", "Pastel1", "Pastel2", "Set1", "Set2", "Set3", "Viridis"),
                    selected = "Default")
      ),
      # Bar Chart Options
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Bar Chart'", ns("plotType")),
        selectInput(ns("barVar"), "Select Categorical Variable", choices = NULL)
      ),
      # Line Chart Options
    conditionalPanel(
      condition = sprintf("input['%s'] == 'Line Chart'", ns("plotType")),
      selectInput(ns("line_xvar"), "Select X-axis variable", choices = NULL),
      selectInput(ns("line_yvar"), "Select Y-axis variable", choices = NULL),
      sliderInput(ns("linePointSize"), "Point Size", min = 1, max = 10, value = 3),
      sliderInput(ns("lineAlpha"), "Alpha (Transparency)", min = 0, max = 1, value = 0.8, step = 0.1),
      checkboxInput(ns("lineSmoother"), "Add Loess Smoother", value = TRUE),
      conditionalPanel(
        condition = sprintf("input['%s']", ns("lineSmoother")),
        sliderInput(ns("loessSpan_line"), "Loess Span", min = 0.1, max = 1, value = 0.75, step = 0.05)
      )
     ),
      # Download button for exporting plot and code
      downloadButton(ns("downloadPlot"), "Download Plot & Reproducible Code")
    ),
    mainPanel(
      plotOutput(ns("plot"))
    )
  )
}

dataVisualizationServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    
    # Update variable selections based on reactive data
    observe({
      vars <- names(data_reactive())
      updateSelectInput(session, "xvar", choices = vars)
      updateSelectInput(session, "yvar", choices = vars)
      updateSelectInput(session, "histVar", choices = vars)
      updateSelectInput(session, "box_xvar", choices = vars)
      updateSelectInput(session, "box_yvar", choices = vars)
      updateSelectInput(session, "barVar", choices = vars)
      updateSelectInput(session, "line_xvar", choices = vars)
      updateSelectInput(session, "line_yvar", choices = vars)
    })
    
    # Reactive expression for generating the plot
    currentPlot <- reactive({
      req(input$plotType)
      df <- data_reactive()
      
      # Choose the selected ggplot theme
      selected_theme <- switch(input$plotTheme,
                               "Minimal" = theme_minimal(base_size = 14),
                               "Classic" = theme_classic(base_size = 14),
                               "Gray"    = theme_gray(base_size = 14),
                               "BW"      = theme_bw(base_size = 14))
      
      # Common label customizations
      common_labs <- labs(
        title = input$plotTitle,
        subtitle = input$plotSubtitle,
        caption = "Data Source: dataset"
      )
      
      # Common theme adjustments for text sizes
      common_theme <- selected_theme +
        theme(
          plot.title = element_text(face = "bold", size = input$titleSize, hjust = 0.5),
          axis.title.x = element_text(size = input$xAxisSize, face = "bold"),
          axis.title.y = element_text(size = input$yAxisSize, face = "bold")
        )
      
      p <- NULL
      if(input$plotType == "Scatter Plot"){
        req(input$xvar, input$yvar)
        p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar)) +
          geom_point(size = input$pointSize, alpha = input$alpha) +
          labs(x = input$xvar, y = input$yvar) +
          common_labs + common_theme
        if(input$scatterSmoother){
          p <- p + geom_smooth(method = "loess", span = input$loessSpan_scatter, se = TRUE)
        }
      } else if(input$plotType == "Histogram"){
        req(input$histVar)
        mean_val <- mean(df[[input$histVar]], na.rm = TRUE)
        p <- ggplot(df, aes_string(x = input$histVar)) +
          geom_histogram(binwidth = input$binSize, fill = "orange", color = "white", alpha = 0.8) + 
          geom_density(aes(y = ..count..), color = "blue", size = 1, adjust = 1) + 
          geom_vline(xintercept = mean_val, color = "darkgreen", linetype = "dashed", size = 1) + 
          labs(x = input$histVar, y = "Count") +
          common_labs + common_theme
          #theme_minimal(base_size = 14) + theme(plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
          #plot.subtitle = element_text(face = "italic", size = 14, hjust = 0.5),axis.title = element_text(face = "bold"))
          
          #geom_histogram(binwidth = input$bins, fill = "orange", color = "white", alpha = 0.8) +
          #geom_density(aes(y = ..count..), color = "blue", size = 1, adjust = 1) +
          #geom_vline(xintercept = mean_val, color = "darkgreen", linetype = "dashed", size = 1) +
          #labs(x = input$histVar, y = "Count") +
          #common_labs + common_theme
      } else if(input$plotType == "Boxplot"){
        req(input$box_xvar, input$box_yvar)
        p <- ggplot(df, aes_string(
          x = paste0("as.factor(", input$box_xvar, ")"),
          y = input$box_yvar,
          fill = paste0("as.factor(", input$box_xvar, ")")
        )) +
          geom_boxplot(outlier.shape = 21, outlier.fill = "red", outlier.size = 3, alpha = 0.8) +
          labs(x = input$box_xvar, y = input$box_yvar) +
          common_labs + common_theme
        if (input$colorPalette != "Default") {
          p <- p + scale_fill_brewer(palette = input$colorPalette)
        }
      } else if(input$plotType == "Bar Chart"){
        req(input$barVar)
        p <- ggplot(df, aes_string(x = input$barVar)) +
          geom_bar(fill = "skyblue", color = "black", alpha = 0.8) +
          labs(x = input$barVar, y = "Count", title = "Bar Chart") +
          common_labs + common_theme
      } else if(input$plotType == "Line Chart"){
        req(input$line_xvar, input$line_yvar)
        p <- ggplot(df, aes_string(x = input$line_xvar, y = input$line_yvar)) +
          geom_line(color = "blue") +
          geom_point(size = input$linePointSize, alpha = input$lineAlpha) +
          labs(x = input$line_xvar, y = input$line_yvar, title = "Line Chart") +
          common_labs + common_theme
        if(input$lineSmoother){
          p <- p + geom_smooth(method = "loess", span = input$loessSpan_line, se = TRUE)
        }
      }
      p
    })
    
    output$plot <- renderPlot({
      req(currentPlot())
      print(currentPlot())
    })
    
    # Download handler to export the plot, reproducible code, and data
    output$downloadPlot <- downloadHandler(
      filename = function() {
        paste0("plot_export_", gsub(" ","_",Sys.time()), ".zip")
      },
      content = function(file) {
        # Create a temporary directory to store the files
        tmpdir <- tempdir()
        setwd(tmpdir)
        
        # Save the current plot as PDF
        plot_file <- "plot.pdf"
        ggsave(plot_file, plot = isolate(currentPlot()), device="pdf", width = 8, height = 6, dpi = 300)
        #ggsave(plot_file, plot = isolate(p), width = 8, height = 6, dpi = 300)
        
        # Generate reproducible code snippet
        code_file <- "repro_code.R"
        code_text <- paste0(
          "library(ggplot2)\n",
          "library(dplyr)\n\n",
          "# Load data\n",
          "data <- read.csv('data.csv', stringsAsFactors = FALSE)\n\n"
        )
        if (input$plotType == "Scatter Plot") {
          code_text <- paste0(code_text,
                              "ggplot(data, aes(x = '", input$xvar, "', y = '", input$yvar, "')) +\n",
                              "  geom_point(size = ", input$pointSize, ", alpha = ", input$alpha, ") +\n",
                              if(input$scatterSmoother) paste0("  geom_smooth(method = 'loess', span = ", input$loessSpan_scatter, ", se = TRUE) +\n") else "",
                              "  labs(title = '", input$plotTitle, "', subtitle = '", input$plotSubtitle, "', x = '", input$xvar, "', y = '", input$yvar, "') +\n",
                              "  theme_minimal(base_size = 14)\n")
        } else if (input$plotType == "Histogram") {
          code_text <- paste0(code_text,
                              "ggplot(data, aes(x = '", input$histVar, "')) +\n",
                              "  geom_histogram(binwidth = ", input$bins, ", fill = 'orange', color = 'white', alpha = 0.8) +\n",
                              "  geom_density(aes(y = ..count..), color = 'blue', size = 1) +\n",
                              "  geom_vline(xintercept = mean(data[['", input$histVar, "']], na.rm = TRUE), color = 'darkgreen', linetype = 'dashed', size = 1) +\n",
                              "  labs(title = '", input$plotTitle, "', subtitle = '", input$plotSubtitle, "', x = '", input$histVar, "', y = 'Count') +\n",
                              "  theme_minimal(base_size = 14)\n")
        } else if (input$plotType == "Boxplot") {
          code_text <- paste0(code_text,
                              "ggplot(data, aes(x = as.factor(", input$box_xvar, "), y = ", input$box_yvar, ")) +\n",
                              "  geom_boxplot(outlier.shape = 21, outlier.fill = 'red', outlier.size = 3, alpha = 0.8) +\n",
                              "  labs(title = '", input$plotTitle, "', subtitle = '", input$plotSubtitle, "', x = '", input$box_xvar, "', y = '", input$box_yvar, "') +\n",
                              "  theme_minimal(base_size = 14)\n")
          if (input$colorPalette != "Default") {
            code_text <- paste0(code_text, "  + scale_fill_brewer(palette = '", input$colorPalette, "')\n")
          }
        } else if (input$plotType == "Bar Chart") {
          code_text <- paste0(code_text,
                              "ggplot(data, aes(x = '", input$barVar, "')) +\n",
                              "  geom_bar(fill = 'skyblue', color = 'black', alpha = 0.8) +\n",
                              "  labs(title = '", input$plotTitle, "', subtitle = '", input$plotSubtitle, "', x = '", input$barVar, "', y = 'Count') +\n",
                              "  theme_minimal(base_size = 14)\n")
        } else if (input$plotType == "Line Chart") {
          code_text <- paste0(code_text,
                              "ggplot(data, aes(x = '", input$line_xvar, "', y = '", input$line_yvar, "')) +\n",
                              "  geom_line(color = 'blue') +\n",
                              "  geom_point(size = ", input$linePointSize, ", alpha = ", input$lineAlpha, ") +\n",
                              if(input$lineSmoother) paste0("  geom_smooth(method = 'loess', span = ", input$loessSpan_line, ", se = TRUE) +\n") else "",
                              "  labs(title = '", input$plotTitle, "', subtitle = '", input$plotSubtitle, "', x = '", input$line_xvar, "', y = '", input$line_yvar, "') +\n",
                              "  theme_minimal(base_size = 14)\n")
        }
        writeLines(code_text, con = code_file)
        
        data_file <- "data.csv"
        write.csv(isolate(data_reactive()), data_file, row.names = FALSE)
        
        files_to_zip <- c(plot_file, code_file, data_file)
        zip(zipfile = file, files = files_to_zip)
      },
      contentType = "application/zip"
    )
  })
}
