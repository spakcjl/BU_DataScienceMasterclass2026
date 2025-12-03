# modules/advanced_visualization_module.R

advancedVisualizationUI <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      # Choose one of four advanced plot types
      selectInput(ns("advPlotType"), "Select Advanced Plot Type",
                  choices = c("Box/Violin Plot", 
                              "Pair Plots / Correlation Matrix", 
                              "Stacked Bar / Mosaic Plot")), 
      #                        "Kaplan-Meier Survival")),
      
      # Conditional UI: Boxplot/Violin
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Box/Violin Plot'", ns("advPlotType")),
        selectInput(ns("bvNumeric"), "Select Numeric Variable", choices = NULL),
        selectInput(ns("bvGroup"), "Select Grouping Variable", choices = NULL),
        radioButtons(ns("bvType"), "Choose Plot Type", 
                     choices = c("Boxplot", "Violin"), selected = "Boxplot"),
        checkboxInput(ns("bvShowPoints"), "Overlay Points", value = FALSE)
      ),
      
      # Conditional UI: Pair Plots / Correlation Matrix
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Pair Plots / Correlation Matrix'", ns("advPlotType")),
        selectInput(ns("pairVars"), "Select Continuous Variables", 
                    choices = NULL, multiple = TRUE),
        radioButtons(ns("pairType"), "Choose Display Type",
                     choices = c("Pair Plot", "Correlation Matrix"), selected = "Pair Plot")
      ),
      
      # Conditional UI: Stacked Bar / Mosaic
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Stacked Bar / Mosaic Plot'", ns("advPlotType")),
        selectInput(ns("catVars"), "Select Categorical Variables", choices = NULL, multiple = TRUE),
        radioButtons(ns("barType"), "Choose Plot Type",
                     choices = c("Stacked Bar", "Mosaic"), selected = "Stacked Bar")
      ),
      
      # Conditional UI: Kaplan-Meier Survival
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Kaplan-Meier Survival'", ns("advPlotType")),
        selectInput(ns("timeVar"), "Time Variable", choices = NULL),
        selectInput(ns("eventVar"), "Event Variable (0/1)", choices = NULL),
        selectInput(ns("kmGroup"), "Grouping Variable", choices = NULL)
      ),
      
      # (Optional) Download Button for exporting the advanced plot
      downloadButton(ns("downloadPlot"), "Download Advanced Plot & Code")
    ),
    mainPanel(
      plotOutput(ns("advPlotOutput"), height = "600px"),
      verbatimTextOutput(ns("advCodePreview"))
    )
  )
}

advancedVisualizationServer <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    
    # Dynamically update choices based on data
    observe({
      df <- data_reactive()
      if (is.null(df) || !is.data.frame(df)) return()
      varNames <- names(df)
      
      # For numeric vs. categorical separation (optional):
      numericVars <- varNames[sapply(df, is.numeric)]
      factorVars  <- varNames[sapply(df, function(x) is.factor(x) || is.character(x))]
      
      updateSelectInput(session, "bvNumeric", choices = numericVars)
      updateSelectInput(session, "bvGroup", choices = factorVars)
      updateSelectInput(session, "pairVars", choices = numericVars)
      updateSelectInput(session, "catVars", choices = factorVars)
      updateSelectInput(session, "timeVar", choices = numericVars)
      updateSelectInput(session, "eventVar", choices = varNames)
      updateSelectInput(session, "kmGroup", choices = varNames)
    })
    
    # Reactive expression for the advanced plot
    advPlot <- reactive({
      req(data_reactive())
      df <- data_reactive()
      req(input$advPlotType)
      
      # We’ll create a plot object p
      p <- NULL
      
      if (input$advPlotType == "Box/Violin Plot") {
        req(input$bvNumeric, input$bvGroup)
        # Convert group to factor if not already
        df[[input$bvGroup]] <- as.factor(df[[input$bvGroup]])
        
        if (input$bvType == "Boxplot") {
          p <- ggplot(df, aes_string(x = input$bvGroup, y = input$bvNumeric)) +
            geom_boxplot()
          if (input$bvShowPoints) {
            p <- p + geom_jitter(width = 0.2, alpha = 0.7)
          }
        } else {
          # Violin
          p <- ggplot(df, aes_string(x = input$bvGroup, y = input$bvNumeric)) +
            geom_violin(trim = FALSE)
          if (input$bvShowPoints) {
            p <- p + geom_jitter(width = 0.2, alpha = 0.7)
          }
        }
        
        p <- p + labs(title = paste(input$bvType, "of", input$bvNumeric, "by", input$bvGroup))
        
      } else if (input$advPlotType == "Pair Plots / Correlation Matrix") {
        req(input$pairVars)
        validate(need(length(input$pairVars) >= 2, "Select at least two numeric variables."))
        print(input$pairVars)
        subDF <- df[, input$pairVars, drop = FALSE]
        
        if (input$pairType == "Pair Plot") {
          # Use GGally::ggpairs on the numeric columns
          p <- GGally::ggpairs(subDF)
        } else {
          # Let ggcorr() compute correlation from subDF
          p <- GGally::ggcorr(
            data = subDF,
            label = TRUE,
            hjust = 1,
            size = 4,
            layout.exp = 1,
            method = c("pairwise.complete.obs", "pearson"),  # or your chosen method
            name = "corr"  # legend title
          )
        }
      
        
      } else if (input$advPlotType == "Stacked Bar / Mosaic Plot") {
        req(input$catVars)
        validate(need(length(input$catVars) >= 2, "Select at least two categorical variables."))
        
        if (input$barType == "Stacked Bar") {
          # For stacked bar, we can do something like:
          # We'll take the first two selected vars for demonstration
          var1 <- input$catVars[1]
          var2 <- input$catVars[2]
          df[[var1]] <- as.factor(df[[var1]])
          df[[var2]] <- as.factor(df[[var2]])
          p <- ggplot(df, aes_string(x = var1, fill = var2)) +
            geom_bar(position = "fill") +
            labs(y = "Proportion") +
            ggtitle(paste("Stacked Bar of", var1, "by", var2))
        } else {
          # Mosaic Plot (using ggmosaic or vcd)
          # Example with ggmosaic
          validate(need(requireNamespace("ggmosaic", quietly = TRUE), 
                        "Please install ggmosaic for Mosaic Plots."))
          var1 <- input$catVars[1]
          var2 <- input$catVars[2]
          df[[var1]] <- as.factor(df[[var1]])
          df[[var2]] <- as.factor(df[[var2]])
          # 1. Compute the contingency table with counts and proportions
          ct <- df %>%
            count(!!sym(var1), !!sym(var2)) %>%
            group_by(!!sym(var1)) %>%
            mutate(pct_within = n / sum(n)) %>%  # Proportion within each var1 group
            ungroup() %>%
            mutate(prop = n / sum(n))            # Overall proportion
          
          # 2. Compute x-axis boundaries for each level of var1
          var1_totals <- ct %>%
            group_by(!!sym(var1)) %>%
            summarize(total = sum(n)) %>%
            ungroup() %>%
            mutate(pct = total / sum(total)) %>% 
            arrange(!!sym(var1)) %>%
            mutate(xmin = lag(cumsum(pct), default = 0),
                   xmax = cumsum(pct)) %>%
            select(!!sym(var1), xmin, xmax)
          
          # 3. Merge the x boundaries back into the contingency table and compute y boundaries
          ct <- ct %>%
            left_join(var1_totals, by = var1) %>%
            group_by(!!sym(var1)) %>%
            arrange(!!sym(var2)) %>%  # Adjust ordering if needed
            mutate(ymin = lag(cumsum(pct_within), default = 0),
                   ymax = cumsum(pct_within)) %>%
            ungroup() %>%
            mutate(mid_x = (xmin + xmax) / 2,
                   mid_y = (ymin + ymax) / 2,
                   # Create a label that includes the absolute count and the overall proportion formatted as a percentage.
                   label = paste0(n, "\n", percent(prop, accuracy = 1)))
          
          # 4. Create your mosaic plot
          p <- ggplot(data = df) +
            ggmosaic::geom_mosaic(aes_string(x = paste0("product(", var1, ")"),
                                             fill = var2),
                                  na.rm = TRUE) +
            labs(title = "Mosaic Plot", x = var1, y = var2)
          
          # 5. Overlay the computed labels (absolute count and proportion) onto the plot
          p <- p + geom_text(data = ct,
                        aes(x = mid_x, y = mid_y, label = label),
                        size = 8,      # Adjust for desired large font
                        color = "black")
          
          
          # p <- ggplot(data = df) +
          #   ggmosaic::geom_mosaic(aes_string(x = paste0("product(", var1, ")"),
          #                                    fill = var2),
          #                         na.rm = TRUE) +
          #   labs(title = "Mosaic Plot",
          #        x = var1, y = var2)
          # 
          # plot_data <- ggplot_build(p)$data[[1]]
          # 
          # # Compute midpoints for text placement
          # plot_data$mid_x <- (plot_data$xmin + plot_data$xmax) / 2
          # plot_data$mid_y <- (plot_data$ymin + plot_data$ymax) / 2
          # 
          # # Compute tile count from tile area:
          # # (tile area) = (xmax - xmin) * (ymax - ymin) which approximates the relative frequency.
          # total_obs <- nrow(df)
          # plot_data$count <- round((plot_data$xmax - plot_data$xmin) * 
          #                            (plot_data$ymax - plot_data$ymin) * total_obs)
          # 
          # # Overlay text labels with large font size
          # p<-p + geom_text(data = plot_data,
          #               aes(x = mid_x, y = mid_y, label = count),
          #               size = 8,  # Adjust size for large font
          #               color = "black")
          # 
        }
        
      } else if (input$advPlotType == "Kaplan-Meier Survival") {
        req(input$timeVar, input$eventVar, input$kmGroup)
        # We assume eventVar is coded 0/1, timeVar is numeric
        # Use survival + survminer
        validate(need(requireNamespace("survival", quietly = TRUE) &&
                        requireNamespace("survminer", quietly = TRUE),
                      "Please install survival and survminer for Kaplan-Meier curves."))
        
        # Fit the survival object
        surv_formula <- as.formula(paste0("Surv(", input$timeVar, ", ", input$eventVar, ") ~ ", input$kmGroup))
        fit <- survival::survfit(surv_formula, data = df)
        
        # Plot with ggsurvplot from survminer
        p <- survminer::ggsurvplot(fit, data = df,
                                   risk.table = TRUE, conf.int = TRUE,
                                   legend.title = input$kmGroup,
                                   ggtheme = theme_minimal())
        # ggsurvplot returns a list with plot + table, etc.
        # We'll just display the main plot here. 
        return(p$plot)
      }
      
      p
    })
    
    # Render the advanced plot
    output$advPlotOutput <- renderPlot({
      req(advPlot())
      # For KM with ggsurvplot, advPlot() might return a ggplot or a list. Check:
      plot_obj <- advPlot()
      if (inherits(plot_obj, c("ggplot", "ggmatrix"))) {
        print(plot_obj)
      }
    })
    
    # Show code snippet or interpretation
    output$advCodePreview <- renderPrint({
      # You can generate a code snippet based on input$advPlotType.
      # For brevity, we’ll just show a simple message. Expand as needed.
      if (input$advPlotType == "Box/Violin Plot") {
        cat("# Code to create a box/violin plot, e.g.\n",
            "ggplot(df, aes(x = groupVar, y = numericVar)) +\n",
            "  geom_boxplot() or geom_violin()\n")
      } else if (input$advPlotType == "Pair Plots / Correlation Matrix") {
        cat("# Use GGally for pair plots or correlation matrix, e.g.\n",
            "GGally::ggpairs(df[, c('var1', 'var2', 'var3')])\n")
      } else if (input$advPlotType == "Stacked Bar / Mosaic Plot") {
        cat("# For stacked bar:\n",
            "ggplot(df, aes(x = catVar1, fill = catVar2)) +\n",
            "  geom_bar(position = 'fill')\n\n",
            "# For mosaic (ggmosaic):\n",
            "ggplot(df) +\n",
            "  geom_mosaic(aes(x = product(catVar1, catVar2), fill = catVar2))\n")
      } else if (input$advPlotType == "Kaplan-Meier Survival") {
        cat("# Use survival + survminer, e.g.\n",
            "fit <- survfit(Surv(timeVar, eventVar) ~ groupVar, data = df)\n",
            "ggsurvplot(fit, data = df, conf.int = TRUE, risk.table = TRUE)\n")
      }
    })
    
    # Download handler for the advanced plot
    output$downloadPlot <- downloadHandler(
      filename = function() {
        paste0("advanced_plot_", Sys.Date(), ".zip")
      },
      content = function(file) {
        tmpdir <- tempdir()
        oldwd <- setwd(tmpdir)
        on.exit(setwd(oldwd), add = TRUE)
        
        # Attempt to save the plot (if it's a ggplot)
        plot_obj <- isolate(advPlot())
        plot_file <- "advanced_plot.png"
        
        if (inherits(plot_obj, "ggplot")) {
          ggsave(plot_file, plot = plot_obj, width = 8, height = 6, dpi = 300)
        } else {
          # For KM, we might have a ggsurvplot object
          if (is.list(plot_obj) && inherits(plot_obj$plot, "ggplot")) {
            ggsave(plot_file, plot = plot_obj$plot, width = 8, height = 6, dpi = 300)
          }
        }
        
        # Save code snippet
        code_file <- "repro_code.R"
        code_text <- "# Here you can generate a code snippet based on advPlotType.\n"
        writeLines(code_text, con = code_file)
        
        # Save data
        data_file <- "data.csv"
        write.csv(isolate(data_reactive()), data_file, row.names = FALSE)
        
        zip(zipfile = file, files = c(plot_file, code_file, data_file))
      },
      contentType = "application/zip"
    )
  })
}
