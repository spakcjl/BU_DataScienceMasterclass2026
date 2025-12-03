# app.R

# No need to load libraries here—they’re loaded in global.R.
# Source your modules:

source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/global.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/data_inspection_module.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/data_cleaning_module.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/data_visualisation_module.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/data_preparation_module.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/advanced_visualization_module.R")
source("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/modules/logistic_regression_module.R")

# Create a reactive data object using the dataset loaded in global.R
data_reactive <- reactiveVal(framingham)


ui <- dashboardPage(
  dashboardHeader(
    title = "BU MRes Insights Program 2025",
    titleWidth = 400
  ),
  dashboardSidebar(
    sidebarMenu(
      menuItem("1. Data Inspection", tabName = "inspection", icon = icon("table")),
      menuItem("2. Data Cleaning", tabName = "cleaning", icon = icon("wrench")),
      #menuItem("3. Data Preparation", tabName = "preparation", icon = icon("filter")),
      #menuItem("3. Visualization (Exploratory Data Analysis)", tabName = "visualization", icon = icon("chart-bar")),
      menuItem(
        text = HTML("3. Visualization (Exploratory<br/>Data Analysis)"),
        tabName = "visualization",
        icon = icon("chart-bar")
      ),
      menuItem("4. Advanced Visualization", tabName = "advviz", icon = icon("chart-line")),
      menuItem("5. Logistic Regression", tabName = "logreg", icon = icon("stethoscope"))
      # Add additional menu items for other pages as needed.
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
      .subtitle {
        font-size: 18px;
        text-align: center;
        margin-top: 10px;
        margin-bottom: 20px;
      }
    "))
    ),
    div(class = "subtitle", "Data Science Workflow"),
    tabItems(
      tabItem(tabName = "inspection", dataInspectionUI("inspect")),
      tabItem(tabName = "cleaning", dataCleaningUI("clean")),
      #tabItem(tabName = "preparation", dataPreparationUI("prep")),
      tabItem(tabName = "visualization", dataVisualizationUI("viz")),
      tabItem(tabName = "advviz", advancedVisualizationUI("adv")),
      tabItem(tabName = "logreg", logisticRegressionUI("logReg"))
    )
  )
)

server <- function(input, output, session) {
  dataInspectionServer("inspect", data_reactive)
  dataCleaningServer("clean", data_reactive)
  #prep_data <- dataPreparationServer("prep", data_reactive)
  dataVisualizationServer("viz", data_reactive)
  advancedVisualizationServer("adv", data_reactive)
  logisticRegressionServer("logReg", data_reactive)
}

shinyApp(ui, server)
