# global.R
library(shinydashboard)
library(shiny)
library(DT)
library(ggplot2)
library(dplyr)
library(rpivotTable)
library(shinyjqui)  # for drag & drop functionality
library(scales)
library(broom)

library(GGally)
library(ggmosaic)    # or library(vcd) for mosaic alternatives
library(survival)
library(survminer)


# Read the dataset from the data/ folder
framingham <- read.csv("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/DataScienceCourse/DataScienceMasterClassShare/Slides/Week6/framingham_dashboard_v2/data/framingham.csv", stringsAsFactors = FALSE)

#GCA <- read.csv("/Users/cjlong/Library/CloudStorage/OneDrive-BournemouthUniversity/UHDProjects/GCA/GCAdata2022_anonymised.csv", stringsAsFactors = FALSE)

