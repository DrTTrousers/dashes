library(shiny)
library(shinydashboard)
library(bslib)
library(readr)
library(shinyWidgets)
library(reactable)
library(dplyr)
library(tidyr)

source("demographicsModule.R")
source("global.R")


cdm_names <- c("German Disease Analyzer 202312","IPCI")
demographics <- read_csv("data/demographics.csv")

ui <- dashboardPage(

  dashboardHeader(title = "title"),
  dashboardSidebar(
    width = 400,
    sidebarMenu(
      # Menu Items
      menuItem(
        icon = icon("user"),
        text = "Characteristics",
        tabName = "characteristics",
        menuSubItem(text = "Demographics Table",
                    tabName = "demographics_table")
      )
    )
  ),
  dashboardBody(
    tabItems(
        tabItem(
          tabName = "demographics_table",
            width = 12,
            h2("Characteristics"),
            tabsetPanel(
              type="tabs",
              tabPanel("Tables", icon = icon("th"),demographicsUI("demographicsTable",demographics)),
              tabPanel("Plots", icon = icon("chart-line"),demographicsUI("tab2",demographics))
            )

        )

    )
  )

)




server <- function(input,output,session) {
  demographicsServer("demographicsTable",data=demographics)
  demographicsServer("tab2",data=demographics)

}

shinyApp(ui,server)
