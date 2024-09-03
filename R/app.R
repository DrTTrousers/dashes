library(shiny)
library(shinydashboard)
library(bs4Dash)
library(fresh)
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
  title = "P3-C1-000",
  dashboardHeader(
    title = dashboardBrand(
                      title = "DARWIN P3-C1-000",
                      color = "primary",
                      href = "https://github.com/darwin-eu-studies",
                      #image = "https://fontawesome.com/icons/house?f=classic&s=solid"
                    )
  ),
  fullscreen = TRUE,
  controlbar = dashboardControlbar(collapsed = TRUE, div(class ="p-3", skinSelector())),
  dashboardSidebar(
    width = 600,
    sidebarMenu(
      # Menu Items
      menuItem(
        icon = icon("circle-info"),
        text = "Background",
        tabName = "background"
      ),
      menuItem(
        icon = icon("circle-info"),
        text = "Databases",
        tabName = "database_details"
      ),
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
    #use_theme(mytheme), # Use custom theme
    tabItems(
      tabItem(
        tabName = "background",
        width = 12,
        box(
          title="Background",
          status = "info",
          solidHeader = TRUE,
          width = 12,
          #height = "1cm",
          collapsible = TRUE,
          collapsed = FALSE,
          h2("P3-C1-000 "),
          h3("Study Background"),
          h4("An analysis of drug products and patient characteristics."),
          p("This project focuses on understanding ...")
        )
        ),
      tabItem(
        tabName = "database_details",
        width = 12,
        h2("Database Details"),
        tabsetPanel(
          type="tabs",
          tabPanel("Study databases", icon = icon("th"),demographicsUI("demographicsTable",demographics))
        )
      ),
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
