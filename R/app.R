library(shiny)
library(shinydashboard)
library(bslib)
library(readr)
library(shinyWidgets)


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
        # Study Background
        text = "Demographics",
        tabName = "demographics",
        menuSubItem(text = "Demographics Table",
                    tabName = "demographics_table")
      )
    )
  ),
  dashboardBody(
    tabItems(
        tabItem(
          tabName = "demographics_table",
          box(
            width = 12,
            h2("Demographics"),
            tabsetPanel(
              type="tabs",
              tabPanel("Demographics", icon = icon("th"),demographicsUI("demographicsTable",demographics)),
              tabPanel("Table2", icon = icon("th"),demographicsUI("tab2",demographics))
            )
          )
        )

    )
  )

)




server <- function(input,output,session) {
  demographicsServer("demographicsTable",data=demographics)
  demographicsServer("tab2",data=head(demographics))

}

shinyApp(ui,server)
