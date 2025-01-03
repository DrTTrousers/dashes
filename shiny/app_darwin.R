library(shiny)
library(shinydashboard)
library(thematic)
library(dplyr)
library(readr)
library(here)
library(DT)
library(reactable)
library(shinyWidgets)
library(tidyr)
library(plotly)
library(shinycssloaders)
library(IncidencePrevalence)
library(ggplot2)
library(gt)
library(PatientProfiles)
library(lubridate)
library(future)
library(DiagrammeR)
library(DiagrammeRsvg)
library(rsvg)
library(here)
library(zoo)
library(scales)
library(glue)
library(visOmopResults)
library(CohortSurvival)


# Load data ---------------------------------------------------------------
source(here::here("shiny/R/preprocessing.R")) # load data preprocessing script for preparing input data.


utils_folder <- list.files(here::here("shiny/utils"), full.names = TRUE) # load utils
shiny_modules <- list.files(here("shiny/R"),pattern = "*.R",full.names = TRUE) # load shiny modules
sapply(utils_folder, source)
sapply(shiny_modules, source)


hue_colors <- scales::hue_pal()(30) # Use ggplot2 hue color palette for plots

thematic::thematic_shiny() # Change plot theme to match general "dark" or "light" theme



# Main UI -----------------------------------------------------------------

ui <- dashboardPage(

  dashboardHeader(title = "Dashboard"),
  skin = "blue",

  dashboardSidebar(
    collapsed = FALSE,
    width = 400,
    sidebar_content, # sidebarMenu items to select dashboard seccions loaded from 'R/sidebarMenu_items.R' script.
  ),

  dashboardBody(
    #use_theme(mytheme), # Use custom theme
    # Add custom css scripts for Plotly menu and window expansion
    tags$head( tags$style(HTML( ' /* Custom CSS for Plotly modebar */ .plotly .modebar { background: white !important; } .plotly .modebar path { fill: #59ACF0 !important; /* Change icon color */ } .box { display: felx; overflow-x: scroll; overflow-y: scroll; } .box-body { height: auto !important; width: auto !important; } ' )),
               tags$script(' var dimension = [0, 0]; $(document).on("shiny:connected", function(e) { dimension[0] = window.innerWidth; dimension[1] = window.innerHeight; Shiny.onInputChange("dimension", dimension); }); $(window).resize(function(e) { dimension[0] = window.innerWidth; dimension[1] = window.innerHeight; Shiny.onInputChange("dimension", dimension); }); ' ) ),

    tabItems(
      # Background Section -----------
      background_section_contents, # background 'tabItem' contents sourced from 'backgroundModule.R'

      # Database Details Section -----------
      tabItem(
        tabName = "database_details",
        h4("Study databases"),
        databaseDetailsUI(id = "databaseDetailsTable")
      ),

      # Incidence Section -----------
      tabItem(tabName = "incidence_results",
              h2("Indicence"),
              incidenceUI(id = "incidencePanels", data = incidence) # Render Incidence UI module
              )

    )
  )

)




# Server ------------------------------------------------------------------

server <- function(input,output,session) {

  # Call Database Details module back-end and 'databaseDetails' loaded from data/database_details.csv
  databaseDetailsServer("databaseDetailsTable",data = databaseDetails)

  # Call Incidence module back-end with id = "incidencePanels", and 'incidence' table loaded from data/incidence.csv
  incidenceServer("incidencePanels",data = incidence)

}

# Launch Shiny App
shinyApp(ui,server)
