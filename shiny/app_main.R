library(shiny)
library(bs4Dash)
library(bslib)
library(thematic)
library(fresh)
library(future)
library(ggplot2)
library(glue)
library(gt)
library(here)
library(lubridate)
library(pals)
library(plotly)
library(reactable)
library(reactablefmtr)
library(readr)
library(rsvg)
library(scales)
library(shiny)
library(shinycssloaders)
library(shinydashboard)
library(shinyWidgets)
library(thematic)
library(tidyr)
library(visOmopResults)
library(zoo)
library(bsicons)


# layout
# logo
# card and boxes
# theme and colors
# fonts

thematic::thematic_shiny() # Change plot theme to match general "dark" or "light" theme

ui <- page_sidebar(title = "Dashboard",
                   theme = bs_theme(version = 5, # version_default() Always hardcode the bslib version used for reproducibility if boostrap is updated
                                    bootswatch = "flatly", #bootswatch_themes() select pre-defined themes
                                    success = "#ADAADA", # define 'success' color
                                    "table_color" = "#ADAADA", # you can add classes to modify with specific values
                                    base_font = font_google("Times New Roman")), # select fonts
                   sidebar = sidebar(
                     class = "bg-secondary",
                     # sidebar content
                     accordion(
                       accordion_panel("Panel 1", "Content for panel 1"),
                       accordion_panel("Panel 2", "Content for panel 2"),
                       accordion_panel("Panel 3", "Content for panel 3"),
                       id = "myAccordion",
                       open = "Panel 1"
                     )
                   ), layout_columns(
                     card(card_header("Table", class = "text-success")),
                     card(card_header("Plot")),
                     bs4Card(title = "Plot 2",width = 3,height = 3,collapsible = T,closable = T,icon = icon("th")),
                     col_widths = c(3,3,6),
                     row_heights = c(3,3,3)
                   )
                   )



server <- function(input,output,session) {
  theme = bs_themer()
  # bs_theme_update(theme, bg = "#FFFFFF", fg = "rgb(217, 22, 22)", font_scale = NULL, preset = "superhero")
  # observe(session$setCurrentTheme(
  #   if (isTRUE(input$dark_mode)) dark else light
  # ))

  # databaseDetailsServer("databaseDetails",data=mtcars)
  # demographicsServer("demographics_table",data=demographics)
  # demographicsServer("tab2",data=demographics)
  # incidenceServer("incidence_1",data = incidence)

}

shinyApp(ui,server)



