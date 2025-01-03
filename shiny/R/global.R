library(fresh)
library(shiny)
library(shinydashboard)
library(bs4Dash)
library(bslib)
library(readr)
library(shinyWidgets)
library(reactable)
library(dplyr)
library(tidyr)
library(plotly)
library(thematic)
library(here)
library(tidyr)
library(dplyr)

cdm_names <- c("German Disease Analyzer 202312","IPCI")

# Create the theme
mytheme <- fresh::create_theme(
  bs4dash_vars(
    navbar_light_color = "#bec5cb",
    navbar_light_active_color = "#FFF",
    navbar_light_hover_color = "#FFF"
  ),
  bs4dash_yiq(
    contrasted_threshold = 10,
    text_dark = "#FFF",
    text_light = "#272c30"
  ),
  bs4dash_layout(
    main_bg = "#353c42"
  ),
  bs4dash_sidebar_light(
    bg = "#272c30",
    color = "#bec5cb",
    hover_color = "#FFF",
    submenu_bg = "#272c30",
    submenu_color = "#FFF",
    submenu_hover_color = "#FFF"
  ),
  bs4dash_status(
    primary = "#5E81AC", danger = "#BF616A", light = "#272c30"
  ),
  bs4dash_color(
    gray_900 = "#FFF", white = "#272c30"
  )
)



reactable_theme <- function(theme){
  if (theme == "Dark") {
  reactableTheme(
    color = "white",
    backgroundColor = "black",
    borderColor = "gray",
    stripedColor = "rgba(255, 255, 255, 0.1)",
    highlightColor = "rgba(255, 255, 255, 0.2)",
    inputStyle = list(color = "black", backgroundColor = "white")
  )
    }
  else {
    reactableTheme(
    color = "black",
    backgroundColor = "white",
    borderColor = "gray",
    stripedColor = "rgba(0, 0, 0, 0.1)",
    highlightColor = "rgba(0, 0, 0, 0.2)",
    inputStyle = list(color = "white", backgroundColor = "black")
  )
}
}
