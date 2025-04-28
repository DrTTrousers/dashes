library(shiny)
library(bs4Dash)
library(bslib)
library(scales)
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
library(ggiraph)
library(UpSetR)

# Load data for Upset diagram:
movies <- read.csv( system.file("extdata", "movies.csv", package = "UpSetR"), header=TRUE, sep=";")

# layout
# logo
# card and boxes
# theme and colors
# fonts

iqvia_colors <- c(accent1= "#00A3E0",accent2= "#005587",accent3= "#43B02A",accent4= "#027123",
                  accent5= "#00BFB3",accent6= "#F0B323",accent7="#4285F4",
                  dk1= "#2B3A42",dk2= "#606B71",dk3="#140B42",
                  folHlink= "#005587",hlink= "#00A3E0",
                  lt1= "#FFFFFF",lt2= "#F3F3F3",
                  lt3="#F1F8FB",lt4 ="#F6F6F6",lt5="#F1F5F9",lt6="#F5F5F5",lt7="#F6F8FA",lt8="#E4E9ED",lt9="#F1F2F4")

# CSS variables in bslib: https://github.com/rstudio/bslib/blob/112efd0/inst/lib/bs5/scss/_variables.scss#L1256

thematic::thematic_shiny() # Change plot theme to match general "dark" or "light" theme

custom_theme <- bs_theme(version = 5, # version_default() Always hard-code the bslib version used for reproducibility if boostrap is updated
                  bootswatch = "bootstrap", #bootswatch_themes() select pre-defined themes
                  success = iqvia_colors["accent2"], # define 'success' color
                  secondary = iqvia_colors["lt5"], #iqvia_colors["lt4"],
                  #`enable-gradients` = FALSE,
                  #`enable-shadows` = TRUE,
                  "navbar-bg" = iqvia_colors["dk3"],
                  "table_color" = iqvia_colors["accent1"], # you can add classes to modify with specific values
                  "border-radius" = "4px",
                  bg="white",
                  fg="#212121",#iqvia_colors["dk1"],
                  base_font = font_google("Roboto"),
                  code_font = font_google("Fira Code"))


#----- Navigation sidebar: See https://github.com/rstudio/bslib/issues/585

# Javascript to change the sidebar tabs =====
js <- '
function opentab(tabsetid, tabid) {
    const tabs = document.querySelectorAll("." + tabsetid);
    const contents = document.querySelectorAll("." + tabsetid + "-content");
    // remove bsTab-active and bsTabContent-active classes and hide content
    tabs.forEach(tab => {
      tab.classList.remove("active");
      // set active tab
      if (tab.id == tabid) tab.classList.add("active");
    });
    contents.forEach(c => {
      c.style.display = "none";
      // show content tab
      if (c.id == tabid + "-content") {
        c.style.display = "block";
        $(c).trigger("shown");
      };
    });
}'

# Helper functions to create the content and tab ====
nav_content <- function(..., ids = NULL, container_class = NULL,
                        content_class = NULL, tabsetid = "tabSet1") {
  dots <- list(...)

  if (is.null(ids)) ids <- paste0("bsTab-", seq_along(dots))

  if (length(dots) != length(ids))
    stop("ids has to have the same length as the provided tab navigation elements")

  shiny::div(
    class = container_class,
    lapply(seq_along(dots), function(i) {
      id <- dots[[i]]$attribs$id
      if(is.null(id)) id <- ids[[i]]

      idc <- strsplit(id, "-")[[1]]
      if(idc[length(idc)] != "content") id <- paste0(id, "-content")

      shiny::div(
        class = paste(paste0(tabsetid, "-content"), content_class),
        style = if(i == 1) "display: block;" else "display: none;",
        id = id,
        dots[[i]]
      )
    })
  )
}

nav_tab <- function(..., ids = NULL, tabsetid = "tabSet1") {
  dots <- list(...)

  if (is.null(ids)) ids <- paste0("bsTab-", seq_along(dots))

  if (length(dots) != length(ids))
    stop("ids has to have the same length as the provided tab navigation elements")

  shiny::div(
    class = "row",
    shiny::div(
      class = "col-sm-12",
      shiny::tags$ul(
        style = "cursor: pointer;",
        class = "nav nav-pills nav-stacked",
        shiny::singleton(tags$script(shiny::HTML(js))),

        lapply(seq_along(dots), function(i) {
          id <- dots[[i]]$attribs$id
          if(is.null(id)) id <- ids[[i]]

          cl <- paste("nav-item", tabsetid, if (i == 1) "active")

          tags$li(
            class = cl, id = id,
            onclick = sprintf("opentab('%s', '%s');", tabsetid, id),
            tags$a(dots[[i]])
          )
        })
      )
    )
  )
}



#--------- Main UI -----

ui <- page_sidebar(

  title = tags$div( # Add logo
  tags$a(href = "https://github.com/orgs/darwin-eu-studies/repositories", target = "_blank",
  tags$img(src = "iqvia_logo.png",height = "50px")),""),

  fillable = TRUE,
  theme = custom_theme, # select fonts

  tags$style(HTML(".navbar {height: 50px;}")), # Change page header

  sidebar = bslib::sidebar(
                     class = "bg-secondary",

                     nav_tab(

                       span(bs_icon("database"), span("Database Details")),
                       span(bs_icon("graph-up"), span("Incidence")),
                       span(bs_icon("graph-up"), span("UpsetR"))
                     )

                   ),

  nav_content(

    databaseDetailsModuleUI(id = "databaseDetailsTable",data = databaseDetails),
    incidenceModuleUI(id = "incidencePanels", data = incidence),
    upsetModuleUI(id = "upsetPanel", data = movies)# Render Incidence UI module


  )


                   )



server <- function(input,output,session) {

  # output$dashboard_plot <- renderPlot({
  #   plot(1:100, cumsum(rnorm(100)), main = "Dashboard", type = "l")
  # })
  # output$widget_plot <- renderPlot({
  #   boxplot(rnorm(100))
  #   title("Widget")
  # })

  # Call Database Details module back-end and 'databaseDetails' loaded from data/database_details.csv
  databaseDetailsModuleServer("databaseDetailsTable",data = databaseDetails)

  # Call Incidence module back-end with id = "incidencePanels", and 'incidence' table loaded from data/incidence.csv
  incidenceServerModule("incidencePanels",data = incidence)

  # UsetR diagram server

  upsetServerModule("upsetPanel",data = movies)

}

shinyApp(ui,server)



