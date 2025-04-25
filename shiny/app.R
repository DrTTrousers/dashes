library(bs4Dash)
library(bslib)
library(CohortSurvival)
library(DiagrammeR)
library(DiagrammeRsvg)
library(dplyr)
library(DT)
library(fresh)
library(future)
library(ggplot2)
library(glue)
library(gt)
library(here)
library(IncidencePrevalence)
library(lubridate)
library(pals)
library(PatientProfiles)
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

sapply(list.files(here::here("shiny/utils"), full.names = TRUE), source)
shiny_modules <- list.files(here("shiny/R"),pattern = "*.R",full.names = TRUE)
invisible(lapply(shiny_modules, source))


#source(here::here("shiny/R/preprocessing.R"))


#Note: survival plots require visOmopResults v 0.4.0, CohortSurvival 0.5.2, omopgenerics 0.4.0
#remotes::install_version("visOmopResults",version = "0.4.0")
#detach("package:CohortSurvival", unload = TRUE)
#detach("package:visOmopResults", unload = TRUE)

hue_colors <- scales::hue_pal()(30) # Use ggplot2 hue color palette




thematic::thematic_shiny() # Change plot theme to match general "dark" or "light" theme


mytheme <- create_theme(
  bs4dash_vars(
    sidebar_light_bg = "#DDDDDD",  # Light gray sidebarnavbar_height = "70px",  # Adjust the height
    navbar_light_color = "#bec5cb",
    navbar_light_active_color = "#FFF",
    navbar_light_hover_color = "#FFF"
  ),
  bs4dash_yiq(
    contrasted_threshold = 10,
    text_dark = "#000000",
    text_light = "#000000"
  ),
  bs4dash_layout(
    main_bg = "#FFFFFF"  # White background for the main content
  ),
  bs4dash_sidebar_light(
    bg = "#DDDDDD",  # Light gray sidebar
    color = "#000000",  # Black text
    hover_color = "#000000",  # Black text on hover
    active_color = "#000000",
    header_color = "#FFFFFF" # Black text when active
  ),
  bs4dash_status(
    primary = "#DDDDDD",#"#003399",  # EU Blue
    info = "#FFD700",     # EU Yellow
    success = "#28a745",
    warning = "#ffc107",
    danger = "#dc3545"
  ),
  bs4dash_color(
    blue = "#003399",  # EU Blue
    yellow = "#FFD700"  # EU Yellow
  )#,output_file = "shiny/www/custom_theme.css"
)

cdm_names <- c("German Disease Analyzer 202312","IPCI")


# Load data ---------------------------------------------------------------

# copied from SQLRender, so we don't need to include this dependency (and rJava)
snakeCaseToCamelCase <- function(string) {
  string <- tolower(string)
  for (letter in letters) {
    string <- gsub(paste("_", letter, sep = ""), toupper(letter), string)
  }
  string <- gsub("_([0-9])", "\\1", string)
  return(string)
}

# label cdm function
labelCDM <- function(df) {
  if ("cdm_name" %in% colnames(df)) {
    df <- df %>% mutate(cdm_name = case_when(
      cdm_name == "German Disease Analyzer 202312" ~
        "IQVIA DA Germany",
      TRUE ~ cdm_name))
  }

  return(df)
}



# load data functions

loadFile <- function(file, folder) {
  message("loading file:", file)
  tableName <- gsub(".csv$", "", file)
  camelCaseName <- snakeCaseToCamelCase(tableName)
  data <- read_csv(file.path(folder, file), col_types = cols(.default = "c"),
                   guess_max = 1e7, locale = locale(encoding = "UTF-8"))
  data <- labelCDM(data)
  assign(camelCaseName, data, envir = .GlobalEnv)
  invisible(NULL)
}
dataFolder <- here("data")
csvFiles <- list.files(dataFolder, pattern = "*.csv", full.names = TRUE)

lapply(csvFiles, function(file) {
  loadFile(basename(file), folder = dataFolder)
})


# Main UI -----------------------------------------------------------------

# light <- bs_theme()
# dark <- bs_theme(bg = "black", fg = "white", primary = "purple")

# ui <- page_sidebar(
#   title = "P3-C1-000",
#   theme = light,
#   checkboxInput("dark_mode", "Dark mode"),
#   sidebar = sidebar(
#     width = 600,
#     accordion(
#       accordion_panel(title = "Background",icon = icon("circle-info")),
#       accordion_panel(title = "Characteristics",icon = bs_icon("table"),
#                       accordion_panel("Demographics"),
#                       accordion_panel("Incidence")),
#     )
#         # sidebarMenu(
#         #         # Menu Items
#         #         menuItem(
#         #           icon = icon("circle-info"),
#         #           text = "Background",
#         #           tabName = "background"
#         #         ),
#         #         menuItem(
#         #           icon = icon("circle-info"),
#         #           text = "Databases",
#         #           tabName = "database_details"
#         #         ),
#         #         menuItem(
#         #           icon = icon("user"),
#         #           text = "Characteristics",
#         #           tabName = "characteristics",
#         #           menuSubItem(text = "Demographics Table",
#         #                       tabName = "demographics"),
#         #           menuSubItem(text = "Incidence",
#         #                       tabName = "incidence")
#         #         )
#         #       )
#   ),
#   card2 <- card(
#     card_header("Nothing much here"),
#     "This is it."
#   )
#   )

ui <- dashboardPage(
  title = "P3-C1-000",
  dashboardHeader(
    title = bs4Dash::bs4DashBrand(
                      title = "DARWIN P3-C1-000",
                      color = "primary",
                      href = "https://github.com/darwin-eu-studies",
                      image = "www/darwin-eu-logo.png"
                    ),
    status = "primary",
    border = FALSE

  ),
  #fullscreen = TRUE,
  #controlbar = dashboardControlbar(collapsed = TRUE, div(class ="p-3", skinSelector())),
  dashboardSidebar(
    collapsed = FALSE,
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
        menuSubItem(text = "Demographics",
                    tabName = "demographics"),
        menuSubItem(text = "Incidence",
                    tabName = "incidence_results")
      )
    )
  ),
  dashboardBody(
    use_theme(mytheme), # Use custom theme
    tags$head(
      tags$style(HTML("
        .main-header {
            height: 70px; /* Adjust the height as needed */
        }
        .main-header .navbar {
            min-height: 50px; /* Ensure the navbar matches the header height */
        }

      "))
    ),
    tabItems(
      tabItem(
        tabName = "background",
        width = 6,
        box(
          title="Background",
          status = "primary",
          solidHeader = TRUE,
          width = 6,
          #height = "1cm",
          collapsible = TRUE,
          collapsed = FALSE,
          maximizable = TRUE,
          h2("P3-C1-000 "),
          h3("Study Background"),
          h4("An analysis of drug products and patient characteristics."),
          p("This project focuses on understanding ...")
        )
        ),
      # tabItem(
      #   tabName = "database_details",
      #   width = 6,
      #   h2("Database Details"),
      #   tabsetPanel(
      #     type="tabs",
      #     tabPanel("Study databases", icon = icon("th"),databaseDetailsModuleUI("databaseDetails",databaseDetails))
      #   )
      # ),
        # tabItem(
        #   tabName = "demographics",
        #     width = 6,
        #     h2("Demographics"),
        #     bs4Dash::tabsetPanel(
        #       type="tabs",
        #       tabPanel("Demographics", icon = icon("chart-line"),demographicsUI("demographics_table"))#,
        #       # tabPanel("Demographics 2", icon = icon("chart-line"),demographicsUI("tab2"))
        #     )
        # ),
      tabItem(
        tabName = "incidence_results",
        width =6,
        h2("Indicence"),
        bs4Dash::tabsetPanel(
          type = "tabs",
          tabPanel("Incidence",icon = icon("th"), incidenceUI("incidence_1",incidence))
        )
      )

    )
  )

)




# Server ------------------------------------------------------------------

server <- function(input,output,session) {

  # observe(session$setCurrentTheme(
  #   if (isTRUE(input$dark_mode)) dark else light
  # ))

  #databaseDetailsServer("databaseDetails",data=mtcars)
  #demographicsServer("demographics_table",data=demographics)
  #demographicsServer("tab2",data=demographics)
  incidenceServer("incidence_1",data = incidence)

}

shinyApp(ui,server)
