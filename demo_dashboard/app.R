library(shiny)
library(shinydashboard)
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

thematic::thematic_shiny()


# -------
# Please run the following commands once to enable exporting Plotly to PNG:
# Setting-up 'kaleido' for exporting plotly figures using the 'save_image' function.
# install.packages('reticulate')
# reticulate::install_miniconda()
# reticulate::conda_install('r-reticulate', 'python-kaleido')
# reticulate::conda_install('r-reticulate', 'plotly', channel = 'plotly')
# reticulate::use_miniconda('r-reticulate')
# -------

hue_colors <- scales::hue_pal()(30) # Use ggplot2 hue color palette

sapply(list.files(here::here("../shinymodules/demo_dashboard/utils"), full.names = TRUE), source)

dataFolder <- normalizePath(here::here("../shinymodules/demo_dashboard/tables/"))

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

# load csv files

csvFilesGermany <- list.files(dataFolder, pattern = "Germany_DA.csv", full.names = TRUE)
csvFilesIPCI <- list.files(dataFolder, pattern = "IPCI.csv", full.names = TRUE)


lapply(csvFilesGermany, function(file) {
  loadFile(basename(file), folder = dataFolder)
})

lapply(csvFilesIPCI, function(file) {
  loadFile(basename(file), folder = dataFolder)
})

# Concat Databases to one set of tables
attritionIqviaGermanyDa$cdm_name <- "IQVIA DA Germany"
# attritionIpci$cdm_name <- "IPCI"

# Include cdm_name information to attrition table
attritionIqviaGermanyDa <- left_join(attritionIqviaGermanyDa, prevSeperateProductsIqviaGermanyDa %>%
                                       select(outcome_cohort_id,outcome_cohort_name) %>% distinct(),
                                     by=c("cohort_definition_id"="outcome_cohort_id")
)


# attritionIpci <- left_join(attritionIpci, prevSeperateProductsIpci %>%
#                              select(outcome_cohort_id,outcome_cohort_name) %>% distinct(),
#                            by=c("cohort_definition_id"="outcome_cohort_id")
# )

attritionTable <- attritionIqviaGermanyDa #rbind(attritionIqviaGermanyDa,attritionIpci)
charIndicationsTable <- charIndicationsIqviaGermanyDa #rbind(charIndicationsIqviaGermanyDa, charIndicationsIpci)
demographicsTable <- demographicsIqviaGermanyDa #rbind(demographicsIqviaGermanyDa, demographicsIpci)
drugDurationTable <- drugDurationIqviaGermanyDa #rbind(drugDurationIqviaGermanyDa, drugDurationIpci)
incAllProductsTable <- incAllProductsIqviaGermanyDa #rbind(incAllProductsIqviaGermanyDa, incAllProductsIpci)
incSeperateProductsTable <- incSeperateProductsIqviaGermanyDa #rbind(incSeperateProductsIqviaGermanyDa, incSeperateProductsIpci)
prevAllProductsTable <- prevAllProductsIqviaGermanyDa #rbind(prevAllProductsIqviaGermanyDa, prevAllProductsIpci)
prevSeperateProductsTable <- prevSeperateProductsIqviaGermanyDa #rbind(prevSeperateProductsIqviaGermanyDa, prevSeperateProductsIpci)
lscConditionsTable <- lscConditionsIqviaGermanyDa #rbind(lscConditionsIqviaGermanyDa, lscConditionsIpci)
lscDrugEraTable <- lscDrugEraIqviaGermanyDa #rbind(lscDrugEraIqviaGermanyDa, lscDrugEraIpci)
lscDrugExposureTable <- lscDrugExposureIqviaGermanyDa #rbind(lscDrugExposureIqviaGermanyDa, lscDrugExposureIpci)

# Masking categorical variables:

incAllProductsTable$outcome_cohort_name <- rep("all_drugs", length(incAllProductsTable$outcome_cohort_name))
prevAllProductsTable$outcome_cohort_name <- rep("all_drugs", length(prevAllProductsTable$outcome_cohort_name))

attritionTable <- attritionTable %>% filter(outcome_cohort_name %in% c("bedrocan","bediol"))


attritionTable <- attritionTable %>%  mutate(outcome_cohort_name = case_when(outcome_cohort_name == "bedrocan" ~ "drug A",outcome_cohort_name == "bediol" ~ "drug B"))

# Overall attrition -------------------------------------------------------

summaryAttrition <- attritionTable %>%
  group_by(cdm_name,reason_id,reason) %>%
  reframe(
    cohort_definition_id = "0",
    number_records = as.character(sum(as.numeric(number_records))),
    number_subjects = as.character(sum(as.numeric(number_subjects))),
    excluded_records = as.character(sum(as.numeric(excluded_records))),
    excluded_subjects = as.character(sum(as.numeric(excluded_subjects))),
    reason_id,
    reason,
    cdm_name,
    outcome_cohort_name = "overall"
  ) %>%
  ungroup() %>%
  distinct()

attritionTable <- bind_rows(attritionTable,summaryAttrition)


# Overall demographics ----------------------------------------------------

overallDemographics <- demographicsTable %>%
  filter(variable_name %in% c("Number records","Number subjects")) %>%
  group_by(result_id,cdm_name,group_name,strata_name,strata_level,variable_name) %>%
  reframe(result_id,cdm_name,group_name,
          group_level="overall",strata_name,strata_level,variable_name,estimate_name="count",estimate_type="integer",
          estimate_value=as.character(sum(as.numeric(estimate_value)))) %>%
  ungroup() %>% distinct()


demographicsTable <- bind_rows(demographicsTable,overallDemographics)

# Custom filtering function redundant legends from dynamic plots (see pltly bug: https://github.com/plotly/plotly.R/issues/378 )

filterLegends <- function(p){
  # ggplotly bug, redundant legends, selecting all traces which have a lengend and removing the redundant ones:
  pp <- ggplotly(p,tooltip = c("x","y"))

  n_traces <- seq_along(pp$x$data)

  traces_with_fill <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ !is.null(pp$x$data[[i]]$fillcolor) }))]
  traces_with_markers <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$mode })) %in% "markers"]
  traces_with_legend <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name != "" }))]

  traces_with_color <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$line$color != "transparent"}))]

  all_legends <- sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name })
  legends <- unique(all_legends)

  traces_to_keep <- setdiff(intersect(traces_with_legend,traces_with_color),traces_with_fill)

  match_legends <- match(legends,all_legends[traces_to_keep])
  match_legends <- match_legends[!is.na(match_legends)]

  traces_to_keep <- sort(traces_to_keep[match_legends])

  # Replace to TRUE the traces_to_keep:
  for (i in seq_along(pp$x$data)) {
    # message("current showlegend": pp$x$data[[i]]$showlegend)
    pp$x$data[[i]]$showlegend <- i %in% traces_to_keep
  }


  return(pp)
}


# Custom modules ----------------------------------------------------------

plotSettingsUI <- function(id) {
  ns <- NS(id)
  tagList(
    br(), h4("Plotting settings"), br(),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("height_plot"), label = "Plot height (pixels):", value = 800, min = 0, max = 2000)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("width_plot"), label = "Plot width (pixels):", value = 1600, min = 0, max = 2000)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("title_font_size_plot"), label = "Title Font Size:", value = 12, min = 0, max = 20)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("x_font_size_plot"), label = "X-axis Font Size:", value = 11, min = 0, max = 20)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("y_font_size_plot"), label = "Y-axis Font Size:", value = 11, min = 0, max = 20)),
    # div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
    #     numericInput(inputId = ns("aspect_ratio"), label = "Aspect ratio \n [0-1]:", value = 0.33, min = 0.1, max = 2)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("x_panel_spacing"), label = "X-Panel Spacing", value = 0, min = 0.1, max = 2)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("y_panel_spacing"), label = "Y-Panel Spacing", value = 0.33, min = 0.1, max = 2)),
    # div(style="flex-grow: 1;"),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;margin-top: -10px;",
        actionButton(ns("resizeBtn"), "Update Plot", icon = icon("up-right-and-down-left-from-center"))),

    br()
  )
}


plotSettingsServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Create reactive values to store the height and width
    plotSettings <- reactiveValues(height = 800, width = 1200,title_font_size=12,x_font_size=11,
                                   y_font_size=11,aspect_ratio=0.33,y_panel_spacing=0.5,x_panel_spacing=0)

    observeEvent(input$resizeBtn, {
      plotSettings$height <- input$height_plot
      plotSettings$width <- input$width_plot
      plotSettings$title_font_size <- input$title_font_size_plot
      plotSettings$x_font_size <- input$x_font_size_plot
      plotSettings$y_font_size <- input$y_font_size_plot
      plotSettings$aspect_ratio <- input$aspect_ratio
      plotSettings$y_panel_spacing <- input$y_panel_spacing
      plotSettings$x_panel_spacing <- input$x_panel_spacing
    })

    # Return the reactive values
    return(plotSettings)
  })
}



# Shiny UI ----------------------------------------------------------------

ui <- dashboardPage(
  dashboardHeader(title = "Dashboard"),
  skin = "red",
  dashboardSidebar(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = here("www/red_theme.css"))
    ),
    width = 400,
    sidebarMenu(
      # Menu Items
      menuItem(
        # Study Background
        text = "Background",
        tabName = "study_background"
        # menuSubItem(text = "Study background",
        #             tabName = "study_background")
      ),
      # Database details Menu ---------------------------------------------------
      # menuItem(
      #   text = "Databases",
      #   tabName = "databases",
      #   menuSubItem(text = "Database details",
      #               tabName = "database_details")
      # ),
      # Cohorts Menu ------------------------------------------------------------
      menuItem(
        text = "Cohorts",
        tabName = "cohorts",
        menuSubItem(text = "Cohort attrition",
                    tabName = "cohort_attrition")
      ),

      # Incidence Menu ----------------------------------------------------------

      menuItem(
        text = "Incidence",
        tabName = "incidenceMenu",
        menuSubItem(
          text = "Incidence Estimates (All Products)",
          tabName = "incidenceMenuAll"
        ),
        menuSubItem(
          text = "Incidence Estimates (Separate Products)",
          tabName = "incidenceMenuSep"
        )
      ),
      # Prevalence Menu ----------------------------------------------------------
      menuItem(
        text = "Prevalence",
        tabName = "prevalenceMenu",
        menuSubItem(
          text = "Annual Period Prevalence Estimates (All Products)",
          tabName = "prevalenceMenuAll"
        ),
        menuSubItem(
          text = "Annual Period Prevalence Estimates (Separate Products)",
          tabName = "prevalenceMenuSep"
        )
      ),
      # Characteristics Menu ----------------------------------------------------------
      menuItem(
        text = "Characteristics",
        tabName = "characteristicsMenu",
        menuSubItem(
          text = "Demographics",
          tabName = "demographics"
        ),
        menuSubItem(
          text = "Indications",
          tabName = "charIndications"
        )
      ),
      # Large-scale characteristics Menu ----------------------------------------------------------
      menuItem(
        text = "Large-scale characteristics",
        tabName = "largeScaleCharacteristicsMenu",
        # Condition occurrences Menu ----------------------------------------------------------
        menuSubItem(
          text = "Condition occurrences",
          tabName = "conditionOccurrences"
        ),
        # Drug exposure Menu ----------------------------------------------------------
        menuSubItem(
          text = "Drug exposure",
          tabName = "drugExposure"
        ),
        menuSubItem(
          text = "Drug era",
          tabName = "drugEra"
        ),
        menuSubItem(
          text = "Drug duration",
          tabName = "drugDuration"
        )
      )
    )
  ),



  # Dashboard Body ----------------------------------------------------------


  dashboardBody(

    # use_theme(mytheme), # <-- use the theme
    #includeCSS(here("inst/shiny/complex_2/inst/www/style.css")),

    tags$head(
      tags$style(HTML(
        '
     /* Custom CSS for Plotly modebar */
        .plotly .modebar {
          background: white !important;
        }

        .plotly .modebar path {
        fill: #59ACF0 !important; /* Change icon color */

        }

        .box {
          display: felx;
          overflow-x: scroll;
          overflow-y: scroll;
        }

        .box-body {
          height: auto !important;
          width: auto !important;
        }
     '
      )),
      tags$script('
                        var dimension = [0, 0];
                        $(document).on("shiny:connected", function(e) {
                        dimension[0] = window.innerWidth;
                        dimension[1] = window.innerHeight;
                        Shiny.onInputChange("dimension", dimension);
                        });
                        $(window).resize(function(e) {
                        dimension[0] = window.innerWidth;
                        dimension[1] = window.innerHeight;
                        Shiny.onInputChange("dimension", dimension);
                        });
                        '
      )
    ),

    # tags$head(
    #   tags$script('
    #                     var dimension = [0, 0];
    #                     $(document).on("shiny:connected", function(e) {
    #                     dimension[0] = window.innerWidth;
    #                     dimension[1] = window.innerHeight;
    #                     Shiny.onInputChange("dimension", dimension);
    #                     });
    #                     $(window).resize(function(e) {
    #                     dimension[0] = window.innerWidth;
    #                     dimension[1] = window.innerHeight;
    #                     Shiny.onInputChange("dimension", dimension);
    #                     });
    #                     '
    #               )
    # ),

    tabItems(
      # Background Section --------------------------------------------------------------
      tabItem(
        tabName = "study_background",
        box(
          title = "Background",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          status = "danger",
          width = 12,
          h2("Project"),
          # h3("Background"),
          h4("An analysis of drug utilisation, patient characteristics, ..."),
          p("Cholesterol is the principal sterol of all higher animals, distributed in body tissues, especially the brain and spinal cord, and in animal fats and oils. Cholesterol is biosynthesized by all animal cells and is an essential structural component of animal cell membranes. In vertebrates, hepatic cells typically produce the greatest amounts. In the brain, astrocytes produce cholesterol and transport it to neurons. and vitamin D. Elevated levels of cholesterol in the blood, especially when bound to low-density lipoprotein (LDL, often referred to as bad cholesterol), may increase the risk of cardiovascular disease."),
          imageOutput("myImage",width = "60%",height = "250px")
        )
      ),
      # Database Details Section ---------------------------------------------------
      # tabItem(
      #   tabName = "database_details",
      #   h4("Study databases"),
      #   reactableOutput("databaseDetailsTable")
      # ),
      # Cohort Attrition Section ---------------------------------------------------
      tabItem(
        tabName = "cohort_attrition",
        h4("Cohort attrition"),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Table",
            icon = icon("th"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "cohortAttritionInput_cdm_name_1",
                label = "CDM name",
                choices = unique(attritionTable$cdm_name),
                selected =  unique(attritionTable$cdm_name)[1],
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "cohortAttritionInput_outcome_cohort_name_1",
                label = "Cohort Name",
                choices = unique(attritionTable$outcome_cohort_name),
                selected =  unique(attritionTable$outcome_cohort_name),
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            downloadButton(
              outputId = "downloadCohortAttritionTable",
              label = "Download CSV"
            ),
            reactableOutput("cohortAttritionTable")
          ),
          tabPanel(
            "Diagram",
            icon = icon("chart-line"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "cohortAttritionInput_cdm_name_2",
                label = "CDM name",
                choices = unique(attritionTable$cdm_name),
                selected =  unique(attritionTable$cdm_name)[1],
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "cohortAttritionInput_outcome_cohort_name_2",
                label = "Cohort Name",
                choices = unique(attritionTable$outcome_cohort_name),
                selected =  unique(attritionTable$outcome_cohort_name)[1],
                options = list(`actions-box` = FALSE, size = 10,
                               `selected-text-format` = "count > 0",
                               `non-selected-test` = " Please select an option"),
                multiple = FALSE
              )
            ),
            grVizOutput("cohortAttritionDiagram"),
            downloadButton(
              outputId = "downloadCohortAttritionDiagram",
              label = "Download PNG"
            )
          )
        )
      ),
      # Incidence Section (All Products) --------------------------------------------------------------

      tabItem(
        tabName = "incidenceMenuAll",
        h3("Incidence (All Products)"),
        "Incidence estimates are shown below, please select configuration to filter them:",
        h4("Database and study outcome"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_cdm_name",
            label = "CDM name",
            choices = unique(incAllProductsTable$cdm_name),
            selected =  unique(incAllProductsTable$cdm_name)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_outcome_cohort_name",
            label = "Outcome Cohort Name",
            choices = unique(incAllProductsTable$outcome_cohort_name),
            selected =  unique(incAllProductsTable$outcome_cohort_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_cohort_obscured",
            label = "Cohort Obscured",
            choices = unique(incAllProductsTable$cohort_obscured),
            selected =  unique(incAllProductsTable$cohort_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_result_obscured",
            label = "Result Obscured",
            choices = unique(incAllProductsTable$result_obscured),
            selected =  unique(incAllProductsTable$result_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Denominator population settings"),
        br(),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_denominator_age_group",
            label = "Age Group",
            choices = unique(incAllProductsTable$denominator_age_group),
            selected =  unique(incAllProductsTable$denominator_age_group),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_denominator_sex",
            label = "Sex",
            choices = unique(incAllProductsTable$denominator_sex),
            selected =  unique(incAllProductsTable$denominator_sex),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_denominator_days_prior_observation",
            label = "Days prior observation",
            choices = unique(incAllProductsTable$denominator_days_prior_observation),
            selected =  unique(incAllProductsTable$denominator_days_prior_observation),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_denominator_start_date",
            label = "Denominator Start date",
            choices = unique(incAllProductsTable$denominator_start_date),
            selected =  unique(incAllProductsTable$denominator_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_denominator_end_date",
            label = "Denominator End date",
            choices = unique(incAllProductsTable$denominator_end_date),
            selected =  unique(incAllProductsTable$denominator_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Analysis settings"),
        br(),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_analysis_outcome_washout",
            label = "Outcome washout",
            choices = unique(incAllProductsTable$analysis_outcome_washout),
            selected =  unique(incAllProductsTable$analysis_outcome_washout),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_analysis_repeated_events",
            label = "Repeated events",
            choices = unique(incAllProductsTable$analysis_repeated_events),
            selected =  unique(incAllProductsTable$analysis_repeated_events),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_analysis_complete_database_intervals",
            label = "Complete period",
            choices = unique(incAllProductsTable$analysis_complete_database_intervals),
            selected =  unique(incAllProductsTable$analysis_complete_database_intervals),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_analysis_min_cell_count",
            label = "Minimum counts",
            choices = unique(incAllProductsTable$analysis_min_cell_count),
            selected =  unique(incAllProductsTable$analysis_min_cell_count),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Dates"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_analysis_interval",
            label = "Interval",
            choices = unique(incAllProductsTable$analysis_interval ),
            selected =  unique(incAllProductsTable$analysis_interval ),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_incidence_start_date",
            label = "Incidence Start Date",
            choices = unique(incAllProductsTable$incidence_start_date),
            selected =  unique(incAllProductsTable$incidence_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceAllInput_incidence_end_date",
            label = "Incidence End Date",
            choices = unique(incAllProductsTable$incidence_end_date),
            selected =  unique(incAllProductsTable$incidence_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Incidence Estimates (All Products)",
            icon = icon("th"),
            downloadButton(
              outputId = "downloadIncidenceTableAll",
              label = "Download current estimates (CSV)"
            ),
            reactableOutput("incidenceTableAll")
          ),
          tabPanel(
            "Plot Incidence Estimates (All Products)",
            icon = icon("chart-line"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceAllInput_xAxis",
                label = "x-axis",
                choices = grep("incidence_100000",colnames(incAllProductsTable), value = T,invert = T),
                selected = c("incidence_start_date"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceAllInput_facetBy",
                label = "Facet by",
                choices = grep("incidence_100000",colnames(incAllProductsTable), value = T,invert = T),
                selected = c("denominator_sex","denominator_age_group") ,
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceAllInput_colourBy",
                label = "Colour by",
                choices = grep("incidence_100000",colnames(incAllProductsTable), value = T,invert = T),
                selected =  c("outcome_cohort_name"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            downloadButton(
              outputId = "downloadIncidencePlotAll",
              label = "Download Plot"
            ),
            br(), plotSettingsUI("plotSettings_incAll"),br(),
            box(
              height = "1600px",
              width = 12,
              plotlyOutput("incidenceAll_plot",height = "1600px",width = "100%", fill = FALSE)
              # plotOutput("incidenceAll_plot")
            )
            # box(
            #   height = "900px",
            #   width = "900px",
            # plotlyOutput("incidenceAll_plot",height = "1200px", inline = TRUE, fill = TRUE)
            # )
          )
        )
      ),
      # Incidence Section (Separate Products) ------------------------------------------------------
      tabItem(
        tabName = "incidenceMenuSep",
        h3("Incidence (Separate Products)"),
        "Incidence estimates are shown below, please select configuration to filter them:",
        h4("Database and study outcome"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_cdm_name",
            label = "CDM name",
            choices = unique(incSeperateProductsTable$cdm_name),
            selected =  unique(incSeperateProductsTable$cdm_name)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_outcome_cohort_name",
            label = "Outcome Cohort Name",
            choices = unique(incSeperateProductsTable$outcome_cohort_name),
            selected =  unique(incSeperateProductsTable$outcome_cohort_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_cohort_obscured",
            label = "Cohort Obscured",
            choices = unique(incSeperateProductsTable$cohort_obscured),
            selected =  unique(incSeperateProductsTable$cohort_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_result_obscured",
            label = "Result Obscured",
            choices = unique(incSeperateProductsTable$result_obscured),
            selected =  unique(incSeperateProductsTable$result_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Denominator population settings"),
        br(),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_denominator_age_group",
            label = "Age Group",
            choices = unique(incSeperateProductsTable$denominator_age_group),
            selected =  unique(incSeperateProductsTable$denominator_age_group),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_denominator_sex",
            label = "Sex",
            choices = unique(incSeperateProductsTable$denominator_sex),
            selected =  unique(incSeperateProductsTable$denominator_sex),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_denominator_days_prior_observation",
            label = "Days prior observation",
            choices = unique(incSeperateProductsTable$denominator_days_prior_observation),
            selected =  unique(incSeperateProductsTable$denominator_days_prior_observation),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_denominator_start_date",
            label = "Denominator Start date",
            choices = unique(incSeperateProductsTable$denominator_start_date),
            selected =  unique(incSeperateProductsTable$denominator_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_denominator_end_date",
            label = "Denominator End date",
            choices = unique(incSeperateProductsTable$denominator_end_date),
            selected =  unique(incSeperateProductsTable$denominator_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Analysis settings"),
        br(),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_analysis_outcome_washout",
            label = "Outcome washout",
            choices = unique(incSeperateProductsTable$analysis_outcome_washout),
            selected =  unique(incSeperateProductsTable$analysis_outcome_washout),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_analysis_repeated_events",
            label = "Repeated events",
            choices = unique(incSeperateProductsTable$analysis_repeated_events),
            selected =  unique(incSeperateProductsTable$analysis_repeated_events),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_analysis_complete_database_intervals",
            label = "Complete period",
            choices = unique(incSeperateProductsTable$analysis_complete_database_intervals),
            selected =  unique(incSeperateProductsTable$analysis_complete_database_intervals),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_analysis_min_cell_count",
            label = "Minimum counts",
            choices = unique(incSeperateProductsTable$analysis_min_cell_count),
            selected =  unique(incSeperateProductsTable$analysis_min_cell_count),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        h4("Dates"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_analysis_interval",
            label = "Interval",
            choices = unique(incSeperateProductsTable$analysis_interval),
            selected =  unique(incSeperateProductsTable$analysis_interval ),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_incidence_start_date",
            label = "Incidence Start Date",
            choices = unique(incSeperateProductsTable$incidence_start_date),
            selected =  unique(incSeperateProductsTable$incidence_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "incidenceSepInput_incidence_end_date",
            label = "Incidence End Date",
            choices = unique(incSeperateProductsTable$incidence_end_date),
            selected =  unique(incSeperateProductsTable$incidence_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Incidence Estimates (Separate Products)",
            icon = icon("th"),
            downloadButton(
              outputId = "downloadIncidenceTableSep",
              label = "Download current estimates (CSV)"
            ),
            reactableOutput("incidenceTableSep")
          ),
          tabPanel(
            "Plot Incidence Estimates (Separate Products)",
            icon = icon("chart-line"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceSepInput_xAxis",
                label = "x-axis",
                choices = grep("incidence_100000",colnames(incSeperateProductsTable), value = T,invert = T),
                selected =  c("incidence_start_date"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceSepInput_facetBy",
                label = "Facet by",
                choices = grep("incidence_100000",colnames(incSeperateProductsTable), value = T,invert = T),
                selected = c("denominator_sex","denominator_age_group") ,
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "incidenceSepInput_colourBy",
                label = "Colour by",
                choices = grep("incidence_100000",colnames(incSeperateProductsTable), value = T,invert = T),
                selected =  c("outcome_cohort_name"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            downloadButton(
              outputId = "downloadIncidencePlotSep",
              label = "Download Plot"
            ),
            br(), plotSettingsUI("plotSettings_incSep"),br(),
            box(
              height = "1600px",
              width = 12,
              plotlyOutput("incidenceSep_plot",height = "1600px",width = "100%")
            )
            # box(
            #   height = "2000px",
            #   width = "1000px",
            # plotlyOutput("incidenceSep_plot",height = "4000px")
            # )
          )
        )

      ),
      # Prevalence Section (All Products) ------------------------------------------------
      tabItem(
        tabName = "prevalenceMenuAll",
        h3("Prevalence (All Products) "),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_cdm_name",
            label = "cdm_name",
            choices = unique(prevAllProductsTable$cdm_name),
            selected =  unique(prevAllProductsTable$cdm_name)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_prevalence_start_date",
            label = "prevalence_start_date",
            choices = unique(prevAllProductsTable$prevalence_start_date),
            selected =  unique(prevAllProductsTable$prevalence_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_prevalence_end_date",
            label = "prevalence_end_date",
            choices = unique(prevAllProductsTable$prevalence_end_date),
            selected =  unique(prevAllProductsTable$prevalence_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_cases_obscured",
            label = "cases_obscured",
            choices = unique(prevAllProductsTable$cases_obscured),
            selected =  unique(prevAllProductsTable$cases_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_result_obscured",
            label = "result_obscured",
            choices = unique(prevAllProductsTable$result_obscured),
            selected =  unique(prevAllProductsTable$result_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_denominator_age_group",
            label = "denominator_age_group",
            choices = unique(prevAllProductsTable$denominator_age_group),
            selected =  unique(prevAllProductsTable$denominator_age_group),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceAllInput_denominator_sex",
            label = "denominator_sex",
            choices = unique(prevAllProductsTable$denominator_sex),
            selected =  unique(prevAllProductsTable$denominator_sex),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Prevalence Estimates (All Products)",
            icon = icon("th"),
            reactableOutput("prevalenceTableAll")
          ),
          tabPanel(
            "Plot Prevalence Estimates (All Products)",
            icon = icon("chart-line"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceAllInput_xAxis",
                label = "x-axis",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevAllProductsTable), value = T,invert = T),
                selected = c("prevalence_start_date"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceAllInput_facetBy",
                label = "Facet by",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevAllProductsTable), value = T,invert = T),
                selected = c("denominator_sex","denominator_age_group") ,
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceAllInput_colourBy",
                label = "Colour by",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevAllProductsTable), value = T,invert = T),
                selected =  c("outcome_cohort_name"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            downloadButton(
              outputId = "downloadPrevalencePlotAll",
              label = "Download Plot"
            ),
            # br(),h4("Plotting settings"),br(),
            # div(style = "display: inline-block;vertical-align:top; width: 100px;", numericInput(inputId = "height_prevalenceAll_plot", label = "Plot height (pixels):", value = 800, min = 0, max = 2000) ),
            # div(style = "display: inline-block;vertical-align:top; width: 100px;", numericInput(inputId = "width_prevalenceAll_plot",label = "Plot width (pixels):",value = 1200,min = 0,max = 2000) ),
            # div(style = "display: inline-block;vertical-align:center; width: 100px;", actionButton("resizeBtn_prevalenceAll","Update Plot",icon = icon("up-right-and-down-left-from-center")) ),
            # br(),
            br(), plotSettingsUI("plotSettings_prevAll"),br(),
            box(
              height = "1600px",
              width = 12,
              plotlyOutput("prevalenceAll_plot",height = "1600px",width = "100%")
            )
          )
        )
      ),
      # Prevalence Section (Separate Products) ---------------------------------------
      tabItem(
        tabName = "prevalenceMenuSep",
        h3("Prevalence (Separate Products)"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_cdm_name",
            label = "cdm_name",
            choices = unique(prevSeperateProductsTable$cdm_name),
            selected =  unique(prevSeperateProductsTable$cdm_name)[1],
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_prevalence_start_date",
            label = "prevalence_start_date",
            choices = unique(prevSeperateProductsTable$prevalence_start_date),
            selected =  unique(prevSeperateProductsTable$prevalence_start_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_prevalence_end_date",
            label = "prevalence_end_date",
            choices = unique(prevSeperateProductsTable$prevalence_end_date),
            selected =  unique(prevSeperateProductsTable$prevalence_end_date),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_cases_obscured",
            label = "cases_obscured",
            choices = unique(prevSeperateProductsTable$cases_obscured),
            selected =  unique(prevSeperateProductsTable$cases_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_outcome_cohort_name",
            label = "outcome_cohort_name",
            choices = unique(prevSeperateProductsTable$outcome_cohort_name),
            selected =  unique(prevSeperateProductsTable$outcome_cohort_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_denominator_age_group",
            label = "denominator_age_group",
            choices = unique(prevSeperateProductsTable$denominator_age_group),
            selected =  unique(prevSeperateProductsTable$denominator_age_group),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_result_obscured",
            label = "result_obscured",
            choices = unique(prevSeperateProductsTable$result_obscured),
            selected =  unique(prevSeperateProductsTable$result_obscured),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "prevalenceSepInput_denominator_sex",
            label = "denominator_sex",
            choices = unique(prevSeperateProductsTable$denominator_sex),
            selected =  unique(prevSeperateProductsTable$denominator_sex),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Prevalence Estimates (Separate Products)",
            icon = icon("th"),
            reactableOutput("prevalenceTableSep")
          ),
          tabPanel(
            "Plot Prevalence Estimates (Separate Products)",
            icon = icon("chart-line"),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceSepInput_xAxis",
                label = "x-axis",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevSeperateProductsTable), value = T,invert = T),
                selected = c("prevalence_start_date"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceSepInput_facetBy",
                label = "Facet by",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevSeperateProductsTable), value = T,invert = T),
                selected = c("denominator_sex","denominator_age_group") ,
                options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                multiple = TRUE
              )
            ),
            div(
              style = "display: inline-block;vertical-align:top; width: 200px;",
              pickerInput(
                inputId = "prevalenceSepInput_colourBy",
                label = "Colour by",
                choices = grep("(prevalence$|prevalence_95CI)",colnames(prevSeperateProductsTable), value = T,invert = T),
                selected =  c("outcome_cohort_name"),
                options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                multiple = FALSE
              )
            ),
            downloadButton(
              outputId = "downloadPrevalencePlotSep",
              label = "Download Plot"
            ),
            br(), plotSettingsUI("plotSettings_prevSep"),br(),
            box(
              height = "1200px",
              width = 12,
              plotlyOutput("prevalenceSep_plot",height = "1600px",width = "100%")
              #plotOutput("prevalenceSep_plot",height = "1200px",width = "100%")
            )
            # box(
            #   height = "800px",
            #   width = "900px",
            # shiny::numericInput(
            #   inputId = "plotRowHeight_prevalenceSep_plot",
            #   label = "Plot row height (pixels)",
            #   max = 2000,
            #   value = 400,
            #   min = 200
            # ),
            # plotlyOutput("prevalenceSep_plot")
            # )
          )
        )
      ),

      # Demographics Section ----------------------------------------------------
      tabItem(
        tabName = "demographics",
        h3("Demographics"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_cdm_name",
            label = "CDM name",
            choices = unique(demographicsTable$cdm_name),
            selected =  unique(demographicsTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_group_level",
            label = "Group",
            choices = unique(demographicsTable$group_level),
            selected =  unique(demographicsTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_variable_name",
            label = "Variable name",
            choices = unique(demographicsTable$variable_name),
            selected =  NULL,
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = FALSE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_variable_level",
            label = "Variable level",
            choices = unique(demographicsTable$variable_level),
            selected =  unique(demographicsTable$variable_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_strata_name",
            label = "Strata",
            choices = unique(demographicsTable$strata_name),
            selected =  unique(demographicsTable$strata_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )

        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_estimate_name",
            label = "Estimate name",
            choices = unique(demographicsTable$estimate_name),
            selected =  unique(demographicsTable$estimate_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "demographicsInput_estimate_type",
            label = "Estimate type",
            choices = unique(demographicsTable$estimate_type),
            selected =  unique(demographicsTable$estimate_type),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_demographicsTable",
              label = "Download table (CSV)"
            ),
            reactableOutput("demographicsTable")
          )
        )
      ),
      # Indication Characteristics Section ---------------------------------------------------------
      tabItem(
        tabName = "charIndications",
        h3("Indications"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_cdm_name",
            label = "CDM name",
            choices = unique(charIndicationsTable$cdm_name),
            selected =  unique(charIndicationsTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_group_level",
            label = "Group",
            choices = unique(charIndicationsTable$group_level),
            selected =  unique(charIndicationsTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_variable_level",
            label = "Variable",
            choices = unique(charIndicationsTable$variable_level),
            selected =  unique(charIndicationsTable$variable_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_strata_name",
            label = "Strata",
            choices = unique(charIndicationsTable$strata_name),
            selected =  unique(charIndicationsTable$strata_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )

        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_estimate_name",
            label = "Estimate name",
            choices = unique(charIndicationsTable$estimate_name),
            selected =  unique(charIndicationsTable$estimate_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "charIndicationsInput_estimate_type",
            label = "Estimate type",
            choices = unique(charIndicationsTable$estimate_type),
            selected =  unique(charIndicationsTable$estimate_type),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_charIndicationsTable",
              label = "Download table (CSV)"
            ),
            reactableOutput("charIndicationsTable")
          ),
          tabPanel(
            "Tidy table",
            icon = icon("th"),
            downloadButton(
              outputId = "download_charIndicationsTable_tidy_word",
              label = "Download table as Word"
            ),
            gt_output("charIndicationsTable_tidy") %>% withSpinner()
          )
        )
      ),
      # Large Scale Characteristics Section ----------------------------------------
      tabItem(
        tabName = "conditionOccurrences",
        h3("Condition Table Large Scale Characteristics"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_cdm_name",
            label = "CDM name",
            choices = unique(lscConditionsTable$cdm_name),
            selected =  unique(lscConditionsTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_group_level",
            label = "Group level",
            choices = unique(lscConditionsTable$group_level),
            selected =  unique(lscConditionsTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_strata_name",
            label = "Strata Name",
            choices = unique(lscConditionsTable$strata_name),
            selected =  unique(lscConditionsTable$strata_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_variable_name",
            label = "Variable Name",
            choices = unique(lscConditionsTable$variable_name),
            selected =  unique(lscConditionsTable$variable_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_variable_level",
            label = "Variable Level",
            choices = unique(lscConditionsTable$variable_level),
            selected =  unique(lscConditionsTable$variable_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "lscConditionsInput_estimate_name",
            label = "Estimate Name",
            choices = unique(lscConditionsTable$estimate_name),
            selected =  unique(lscConditionsTable$estimate_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_lscConditionsTable",
              label = "Download table (CSV)"
            ),
            numericInput("lscConditionsTable_input_topN", "Top n:", value=10, min = 1, max = 100),
            reactableOutput("lscConditionsTable")
          ),
          tabPanel(
            "Tidy table",
            icon = icon("th"),
            downloadButton(
              outputId = "download_lscConditionsTable_tidy_word",
              label = "Download table as Word"
            ),
            gt_output("lscConditionsTable_tidy") %>% withSpinner()
          )
        )
      ),
      tabItem(
        tabName = "drugExposure",
        h3("Drug exposure"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugExpInput_cdm_name",
            label = "CDM name",
            choices = unique(lscDrugExposureTable$cdm_name),
            selected =  unique(lscDrugExposureTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugExpInput_group_level",
            label = "Group Level",
            choices = unique(lscDrugExposureTable$group_level),
            selected =  unique(lscDrugExposureTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugExpInput_variable_name",
            label = "Drug",
            choices = unique(lscDrugExposureTable$variable_name),
            selected =  unique(lscDrugExposureTable$variable_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_lscDrugExpTable",
              label = "Download table (CSV)"
            ),
            reactableOutput("lscDrugExpTable")
          )
        )
      ),
      tabItem(
        tabName = "drugEra",
        h3("Drug era"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugEraInput_cdm_name",
            label = "CDM name",
            choices = unique(lscDrugEraTable$cdm_name),
            selected =  unique(lscDrugEraTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugEraInput_group_level",
            label = "Group Level",
            choices = unique(lscDrugEraTable$group_level),
            selected =  unique(lscDrugEraTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugEraInput_variable_name",
            label = "Variable name",
            choices = unique(lscDrugEraTable$variable_name),
            selected =  unique(lscDrugEraTable$variable_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_lscDrugEraTable",
              label = "Download table (CSV)"
            ),
            reactableOutput("lscDrugEraTable")
          )
        )
      ),
      tabItem(
        tabName = "drugDuration",
        h3("Drug duration"),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugDurationInput_cdm_name",
            label = "CDM name",
            choices = unique(drugDurationTable$cdm_name),
            selected =  unique(drugDurationTable$cdm_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugDurationInput_group_level",
            label = "GRoup Level",
            choices = unique(drugDurationTable$group_level),
            selected =  unique(drugDurationTable$group_level),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = "drugDurationInput_variable_name",
            label = "Variable",
            choices = unique(drugDurationTable$variable_name),
            selected =  unique(drugDurationTable$variable_name),
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        br(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Raw data",
            icon = icon("th"),
            downloadButton(
              outputId = "download_drugDurationTable",
              label = "Download table (CSV)"
            ),
            reactableOutput("drugDurationTable")
          )
        )
      )
    )
  )
)


# Define Server -----------------------------------------------------------


server <- function(input,output, session) {


  # Data rendering Cohort Attrition Table and Diagram -----------------------
  get_attritionTable_data <- reactive({
    attritionTable %>%
      filter(
        cdm_name %in% input$cohortAttritionInput_cdm_name_1,
        outcome_cohort_name %in% input$cohortAttritionInput_outcome_cohort_name_1)
  })

  output$cohortAttritionTable <- renderReactable({
    attritionTable <- get_attritionTable_data()
    shiny::validate(need(nrow(attritionTable) > 0, "No results for selected inputs"))
    reactable(attritionTable,filterable = T,striped = T,resizable = T, bordered = T)
  })

  output$downloadCohortAttritionTable <-  downloadHandler(
    filename = function() {
      paste("cohort_attrition_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(get_attritionTable_data(), file, row.names = FALSE)
    }
  )


  get_attritionTable_diagram_data <- reactive({
    attritionTable %>%
      filter(
        cdm_name %in% input$cohortAttritionInput_cdm_name_2,
        outcome_cohort_name %in% input$cohortAttritionInput_outcome_cohort_name_2)
  })


  get_cohortDefinitionId_diagram <- reactive({
    attritionTable <- get_attritionTable_diagram_data()
    cohortId <- unique(attritionTable$cohort_definition_id)

    plotCohortAttrition(attritionTable,cohortId = cohortId)
  })

  output$cohortAttritionDiagram <- renderGrViz({
    get_cohortDefinitionId_diagram()

  })


  output$downloadCohortAttritionDiagram <-  downloadHandler(
    filename = function() {
      cohortId <- as.character(input$cohortAttritionInput_outcome_cohort_name)
      cdm_name <- as.character(input$cohortAttritionInput_cdm_name)
      paste("attrition_",cdm_name,"_",cohortId,"_attrition_flos_", Sys.Date(), ".png", sep="")
    },
    content = function(file) {
      # Convert grViz diagram to SVG
      svg <- get_cohortDefinitionId_diagram() %>%
        DiagrammeRsvg::export_svg() %>%
        charToRaw()
      # Convert the SVG diagram to PNG
      rsvg_png(svg,file = file,width = 600, height = 400)

    }
  )

  # Data rendering for Incidence All Products -------------------------------

  get_incAllProductsTable_data <- reactive({

    incAllProductsTable %>%
      filter(cdm_name %in% input$incidenceAllInput_cdm_name) %>%
      filter(outcome_cohort_name %in% input$incidenceAllInput_outcome_cohort_name) %>%
      filter(cohort_obscured %in% input$incidenceAllInput_cohort_obscured) %>%
      filter(result_obscured %in% input$incidenceAllInput_result_obscured) %>%
      #filter(denominator_cohort_name %in% input$incidenceAllInput_denominator_cohort_name) %>%
      filter(denominator_age_group %in% input$incidenceAllInput_denominator_age_group) %>%
      filter(denominator_sex %in% input$incidenceAllInput_denominator_sex) %>%
      filter(denominator_days_prior_observation %in% input$incidenceAllInput_denominator_days_prior_observation) %>%
      filter(denominator_start_date %in% input$incidenceAllInput_denominator_start_date) %>%
      filter(denominator_end_date %in% input$incidenceAllInput_denominator_end_date) %>%
      filter(analysis_outcome_washout %in% input$incidenceAllInput_analysis_outcome_washout) %>%
      filter(analysis_repeated_events %in% input$incidenceAllInput_analysis_repeated_events) %>%
      filter(analysis_complete_database_intervals %in% input$incidenceAllInput_analysis_complete_database_intervals) %>%
      filter(analysis_min_cell_count %in% input$incidenceAllInput_analysis_min_cell_count) %>%
      filter(analysis_interval %in% input$incidenceAllInput_analysis_interval) %>%
      filter(incidence_start_date %in% input$incidenceAllInput_incidence_start_date) %>%
      filter(incidence_end_date %in% input$incidenceAllInput_incidence_end_date)
  })



  output$incidenceTableAll <- renderReactable({
    summaryTable <- get_incAllProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })


  output$downloadIncidenceTableAll <-  downloadHandler(
    filename = function() {
      paste("incidence_estimates_all_products_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(get_incAllProductsTable_data(), file, row.names = FALSE)
    }
  )

  # Create plot
  incidencePlot_allProducts <- reactive({
    summaryTable <- get_incAllProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

    # Replace NA values using the Last Observation Carried Forward function from the zoo package:
    summaryTable$incidence_100000_pys <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys))
    summaryTable$incidence_100000_pys_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_lower))
    summaryTable$incidence_100000_pys_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_upper))

    custom_labeller <- function(labels){
      if("outcome_cohort_name" %in% colnames(labels)){
        label <- unique(labels$outcome_cohort_name)
      }else{
        label <- paste0(unlist(as.list(labels)),collapse = ";")
      }
      return(label)
    }

    x_var <- input$incidenceAllInput_xAxis

    # As date x-axis
    if(x_var =="incidence_start_date"){
      summaryTable[[input$incidenceAllInput_xAxis]] <- as.Date(summaryTable[[input$incidenceAllInput_xAxis]])
    }

    cdm_title <- paste0(unique(summaryTable$cdm_name),collapse = ", ")

    x_min <- min(summaryTable[[input$incidenceAllInput_xAxis]])
    x_max <- max(summaryTable[[input$incidenceAllInput_xAxis]])

    p <- summaryTable %>% ggplot(aes(x=.data[[input$incidenceAllInput_xAxis]],
                                     y=as.numeric(.data[["incidence_100000_pys"]]),
                                     colour=!!rlang::sym(input$incidenceAllInput_colourBy),#.data[[input$incidenceAllInput_colourBy]],
                                     fill = !!rlang::sym(input$incidenceAllInput_colourBy),#.data[[input$incidenceAllInput_colourBy]],
                                     group = !!rlang::sym(input$incidenceAllInput_colourBy)#.data[[input$incidenceAllInput_colourBy]]
    )) +
      geom_errorbar(aes(ymin=as.numeric(incidence_100000_pys_95CI_lower) ,
                        ymax=as.numeric(incidence_100000_pys_95CI_upper)),
                    width=0) +
      geom_ribbon(aes(ymin=as.numeric(incidence_100000_pys_95CI_lower) ,
                      ymax=as.numeric(incidence_100000_pys_95CI_upper)
      ),
      alpha=0.3, show.legend = FALSE, na.rm = FALSE) +
      geom_point() +
      geom_line(linewidth = 0.25) +
      scale_color_hue() +
      scale_fill_hue() +
      # scale_y_continuous(labels = formatter) +
      scale_x_date(limits = c(x_min,x_max), breaks = seq(x_min, x_max, by = "1 year"), date_labels = "%Y")

    if(length(input$incidenceAllInput_facetBy) ==1) {
      facet_var <- as.formula(paste("~",input$incidenceAllInput_facetBy))
    } else{
      facet_var <- as.formula(paste("~",paste(input$incidenceAllInput_facetBy,collapse = "+")))
    }

    # custom_labeller <- function(variable,value){
    #   return(strwrap(x = paste(gsub("_|denominator|outcome_cohort_name"," ",variable,perl = TRUE),value,sep=" "),width = 75))
    # }
    formatLabel <- function(label){
      label <- stringr::str_to_title(as.character(gsub("_"," ",label)))
      return(label)
    }

    p <- p +
      facet_wrap( facet_var , scales = "free",shrink = FALSE, labeller = custom_labeller) +
      theme_bw() +
      theme(axis.text.y = element_text(size = plotSettingsIncAll$y_font_size, margin = margin(0,0,0,0)),
            axis.text.x = element_text(angle = 0, size = plotSettingsIncAll$x_font_size,margin = margin(0,0,0,0)),
            aspect.ratio = 0.33,
            axis.title.x = element_text(margin = margin(t = 0.5, unit = "lines")),
            axis.title.y = element_text(margin = margin(r = 0.5,unit = "lines")),
            # strip.background = element_rect(linewidth = NA,colour = NA),
            strip.text = element_text(size=12),
            panel.spacing.y = unit(plotSettingsIncAll$y_panel_spacing,"lines"),
            # panel.border = element_rect(colour = "black"),
            panel.spacing.x = unit(plotSettingsIncAll$x_panel_spacing,"lines"),#unit(0,"cm"),
            plot.margin = margin(t= 1,r = 1, b = 1, l = 1, "lines"),
            plot.title = element_text(size = plotSettingsIncAll$title_font_size)) +
      labs(x= formatLabel(x_var), y="Incidence 100000 pys",
           title= paste0("Incidence (All products) ",cdm_title),
           color= formatLabel(input$incidenceAllInput_colourBy), fill=NULL)


    # p
    pp <-  filterLegends(p)


    pp %>% plotly::layout(
      facet_col_spacing=0,  # Adjust this value as needed
      facet_row_spacing=0,
      pad = 0,
      height = plotSettingsIncAll$height,width = plotSettingsIncAll$width) %>%
      style(hovertemplate = paste0('X: ',input$incidenceAllInput_xAxis,': %{x} <br> Y: Incidence 100000 pys: %{y}')) %>%
      config(
        displayModeBar = TRUE,
        displaylogo = FALSE,
        setBackground = 'opaque',
        modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
      )

  })


  # Display the Incidence Plot (All Products):
  output$incidenceAll_plot <- renderPlotly({
    incidencePlot_allProducts() # Reactive plot call
  })

  # output$incidenceAll_plot <- renderPlot({
  #   incidencePlot_allProducts() # Reactive plot call
  # })

  # Export plot to PDF
  output$downloadIncidencePlotAll <-  downloadHandler(
    filename = function() {
      paste("plot_incidence_estimates_all_products_", Sys.Date(), ".png", sep="")
    },
    content = function(file) {
      plotly::save_image(incidencePlot_allProducts(), file = file)

    }
  )

  #}

  # Data rendering for Incidence Separate Products -------------------------------

  get_incSeparateProductsTable_data <- reactive({

    incSeperateProductsTable %>%
      filter(cdm_name %in% input$incidenceSepInput_cdm_name) %>%
      filter(outcome_cohort_name %in% input$incidenceSepInput_outcome_cohort_name) %>%
      filter(cohort_obscured %in% input$incidenceSepInput_cohort_obscured) %>%
      filter(result_obscured %in% input$incidenceSepInput_result_obscured) %>%
      filter(denominator_age_group %in% input$incidenceSepInput_denominator_age_group) %>%
      filter(denominator_sex %in% input$incidenceSepInput_denominator_sex) %>%
      filter(denominator_days_prior_observation %in% input$incidenceSepInput_denominator_days_prior_observation) %>%
      filter(denominator_start_date %in% input$incidenceSepInput_denominator_start_date) %>%
      filter(denominator_end_date %in% input$incidenceSepInput_denominator_end_date) %>%
      filter(analysis_outcome_washout %in% input$incidenceSepInput_analysis_outcome_washout) %>%
      filter(analysis_repeated_events %in% input$incidenceSepInput_analysis_repeated_events) %>%
      filter(analysis_complete_database_intervals %in% input$incidenceSepInput_analysis_complete_database_intervals) %>%
      filter(analysis_min_cell_count %in% input$incidenceSepInput_analysis_min_cell_count) %>%
      filter(analysis_interval %in% input$incidenceSepInput_analysis_interval) %>%
      filter(incidence_start_date %in% input$incidenceSepInput_incidence_start_date) %>%
      filter(incidence_end_date %in% input$incidenceSepInput_incidence_end_date)
  })

  output$incidenceTableSep <- renderReactable({
    summaryTable <- get_incSeparateProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })



  output$downloadIncidenceTableSep <-  downloadHandler(
    filename = function() {
      paste("incidence_estimates_sep_products_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(get_incSeparateProductsTable_data(), file, row.names = FALSE)
    }
  )

  # Create plot
  incidencePlot_sepProducts <- reactive({

    summaryTable <- get_incSeparateProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

    # Replace NA values using the Last Observation Carried Forward function from the zoo package:
    summaryTable$incidence_100000_pys <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys))
    summaryTable$incidence_100000_pys_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_lower))
    summaryTable$incidence_100000_pys_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_upper))

    x_var <- input$incidenceSepInput_xAxis


    if(x_var =="incidence_start_date"){
      summaryTable[[input$incidenceSepInput_xAxis]] <- as.Date(summaryTable[[input$incidenceSepInput_xAxis]])
    }

    x_min <- min(summaryTable[[input$incidenceSepInput_xAxis]])
    x_max <- max(summaryTable[[input$incidenceSepInput_xAxis]])

    cdm_title <- paste0(unique(summaryTable$cdm_name),collapse = ", ")

    p <- summaryTable %>% ggplot(aes(x=.data[[input$incidenceSepInput_xAxis]],
                                     y=as.numeric(.data[["incidence_100000_pys"]]),
                                     colour = !!rlang::sym(input$incidenceSepInput_colourBy),#.data[[input$incidenceSepInput_colourBy]],
                                     fill = !!rlang::sym(input$incidenceSepInput_colourBy),#.data[[input$incidenceSepInput_colourBy]],
                                     group = !!rlang::sym(input$incidenceSepInput_colourBy) #.data[[input$incidenceSepInput_colourBy]]
    )) +
      geom_errorbar(aes(ymin=as.numeric(incidence_100000_pys_95CI_lower) ,
                        ymax=as.numeric(incidence_100000_pys_95CI_upper)),
                    width=0) +
      geom_ribbon(aes(ymin=as.numeric(incidence_100000_pys_95CI_lower) ,
                      ymax=as.numeric(incidence_100000_pys_95CI_upper)
      ),
      alpha=0.3, show.legend = FALSE, na.rm = FALSE) +
      geom_point() +
      geom_line(linewidth = 0.25) +
      scale_color_hue() +
      scale_fill_hue() +
      # scale_y_continuous(labels = formatter) +
      scale_x_date(limits = c(x_min,x_max), breaks = seq(x_min, x_max, by = "1 year"), date_labels = "%Y")

    if(length(input$incidenceSepInput_facetBy) == 1) {
      facet_var <- as.formula(paste("~",input$incidenceSepInput_facetBy))
    } else{
      facet_var <- as.formula(paste("~",paste(input$incidenceSepInput_facetBy,collapse = "+")))
    }

    # custom_labeller <- function(variable,value){
    #   return(strwrap(x = paste(gsub("_|denominator|outcome_cohort_name"," ",variable,perl = TRUE),value,sep=" "),width = 75))
    # }

    custom_labeller <- function(labels){
      if("outcome_cohort_name" %in% colnames(labels)){
        label <- labels$outcome_cohort_name
      }else{
        label <- paste0(unlist(as.list(labels)),collapse = ";")
      }
      return(label)
    }

    formatLabel <- function(label){
      label <- stringr::str_to_title(as.character(gsub("_"," ",label)))
      return(label)
    }

    p <- p +
      facet_wrap( facet_var , scales = "free",shrink = FALSE, labeller = custom_labeller) +
      theme_bw() +
      theme(axis.text.y = element_text(size = plotSettingsIncSep$y_font_size, margin = margin(0,0,0,0)),
            axis.text.x = element_text(angle = 0, size = plotSettingsIncSep$x_font_size,margin = margin(0,0,0,0)),
            aspect.ratio = 0.33,
            axis.title.x = element_text(margin = margin(t = 0.5, unit = "lines")),
            axis.title.y = element_text(margin = margin(r = 0.5,unit = "lines")),
            # strip.background = element_rect(linewidth = NA,colour = NA),
            strip.text = element_text(size=12),
            panel.spacing.y = unit(plotSettingsIncSep$y_panel_spacing,"lines"),
            # panel.border = element_rect(colour = "black"),
            panel.spacing.x = unit(plotSettingsIncSep$x_panel_spacing,"lines"),#unit(0,"cm"),
            plot.margin = margin(t=1,r = 1, b = 1, l = 1, "lines"),
            plot.title = element_text(size = plotSettingsIncSep$title_font_size)) +
      labs(x=formatLabel(x_var), y="Incidence 100000 pys",
           title= paste0("Incidence (Sep. products) ",cdm_title),
           color=formatLabel(input$incidenceSepInput_colourBy), fill=NULL)


    pp <-  filterLegends(p)


    pp %>% plotly::layout(
      boxmode = "group",
      height = plotSettingsIncSep$height,width = plotSettingsIncSep$width) %>%
      style(hovertemplate = paste0('X: ',input$incidenceSepInput_xAxis,': %{x} <br> Y: Incidence 100000 pys: %{y}')) %>%
      config(
        displayModeBar = TRUE,
        displaylogo = FALSE,
        setBackground = 'opaque',
        modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
      )


  })


  # Display the Incidence Plot (Separate Products):
  observeEvent(input$dimension,{
    output$incidenceSep_plot <- renderPlotly({
      incidencePlot_sepProducts() # Reactive plot call
    })
  })

  # Export plot to PDF
  output$downloadIncidencePlotSep <-  downloadHandler(
    filename = function() {
      paste("plot_incidence_estimates_separate_products_", Sys.Date(), ".png", sep="")
    },
    content = function(file) {
      plotly::save_image(incidencePlot_sepProducts(),
                         format = "png",
                         file = file )
    }
  )


  # Reactive plot height:
  plotSettingsPrevAll <- plotSettingsServer("plotSettings_prevAll")
  plotSettingsPrevSep <- plotSettingsServer("plotSettings_prevSep")
  plotSettingsIncAll <- plotSettingsServer("plotSettings_incAll")
  plotSettingsIncSep <- plotSettingsServer("plotSettings_incSep")


  # plotHeight_prevAll <- eventReactive(input$resizeBtn_prevalenceAll, ignoreNULL = FALSE,{
  #   input$height_prevalenceAll_plot
  #
  # })
  # plotWidth_prevAll <- eventReactive(input$resizeBtn_prevalenceAll, ignoreNULL = FALSE,{
  #  input$width_prevalenceAll_plot
  #
  # })
  plotHeight_prevAll <- reactive({plotSettingsPrevAll$height})
  plotWidth_prevAll <- reactive({plotSettingsPrevAll$width})
  plotFontSizeTitle_prevAll <- reactive({plotSettingsPrevAll$title_font_size})
  plotFontSizeX_prevAll <- reactive({plotSettingsPrevAll$x_font_size})
  plotFontSizeY_prevAll <- reactive({plotSettingsPrevAll$y_font_size})
  plotAspectRatio_prevAll <- reactive({plotSettingsPrevAll$aspect_ratio})
  plotSpacingY_prevAll <- reactive({plotSettingsPrevAll$y_panel_spacing})
  plotSpacingX_prevAll <- reactive({plotSettingsPrevAll$x_panel_spacing})


  plotHeight_prevSep <- reactive({plotSettingsprevSep$height})
  plotWidth_prevSep <- reactive({plotSettingsprevSep$width})
  plotFontSizeTitle_prevSep <- reactive({plotSettingsprevSep$title_font_size})
  plotFontSizeX_prevSep <- reactive({plotSettingsprevSep$x_font_size})
  plotFontSizeY_prevSep <- reactive({plotSettingsprevSep$y_font_size})
  plotAspectRatio_prevSep <- reactive({plotSettingsprevSep$aspect_ratio})
  plotSpacingY_prevSep <- reactive({plotSettingsprevSep$y_panel_spacing})
  plotSpacingX_prevSep <- reactive({plotSettingsprevSep$x_panel_spacing})


  plotHeight_incAll <- reactive({plotSettingsincAll$height})
  plotWidth_incAll <- reactive({plotSettingsincAll$width})
  plotFontSizeTitle_incAll <- reactive({plotSettingsincAll$title_font_size})
  plotFontSizeX_incAll <- reactive({plotSettingsincAll$x_font_size})
  plotFontSizeY_incAll <- reactive({plotSettingsincAll$y_font_size})
  plotAspectRatio_incAll <- reactive({plotSettingsincAll$aspect_ratio})
  plotSpacingY_incAll <- reactive({plotSettingsincAll$y_panel_spacing})
  plotSpacingX_incAll <- reactive({plotSettingsincAll$x_panel_spacing})


  plotHeight_incSep <- reactive({plotSettingsincSep$height})
  plotWidth_incSep <- reactive({plotSettingsincSep$width})
  plotFontSizeTitle_incSep <- reactive({plotSettingsincSep$title_font_size})
  plotFontSizeX_incSep <- reactive({plotSettingsincSep$x_font_size})
  plotFontSizeY_incSep <- reactive({plotSettingsincSep$y_font_size})
  plotAspectRatio_incSep <- reactive({plotSettingsincSep$aspect_ratio})
  plotSpacingY_incSep <- reactive({plotSettingsincSep$y_panel_spacing})
  plotSpacingX_incSep <- reactive({plotSettingsincSep$x_panel_spacing})



  # Data rendering for Prevalence All Products -------------------------------
  get_prevAllProductsTable_data <- reactive({

    prevAllProductsTable %>%
      filter(cdm_name %in% input$prevalenceAllInput_cdm_name) %>%
      filter(prevalence_start_date %in% input$prevalenceAllInput_prevalence_start_date) %>%
      filter(prevalence_end_date %in% input$prevalenceAllInput_prevalence_end_date) %>%
      filter(cases_obscured %in% input$prevalenceAllInput_cases_obscured) %>%
      filter(result_obscured %in% input$prevalenceAllInput_result_obscured) %>%
      filter(denominator_age_group %in% input$prevalenceAllInput_denominator_age_group) %>%
      filter(denominator_sex %in% input$prevalenceAllInput_denominator_sex) %>% distinct()
  })


  # example data rendering for prevalence table All Products
  output$prevalenceTableAll <- renderReactable({
    summaryTable <- get_prevAllProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })




  # Create prevalence plot (All products)
  prevalencePlot_allProducts <- reactive({
    summaryTable <- get_prevAllProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

    # Replace NA values using the Last Observation Carried Forward function from the zoo package:
    summaryTable$prevalence <- zoo::na.locf(as.numeric(summaryTable$prevalence))
    summaryTable$prevalence_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$prevalence_95CI_lower))
    summaryTable$prevalence_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$prevalence_95CI_upper))

    x_var <- input$prevalenceAllInput_xAxis


    if(x_var =="prevalence_start_date"){
      summaryTable[[input$prevalenceAllInput_xAxis]] <- as.Date(summaryTable[[input$prevalenceAllInput_xAxis]])
    }

    x_min <- min(summaryTable[[input$prevalenceAllInput_xAxis]])
    x_max <- max(summaryTable[[input$prevalenceAllInput_xAxis]])

    cdm_title <- paste0(unique(summaryTable$cdm_name),collapse = ", ")

    colour_name <- unique(summaryTable[[input$prevalenceAllInput_colourBy]])

    # summaryTable <- summaryTable %>% tidyr::unite("facet_var",c(dplyr::all_of(input$prevalenceAllInput_facetBy)),remove = FALSE,sep = ";")
    # summaryTable <- summaryTable %>% tidyr::unite("color_var",c(dplyr::all_of(input$prevalenceAllInput_colourBy)),remove = FALSE,sep = ";")

    formatter <- function(x) {
      paste0(formatC(x*100,format = "f",digits = 8,drop0trailing = TRUE),"%")
    }

    custom_labeller <- function(labels){
      if("outcome_cohort_name" %in% colnames(labels)){
        label <- labels$outcome_cohort_name
      }else{
        label <- paste0(unlist(as.list(labels)),collapse = ";")
      }
      return(label)
    }

    p <- summaryTable %>% ggplot(aes(x=.data[[input$prevalenceAllInput_xAxis]],
                                     y=as.numeric(.data[["prevalence"]]),
                                     colour = factor(!!rlang::sym(input$prevalenceAllInput_colourBy)),#.data[[input$prevalenceAllInput_colourBy]],#,
                                     fill = factor(!!rlang::sym(input$prevalenceAllInput_colourBy)),#.data[[input$prevalenceAllInput_colourBy]],
                                     group = factor(!!rlang::sym(input$prevalenceAllInput_colourBy)) #.data[[input$prevalenceAllInput_colourBy]]
    )) +
      geom_ribbon(aes(ymin=as.numeric(prevalence_95CI_lower) ,
                      ymax=as.numeric(prevalence_95CI_upper)
      ),color = NA,
      alpha=0.3, show.legend = FALSE, na.rm = FALSE) +
      geom_errorbar(aes(ymin=as.numeric(prevalence_95CI_lower),
                        ymax=as.numeric(prevalence_95CI_upper)
                        #group = .data[[input$prevalenceAllInput_colourBy]]
      ),
      show.legend = FALSE,
      width=0,alpha = 1) +
      geom_line(linewidth = 0.25, show.legend = TRUE) +
      geom_point(show.legend = FALSE) +
      scale_color_hue() +
      scale_fill_hue() +
      scale_y_continuous(labels = formatter) +
      scale_x_date(limits = c(x_min,x_max), breaks = seq(x_min, x_max, by = "1 year"), date_labels = "%Y") +

      if(x_var %in% "prevalence_start_date"){
        scale_x_date(date_labels = "%Y")
      }else{
        NULL
      }


    if(length(input$prevalenceAllInput_facetBy) == 1) {
      facet_var <- as.formula(paste("~ ",input$prevalenceAllInput_facetBy, collapse = " "))
    } else{
      facet_var <- as.formula(paste("~ ",paste(rlang::syms(input$prevalenceAllInput_facetBy),collapse = "+")))
    }

    # message("---:", input$prevalenceAllInput_colourBy)

    formatLabel <- function(label){
      label <- stringr::str_to_title(as.character(gsub("_"," ",label)))
      return(label)
    }

    p <- p +
      facet_wrap( facet_var , scales = "free",shrink = FALSE, labeller = custom_labeller) +
      theme_bw() +
      theme(axis.text.y = element_text(size = plotSettingsPrevAll$y_font_size, margin = margin(0,0,0,0)),
            axis.text.x = element_text(angle = 0, size = plotSettingsPrevAll$x_font_size,margin = margin(0,0,0,0)),
            aspect.ratio = 0.33,
            axis.title.x = element_text(margin = margin(t = 0.5, unit = "lines")),
            axis.title.y = element_text(margin = margin(r = 0.5,unit = "lines")),
            # strip.background = element_rect(linewidth = NA,colour = NA),
            strip.text = element_text(size=12),
            panel.spacing.y = unit(plotSettingsPrevAll$y_panel_spacing,"lines"),
            # panel.border = element_rect(colour = "black"),
            panel.spacing.x = unit(plotSettingsPrevAll$x_panel_spacing,"lines"),#unit(0,"cm"),
            plot.margin = margin(t=1,r = 1, b = 1, l = 1, "lines"),
            plot.title = element_text(size = plotSettingsPrevAll$title_font_size)) +
      labs(x=formatLabel(x_var), y="Prevalence",
           title= paste0("Prevalence (All products) ",cdm_title),
           fill = formatLabel(input$prevalenceAllInput_colourBy),
           color = formatLabel(input$prevalenceAllInput_colourBy)) +
      # scale_fill_manual(values = c("IPCI"="green","IQVIA DA Germany"="purple"),breaks = c("IPCI","IQVIA DA Germany"), labels = c("IPCI","IQVIA DA Germany"), guide =FALSE) +
      # scale_color_manual(values = c("IPCI"="green","IQVIA DA Germany"="purple"),breaks = c("IPCI","IQVIA DA Germany"), labels = c("IPCI","IQVIA DA Germany")) +
      guides(fill = FALSE) +
      # scale_color_manual(values = c("IPCI"="green","IQVIA DA Germany"="purple"),breaks = c("IPCI","IQVIA DA Germany"), labels = c("IPCI","IQVIA DA Germany")) +
      scale_x_date(expand = c(0,0))


    pp <-  filterLegends(p)

    # pp <- girafe(p)




    pp %>% plotly::layout(
      height = plotSettingsPrevAll$height,width = plotSettingsPrevAll$width) %>%
      style(hovertemplate = paste0('X: ',input$prevalenceAllInput_xAxis,': %{x} <br> Y: Prevalence: %{y:e}')) %>%
      config(
        displayModeBar = TRUE,
        displaylogo = FALSE,
        setBackground = 'opaque',
        modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
      )

  })


  # Display the Prevalence Plot (All Products):
  #To make the responsive to the change in UI size
  observeEvent(input$dimension,{

    output$prevalenceAll_plot <- renderPlotly({

      prevalencePlot_allProducts() # Reactive plot call
    })

  })

  # Observe reactive input for adjusting plot height (Prevalence All Products):
  # observeEvent(input$resizeBtn_prevalenceAll, {
  #   #width <- input$plotWidth
  #   height <- input$height_prevalenceAll_plot
  #
  #   session$sendCustomMessage(type = "resizePlot", message = list(height = height))
  # })
  #
  # session$onFlushed(function() {
  #   session$sendCustomMessage(type = "resizePlot", message = list( height = input$height_prevalenceAll_plot))
  # }, once = TRUE)
  #

  # Export plot to PDF
  output$downloadPrevalencePlotAll <-  downloadHandler(
    filename = function() {
      paste("plot_prevalence_estimates_all_products_", Sys.Date(), ".png", sep="")
    },
    content = function(file) {
      plotly::save_image(prevalencePlot_allProducts(), file = file)
    }
  )

  # Data rendering for Prevalence Separate Products -------------------------------
  get_prevSepProductsTable_data <- reactive({

    prevSeperateProductsTable %>%
      filter(cdm_name %in% input$prevalenceSepInput_cdm_name) %>%
      filter(prevalence_start_date %in% input$prevalenceSepInput_prevalence_start_date) %>%
      filter(prevalence_end_date %in% input$prevalenceSepInput_prevalence_end_date) %>%
      filter(outcome_cohort_name %in% input$prevalenceSepInput_outcome_cohort_name) %>%
      #filter(denominator_cohort_name %in% input$prevalenceSepInput_denominator_cohort_name) %>%
      filter(cases_obscured %in% input$prevalenceSepInput_cases_obscured) %>%
      filter(result_obscured %in% input$prevalenceSepInput_result_obscured) %>%
      filter(denominator_age_group %in% input$prevalenceSepInput_denominator_age_group) %>%
      filter(denominator_sex %in% input$prevalenceSepInput_denominator_sex)
  })

  output$prevalenceTableSep <- renderReactable({
    summaryTable <- get_prevSepProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })



  # Create prevalence plot (Sep products)
  prevalencePlot_sepProducts <- reactive({
    summaryTable <- get_prevSepProductsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

    # Replace NA values using the Last Observation Carried Forward function from the zoo package:
    summaryTable$prevalence <- zoo::na.locf(as.numeric(summaryTable$prevalence))
    summaryTable$prevalence_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$prevalence_95CI_lower))
    summaryTable$prevalence_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$prevalence_95CI_upper))

    x_var <- input$prevalenceSepInput_xAxis


    if(x_var =="prevalence_start_date"){
      summaryTable[[input$prevalenceSepInput_xAxis]] <- as.Date(summaryTable[[input$prevalenceSepInput_xAxis]])
    }

    x_min <- min(summaryTable[[input$prevalenceSepInput_xAxis]])
    x_max <- max(summaryTable[[input$prevalenceSepInput_xAxis]])

    formatter <- function(x) {
      paste0(formatC(x*100,format = "f",digits = 8,drop0trailing = TRUE),"%")
    }

    custom_labeller <- function(labels){
      if("outcome_cohort_name" %in% colnames(labels)){
        label <- labels$outcome_cohort_name
      }else{
        label <- paste0(unlist(as.list(labels)),collapse = ";")
      }
      return(label)
    }


    cdm_title <- paste0(unique(summaryTable$cdm_name),collapse = ", ")

    # summaryTable <- summaryTable %>% tidyr::unite("facet_var",c(dplyr::all_of(input$prevalenceSepInput_facetBy)),remove = FALSE,sep = ";")
    summaryTable <- summaryTable %>% tidyr::unite("color_var",c(dplyr::all_of(input$prevalenceSepInput_colourBy)),remove = FALSE,sep = ";")

    p <- summaryTable %>% ggplot(aes(x=.data[[input$prevalenceSepInput_xAxis]],
                                     y=as.numeric(.data[["prevalence"]]),
                                     colour = color_var,#.data[[input$prevalenceSepInput_colourBy]],
                                     fill = color_var,#.data[[input$prevalenceSepInput_colourBy]],
                                     group = color_var,#.data[[input$prevalenceSepInput_colourBy]]
    )) +
      # geom_ribbon_interactive(aes(ymin=as.numeric(prevalence_95CI_lower) ,
      #                                            ymax=as.numeric(prevalence_95CI_upper)
      #                            ), alpha=0.3, show.legend = FALSE, na.rm = FALSE,color =NA) +
      # geom_errorbar_interactive(aes(ymin=as.numeric(prevalence_95CI_lower),
      #                   ymax=as.numeric(prevalence_95CI_upper)),
      #               width=0, show.legend = FALSE) +
      # geom_point_interactive(show.legend = TRUE, aes(tooltip=as.numeric(.data[["prevalence"]]))) +
      # geom_line_interactive(linewidth = 0.25, show.legend = TRUE) +

      geom_ribbon(aes(ymin=as.numeric(prevalence_95CI_lower) ,
                      ymax=as.numeric(prevalence_95CI_upper)
      ), alpha=0.3, show.legend = FALSE, na.rm = FALSE,color =NA) +
      geom_errorbar(aes(ymin=as.numeric(prevalence_95CI_lower),
                        ymax=as.numeric(prevalence_95CI_upper)),
                    width=0, show.legend = FALSE) +
      geom_point(show.legend = TRUE) +
      geom_line(linewidth = 0.25, show.legend = TRUE) +
      scale_color_hue() +
      scale_fill_hue() +
      scale_y_continuous(labels = formatter) +
      scale_x_date(limits = c(x_min,x_max), breaks = seq(x_min, x_max, by = "year"),date_breaks = seq(x_min, x_max, by = "year"),
                   date_labels = "%Y", expand = expansion(mult = c(0.01,0.01))) +

      if(x_var %in% "prevalence_start_date"){
        scale_x_date(date_labels = "%Y")
      }else{
        NULL
      }

    # custom_labeller <- function(variable,value){
    #   return(strwrap(x = paste(gsub("_|denominator|outcome_cohort_name"," ",variable,perl = TRUE),value,sep=" "),width = 75))
    # }

    if(length(input$prevalenceSepInput_facetBy) == 1) {
      facet_var <- as.formula(paste("~",input$prevalenceSepInput_facetBy))
    } else{
      facet_var <- as.formula(paste("~",paste(input$prevalenceSepInput_facetBy,collapse = "+")))
    }

    formatLabel <- function(label){
      label <- stringr::str_to_title(as.character(gsub("_"," ",label)))
      return(label)
    }

    p <- p +
      facet_wrap( facet_var , scales = "free",shrink = FALSE) +#, labeller = custom_labeller) +
      theme_bw() +
      theme(axis.text.y = element_text(size = plotSettingsPrevSep$y_font_size, margin = margin(0,0,0,0)),
            axis.text.x = element_text(angle = 0, size = plotSettingsPrevSep$x_font_size, margin = margin(0,0,0,0)),
            aspect.ratio = 0.4,
            axis.title.x = element_text(margin = margin(t = 0.5, unit = "lines")),
            axis.title.y = element_text(margin = margin(r = 0.5,unit = "lines")),
            # strip.background = element_rect(linewidth = NA,colour = NA),
            strip.text = element_text(size=12),
            panel.spacing.y = unit(plotSettingsPrevSep$y_panel_spacing,"lines"),
            # panel.border = element_rect(colour = "black",linewidth = 2),
            panel.spacing.x = unit(plotSettingsPrevSep$x_panel_spacing,"lines"),#unit(0,"cm"),
            plot.margin = margin(t=1,r = 1, b = 1, l = 1, "lines"),
            plot.title = element_text(size = plotSettingsPrevSep$title_font_size)) +
      labs(x=formatLabel(x_var), y= formatLabel("Prevalence"),
           title= paste0("Prevalence (Sep. products) ",cdm_title),
           color=formatLabel(input$prevalenceSepInput_colourBy),fill=NULL) +
      guides(fill = "none", color = guide_legend(override.aes = list(linetype = "solid")))

    # p

    pp <-  filterLegends(p)

    # pp <- girafe(ggobj = p, options = list(
    #        opts_hover(css = ''),
    #        opts_sizing(rescale = TRUE),
    #        opts_hover_inv(css = "opacity:0.1;")
    #    ),
    #    height_svg = 12,
    #    width_svg = 25
    #    )

    pp %>%
      layout(height = plotSettingsPrevSep$height,width = plotSettingsPrevSep$width) %>%
      style(hovertemplate = paste0('X: ',input$prevalenceSepInput_xAxis,': %{x} <br> Y: Prevalence: %{y:e%}')) %>%
      config(
        displayModeBar = TRUE,
        displaylogo = FALSE,
        setBackground = 'opaque',
        modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
      )

  })


  # Display the Prevalence Plot (All Products):
  output$prevalenceSep_plot <- renderPlotly({
    prevalencePlot_sepProducts() # Reactive plot call
  })

  # output$prevalenceSep_plot <- renderPlot({
  #   prevalencePlot_sepProducts() # Reactive plot call
  # })
  #
  # Export plot to PDF
  output$downloadPrevalencePlotSep <-  downloadHandler(
    filename = function() {
      paste("plot_prevalence_estimates_separate_products_", Sys.Date(), ".png", sep="")
    },
    content = function(file) {
      plotly::save_image(prevalencePlot_sepProducts(), file = file)
    }
  )



  # Data rendering for Demographics -------------------------------
  get_demographicsTable_data <- reactive({


    if (input$demographicsInput_variable_name !="Sex") {
      demographicsTable %>%
        filter(cdm_name %in% input$demographicsInput_cdm_name) %>%
        filter(group_level %in% input$demographicsInput_group_level) %>%
        filter(variable_name %in% input$demographicsInput_variable_name) %>%
        #filter(variable_level %in% input$demographicsInput_variable_level) %>%
        filter(strata_name %in% input$demographicsInput_strata_name) %>%
        filter(estimate_name %in% input$demographicsInput_estimate_name) %>%
        filter(estimate_type %in% input$demographicsInput_estimate_type) %>%
        select(-c("additional_name","additional_level"))


    } else {
      demographicsTable %>%
        filter(cdm_name %in% input$demographicsInput_cdm_name) %>%
        filter(group_level %in% input$demographicsInput_group_level) %>%
        filter(variable_name %in% input$demographicsInput_variable_name) %>%
        filter(variable_level %in% input$demographicsInput_variable_level) %>%
        filter(strata_name %in% input$demographicsInput_strata_name) %>%
        filter(estimate_name %in% input$demographicsInput_estimate_name) %>%
        filter(estimate_type %in% input$demographicsInput_estimate_type) %>%
        select(-c("additional_name","additional_level"))

    }




  })

  # example data rendering for indications
  output$demographicsTable <- renderReactable({
    summaryTable <- get_demographicsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T, defaultPageSize = 12)

  })

  output$download_demographicsTable <-  downloadHandler(
    filename = function() {
      paste("demographics_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      summaryTable <- get_demographicsTable_data()
      write.csv(summaryTable, file, row.names = FALSE)
    }
  )

  # Data rendering for Char Indications -------------------------------
  get_charIndicationsTable_data <- reactive({

    charIndicationsTable %>%
      filter(cdm_name %in% input$charIndicationsInput_cdm_name) %>%
      filter(group_level %in% input$charIndicationsInput_group_level) %>%
      filter(variable_level %in% input$charIndicationsInput_variable_level) %>%
      filter(strata_name %in% input$charIndicationsInput_strata_name) %>%
      filter(estimate_name %in% input$charIndicationsInput_estimate_name) %>%
      filter(estimate_type %in% input$charIndicationsInput_estimate_type) %>%
      select(-c("additional_name","additional_level"))
  })

  # example data rendering for indications
  output$charIndicationsTable <- renderReactable({
    summaryTable <- get_charIndicationsTable_data()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)

  })


  output$download_charIndicationsTable <-  downloadHandler(
    filename = function() {
      paste("indications_table", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      summaryTable <- get_charIndicationsTable_data()
      write.csv(summaryTable, file, row.names = FALSE)
    }
  )


  ### Get Indications Characteristics tidy table
  output$charIndicationsTable_tidy <- render_gt({
    summaryResult <- get_charIndicationsTable_data()
    shiny::validate(need(nrow(summaryResult) > 0, "No results for selected inputs"))
    #summaryResult
    pivotSettings(
      summaryResult %>%
        mutate(variable = variable_name,
               estimate = estimate_value),
      long = list(
        "Variable" = c(level = "variable"),
        "Level" = c(level = "variable_level"),
        "Format" = c(level = "format")
      ),
      wide = list(
        "CDM name" = c(level = "cdm_name"),
        "Group" = c(level = "group_level"),
        "Strata" = c(level = "strata_level")
      )
    )
  })

  #

  ### Download Characteristics tidy table as Word
  output$download_charIndicationsTable_tidy_word <- downloadHandler(
    filename = function() {
      "indicationsCharacteristicsTable.docx"
    },
    content = function(file) {
      x <- get_charIndicationsTable_data() %>%
        gt()

      gtsave(x, file)
    }
  )



  ### Get data Large-scale Conditions table
  get_lsc_conditions_data <- reactive({
    lscConditionsTable %>%
      filter(cdm_name %in% input$lscConditionsInput_cdm_name) %>%
      filter(group_level %in% input$lscConditionsInput_group_level) %>%
      filter(strata_name %in% input$lscConditionsInput_strata_name) %>%
      filter(variable_name %in% input$lscConditionsInput_variable_name) %>%
      filter(variable_level %in% input$lscConditionsInput_variable_level) %>%
      filter(estimate_name %in% input$lscConditionsInput_estimate_name)
  })

  # example data rendering for co-morbidities
  output$lscConditionsTable <- renderReactable({

    top_n_value <- input$lscConditionsTable_input_topN
    summaryTable <- get_lsc_conditions_data() %>%
      arrange(desc(estimate_value)) %>%
      head(top_n_value)

    # summaryTable <- get_lsc_conditions_data() %>%
    #   group_by(cdm_name,group_level,strata_name,variable_name,variable_level,estimate_name) %>%
    #   slice_max(n = top_n_value,order_by = estimate_value) %>%
    #   ungroup() %>%
    #   arrange(desc(estimate_value))

    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })


  output$download_lscConditionsTable <-  downloadHandler(
    filename = function() {
      paste("large_scale_conditions_table_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {

      top_n_value <- input$lscConditionsTable_input_topN
      summaryTable <- get_lsc_conditions_data() %>%
        arrange(desc(estimate_value)) %>%
        head(top_n_value)

      write.csv(summaryTable, file, row.names = FALSE)
    }
  )


  ### Get Large-scale Conditions tidy table
  output$lscConditionsTable_tidy <- render_gt({
    summaryResult <- get_lsc_conditions_data()
    shiny::validate(need(nrow(summaryResult) > 0, "No results for selected inputs"))

    #top_n_value <- input$lscConditionsTable_input_topN

    summaryResult_tidy <- summaryResult %>%
      slice_max(order_by = estimate_value,n = 10,na_rm = F, by = estimate_name) %>%
      ungroup()

    pivotSettings(
      summaryResult_tidy %>%
        mutate(variable = variable_name,
               estimate = estimate_value),
      long = list(
        #"Group" = c(level = "group_level"),
        "Variable" = c(level = "variable"),
        "Level" = c(level = "variable_level"),
        "Format" = c(level = "format")
      ),
      wide = list(
        "CDM name" = c(level = "cdm_name"),
        "Strata" = c(level = "strata_level")#,
        #"Group" = c(level = "group_level")
      )
    )
  })


  ### Download Large-scale Conditions tidy table
  output$download_lscConditionsTable_tidy_word <- downloadHandler(
    filename = function() {
      "largeScaleConditionsTable.docx"
    },
    content = function(file) {
      summaryResult <- get_lsc_conditions_data()

      summaryResult_tidy <- summaryResult %>%
        slice_max(order_by = estimate_value,n = 10,na_rm = F, by = estimate_name) %>%
        ungroup()

      x <- summaryResult_tidy %>% gt()
      #shiny::validate(need(nrow(x) > 0, "No results for selected inputs"))
      gtsave(x, file)
    }
  )


  # Drug era table ----------------------------------------------------------

  get_drugEraTable <- reactive({
    lscDrugEraTable %>%
      filter(cdm_name %in% input$drugEraInput_cdm_name) %>%
      filter(group_level %in% input$drugEraInput_group_level) %>%
      filter(variable_name %in% input$drugEraInput_variable_name)
  })

  # Data rendering for co-medications
  output$lscDrugEraTable <- renderReactable({
    summaryTable <- get_drugEraTable()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })


  output$download_lscDrugEraTable <-  downloadHandler(
    filename = function() {
      paste("large_scale_drug_era_table_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {

      summaryTable <- get_drugEraTable()
      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

      write.csv(summaryTable, file, row.names = FALSE)
    }
  )


  # Drug exposure table -----------------------------------------------------

  get_drugExpTable <- reactive({
    lscDrugExposureTable %>%
      filter(cdm_name %in% input$drugExpInput_cdm_name) %>%
      filter(group_level %in% input$drugExpInput_group_level) %>%
      filter(variable_name %in% input$drugExpInput_variable_name)
  })

  # Data rendering for co-medications
  output$lscDrugExpTable <- renderReactable({
    summaryTable <- get_drugExpTable()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })


  output$download_lscDrugExpTable <-  downloadHandler(
    filename = function() {
      paste("large_scale_drug_exposure_table", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {

      summaryTable <- get_drugExpTable()
      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

      write.csv(summaryTable, file, row.names = FALSE)
    }
  )


  # Drug duration table ----------------------------------------------------------

  get_drugDurationTable <- reactive({
    drugDurationTable %>%
      filter(cdm_name %in% input$drugDurationInput_cdm_name) %>%
      filter(group_level %in% input$drugDurationInput_group_level) %>%
      filter(variable_name %in% input$drugDurationInput_variable_name)
  })

  # Data rendering for co-medications
  output$drugDurationTable <- renderReactable({
    summaryTable <- get_drugDurationTable()
    shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
    reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)
  })


  output$download_drugDurationTable <-  downloadHandler(
    filename = function() {
      paste("drug_duration_table_", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {

      summaryTable <- get_drugDurationTable()
      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

      write.csv(summaryTable, file, row.names = FALSE)
    }
  )


  output$myImage <- renderImage({
    # Path to the image file
    filename <- normalizePath(here("www/Cholesterol.png"))

    # Return a list containing the filename
    list(src = filename, alt = "custom image")
  }, deleteFile = FALSE)



}

shinyApp(ui = ui, server = server)

