# Front-end structure
# Define UI --------------------

charIndicationsUI <- function(id,data) {

  ns <- NS(id)


  style <- "display: inline-block;vertical-align:top; width: 200px;"
  fluidRow(
    tagList(
      div(
        style = style,
        pickerInput(
          inputId = ns("cdm_name"),
          label = "CDM name",
          choices = unique(data$cdm_name),
          selected =  unique(data$cdm_name),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("cohort_name"),
          label = "Cohort name",
          choices = unique(data$cohort_name),
          selected =  unique(data$cohort_name),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("type"),
          label = "Type",
          choices = unique(data$type),
          selected =  unique(data$type),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("window_name"),
          label = "Time window",
          choices = unique(data$window_name),
          selected =  unique(data$window_name),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      )
    ),
    tabsetPanel(
      type = "tabs",
      # Add Incidence Table panel -------------------
      tabPanel(
        "Patient-level Characterisation (Indications)",
        icon = icon("th"),
        downloadButton(
          outputId = ns("downloadTable"),
          label = "Download current estimates (CSV)",
          icon = shiny::icon("download")
        ),
        reactableOutput(ns("table"))
      )
    )
  )



}


# Back-end functionality
# Define Server --------------------

charIndicationsServer <- function(id,data) {
  #stopifnot(is.reactive(cdm_name))



  moduleServer(id, function(input,output,session) {



    # Data rendering for Incidence All Products -------------------------------

    get_charIndicationsTable_data <- reactive({

      data %>%
        filter(cdm_name %in% input$cdm_name) %>%
        filter(cohort_name %in% input$cohort_name) %>%
        filter(type %in% input$type) %>%
        filter(window_name %in% input$window_name)

    })




    output$table <- renderReactable({

      summaryTable <- get_charIndicationsTable_data()
      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
      reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)

    })



    # Download filtered incidence table
    output$downloadTable <-  downloadHandler(
      filename = function() {
        paste("patient_level_characteristics_table_", Sys.Date(), ".csv", sep="")
      },
      content = function(file) {
        summaryTable <- get_charIndicationsTable_data()
        write.csv(summaryTable, file, row.names = FALSE)
      }
    )


    # output$tidyTable <- render_gt({
    #   summaryResult <- get_charIndicationsTable_data()
    #   shiny::validate(need(nrow(summaryResult) > 0, "No results for selected inputs"))
    #
    #   pivotSettings(
    #     summaryResult %>%
    #       mutate(variable = variable_name,
    #              estimate = estimate_value),
    #     long = list(
    #       "Variable" = c(level = "variable"),
    #       "Level" = c(level = "variable_level"),
    #       "Format" = c(level = "format")
    #     ),
    #     wide = list(
    #       "CDM name" = c(level = "cdm_name"),
    #       "Group" = c(level = "group_level"),
    #       "Strata" = c(level = "strata_level")
    #     )
    #   )
    # })



    ### Download Characteristics tidy table as Word
    # output$download_tidy_word <- downloadHandler(
    #   filename = function() {
    #     "PatientLevelCharacteristicsTable.docx"
    #   },
    #   content = function(file) {
    #     x <- get_charIndicationsTable_data() %>%
    #       gt()
    #
    #     gtsave(x, file)
    #   }
    # )

  })
}




