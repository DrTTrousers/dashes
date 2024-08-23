
demographicsUI <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      style = "display: inline-block;vertical-align:top; width: 200px;",
      pickerInput(
        inputId = ns("demographics_cdm_name"),
        label = "CDM name",
        choices = cdm_names,
        selected =  cdm_names,
        options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
        multiple = FALSE
      )
    ),
    reactableOutput(ns("demographics_table"))
  )



}

demographicsServer <- function(id,data) {
  #stopifnot(is.reactive(cdm_name))



  moduleServer(id, function(input,output,session) {

    filtered_table <- reactive({
      req(input$demographics_cdm_name)
      data %>% filter(cdm_name %in% input$demographics_cdm_name)
    })

    output$demographics_table <- renderReactable({
      reactable(filtered_table(),filterable = T,striped = T,resizable = T, bordered = T)
      })
  })
}
