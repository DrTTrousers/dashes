# Front-end structure
# Define UI --------------------
databaseDetailsUI <- function(id) {
  ns <- NS(id)

  style <- "display: inline-block;vertical-align:top; width: 200px;"
  fluidRow(
    box(
      title = "Database details",
      status = "primary",
      solidHeader = TRUE,
      width = 12,
      #height = "1cm",
      collapsible = TRUE,
      collapsed = TRUE,
      maximizable = TRUE,
      reactableOutput(ns("table"),width = "100%")
    )
  )




}

# Back-end functionality
# Define Server --------------------
databaseDetailsServer <- function(id,data) {

  moduleServer(id, function(input,output,session) {

    output$table <- renderReactable({

      shiny::validate(need(nrow(data) > 0, "No results for selected inputs"))
      reactable(data,striped = T,resizable = T, bordered = T)
    })


  })
}



