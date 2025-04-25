# Front-end structure
# Define UI --------------------
databaseDetailsModuleUI <- function(id, data) {
  ns <- NS(id)

  style <- "display: inline-block;vertical-align:top; width: 200px;"

  vbs <- list(

    value_box(
      title = "",
      value = data$cdm_name,
      full_screen = TRUE,
      fill = TRUE,
      showcase = bs_icon("database-fill"),
      theme = value_box_theme(bg = iqvia_colors["lt4"], fg = "#2B3A42")#,
       #p(
        # data$cdm_description #,
        # h4("CDM version"),
        # tagList(bs_icon("clock"),data$cdm_version),
        # h4("CDM release date"),
        # tagList(bs_icon("calendar-week"),data$cdm_release_date)
       #)
    ),

    value_box(
      title = "CDM version",
      value = data$cdm_version,
      showcase = bs_icon("card-list"),
      theme = value_box_theme(bg = iqvia_colors["lt4"], fg = "#2B3A42")
    ),

    value_box(
      title = "CDM release date",
      value = data$cdm_release_date,
      showcase = bs_icon("calendar-week"),
      theme = value_box_theme(bg = iqvia_colors["lt4"], fg = "#2B3A42")
    ),

    value_box(
      title = "Person count",
      value = scales::comma(as.numeric(data$person_count)),
      showcase = bs_icon("people-fill"),
      theme = value_box_theme(bg = iqvia_colors["lt4"], fg = "#2B3A42")
    )#,
#
#     value_box(
#       title = "Observation period count",
#       value = scales::comma(as.numeric(data$observation_period_count)),
#       showcase = bs_icon("bar-chart"),
#       theme = value_box_theme(bg = iqvia_colors["lt4"], fg = "#2B3A42")
#     )
#



  )

  fluidRow(




    layout_column_wrap(
      width = "250px",fillable = TRUE,fixed_width = FALSE,
      height = "100px",
      !!!vbs
    ),


    card(
      card_header("Database details"),
      full_screen = TRUE,
      fill = TRUE,
      reactableOutput(ns("table"),width = "100%")
    )
  )




}




# Back-end functionality
# Define Server --------------------
databaseDetailsModuleServer <- function(id,data) {

  moduleServer(id, function(input,output,session) {

       output$table <- renderReactable({

      shiny::validate(need(nrow(data) > 0, "No results for selected inputs"))
      reactable(data,striped = T,resizable = T, bordered = T)
    })


  })
}



