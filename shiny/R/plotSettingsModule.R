plotSettingsUI <- function(id) {
  ns <- NS(id)
  tagList(
    br(), h4("Plotting settings"), br(),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("height_plot"), label = "Plot height (pixels):", value = 800, min = 0, max = 2000)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("width_plot"), label = "Plot width (pixels):", value = 1600, min = 0, max = 2000)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("title_font_size_plot"), label = "Title Font Size:", value = 14, min = 0, max = 20)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("x_font_size_plot"), label = "X-axis Font Size:", value = 14, min = 0, max = 20)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("y_font_size_plot"), label = "Y-axis Font Size:", value = 14, min = 0, max = 20)),
    # div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
    #     numericInput(inputId = ns("aspect_ratio"), label = "Aspect ratio \n [0-1]:", value = 0.33, min = 0.1, max = 2)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("x_panel_spacing"), label = "X-Panel Spacing", value = 0, min = 0.1, max = 2)),
    div(style = "display: inline-block;vertical-align:bottom; width: 100px;",
        numericInput(inputId = ns("y_panel_spacing"), label = "Y-Panel Spacing", value = 0, min = 0.1, max = 2)),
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
                                   y_font_size=11,aspect_ratio=0.33,y_panel_spacing=0.05,x_panel_spacing=0.05)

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
