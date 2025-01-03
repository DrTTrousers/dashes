library(shiny)
library(bs4Dash)


plotSettingsUI <- function(id) {
  ns <- NS(id)

  tagList(
    h3("Plot settings"),
    div(style = "display: flex; flex-direction: column; align-items: flex-start; gap: 1px;font-size: 10px",
        div(style = "width: 50%;",
            numericInput(inputId = ns("height_plot"), label = "Plot height (pixels):", value = 800, min = 0, max = 2000)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("width_plot"), label = "Plot width (pixels):", value = 1600, min = 0, max = 2000)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("title_font_size_plot"), label = "Title Font Size:", value = 12, min = 0, max = 20)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("x_font_size_plot"), label = "X-axis Font Size:", value = 11, min = 0, max = 20)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("y_font_size_plot"), label = "Y-axis Font Size:", value = 11, min = 0, max = 20)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("x_panel_spacing"), label = "X-Panel Spacing", value = 0, min = 0.1, max = 2)),
        div(style = "width: 50%;",
            numericInput(inputId = ns("y_panel_spacing"), label = "Y-Panel Spacing", value = 0.33, min = 0.1, max = 2)),
        div(style = "width: 50%; margin-top: -10px;",
            actionButton(ns("resizeBtn"), "Update Plot",status = "primary", icon = icon("up-right-and-down-left-from-center"),
                         style = "font-size: 10px; padding: 3px 5px; width: 70px;"))
    ),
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





# Define UI
ui <- dashboardPage(
# ui <- page_sidebar()
  dashboardHeader(title = "Plot Settings"),
  dashboardSidebar(),
  dashboardBody(
    # use_theme(mint_theme),
    fluidRow(
      # br(), plotSettingsUI("plotSettings"),br(),
      bs4Dash::box(
        title = "Plot Settings",
        status = "white",
        solidHeader = FALSE,
        collapsible = TRUE,
        maximizable = TRUE,
        width = 9,
        bslib::layout_sidebar(
          fillable = TRUE,
          fill = TRUE,
          sidebar = sidebar(
        plotSettingsUI("plotSettings")
        ),
        plotOutput("plot")
        )
        )
      )
    )
  )


# Define server
server <- function(input, output, session) {
  plotSettings_in <- plotSettingsServer("plotSettings")

  output$plot <- renderPlot({
    # Use the reactive values from plotSettings to adjust the plot
    plot(1:10, main = "Sample Plot",
         cex.main = plotSettings_in$title_font_size / 10,
         cex.axis = plotSettings_in$x_font_size / 10,
         cex.lab = plotSettings_in$y_font_size / 10)
  })
}

# # Run the application
shinyApp(ui = ui, server = server)
