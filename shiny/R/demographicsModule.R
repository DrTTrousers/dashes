
demographicsUI <- function(id) {
  ns <- NS(id)

  style <- "display: inline-block;vertical-align:top; width: 200px;"
fluidRow(
  box(title = "Demographics table 1",
      status = "primary",
      solidHeader = TRUE,
      width = 6,
      #height = "1cm",
      collapsible = TRUE,
      collapsed = TRUE,
      maximizable = TRUE,
      column(6,
      pickerInputUI(id=ns("pickers"),data=mtcars,picker_columns=colnames(mtcars),col_choices=NULL,col_selected=NULL,col_multiple=NULL)),
      column(6,reactableOutput(ns("table")))),

  box(
    title = "Demographics table",
    status = "primary",
    solidHeader = TRUE,
    width = 6,
    #height = "1cm",
    collapsible = TRUE,
      collapsed = TRUE,
    maximizable = TRUE,
  column(6,
  tagList(
    div(
      style = style,
      pickerInput(
        inputId = ns("cdm_name"),
        label = "CDM name",
        choices = unique(demographics$cdm_name),
        selected =  unique(demographics$cdm_name),
        options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
        multiple = FALSE
      )
    ),
    div(
      style = style,
      pickerInput(
        inputId = ns("group_level"),
        label = "Group",
        choices = unique(demographics$group_level),
        selected =  unique(demographics$group_level),
        options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
        multiple = TRUE
      )
    ),
    div(
      style = style,
      pickerInput(
        inputId = ns("variable_level"),
        label = "Variable",
        choices = unique(demographics$variable_level),
        selected =  unique(demographics$variable_level),
        options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
        multiple = TRUE
      )
    ),
    div(
      style = style,
      pickerInput(
        inputId = ns("strata_name"),
        label = "Strata",
        choices = unique(demographics$strata_name),
        selected =  unique(demographics$strata_name),
        options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
        multiple = TRUE
      )

    ),
    div(
      style = style,
      pickerInput(
        inputId = ns("estimate_name"),
        label = "Estimate name",
        choices = unique(demographics$estimate_name),
        selected =  unique(demographics$estimate_name),
        options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
        multiple = TRUE
      )
    ),
    div(
      style = style,
      pickerInput(
        inputId = ns("estimate_type"),
        label = "Estimate type",
        choices = unique(demographics$estimate_type),
        selected =  unique(demographics$estimate_type),
        options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
        multiple = TRUE
      )
  )
  )
  ),
  column(6,reactableOutput(ns("table")))
  ),
#  )

#fluidRow(
  box(
    title = "Demographics Plot",
    status = "primary",
    solidHeader = TRUE,
    width = 6,
    #height = "1cm",
    collapsible = TRUE,
    collapsed = TRUE,
    maximizable = TRUE,
    # column(12,
           # tagList(
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("cdm_name"),
           #       label = "CDM name",
           #       choices = unique(data$cdm_name),
           #       selected =  unique(data$cdm_name),
           #       options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = FALSE
           #     )
           #   ),
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("group_level"),
           #       label = "Group",
           #       choices = unique(data$group_level),
           #       selected =  unique(data$group_level),
           #       options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = TRUE
           #     )
           #   ),
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("variable_level"),
           #       label = "Variable",
           #       choices = unique(data$variable_level),
           #       selected =  unique(data$variable_level),
           #       options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = TRUE
           #     )
           #   ),
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("strata_name"),
           #       label = "Strata",
           #       choices = unique(data$strata_name),
           #       selected =  unique(data$strata_name),
           #       options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = TRUE
           #     )
           #
           #   ),
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("estimate_name"),
           #       label = "Estimate name",
           #       choices = unique(data$estimate_name),
           #       selected =  unique(data$estimate_name),
           #       options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = TRUE
           #     )
           #   ),
           #   div(
           #     style = style,
           #     pickerInput(
           #       inputId = ns("estimate_type"),
           #       label = "Estimate type",
           #       choices = unique(data$estimate_type),
           #       selected =  unique(data$estimate_type),
           #       options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
           #       multiple = TRUE
           #     )
           #   )
           # )
    # ),
    column(6,plotlyOutput(ns("plot")))
  )
)




}

demographicsServer <- function(id,data) {
  #stopifnot(is.reactive(cdm_name))



  moduleServer(id, function(input,output,session) {

    filtered_table <- reactive({
      #req(input$cdm_name)

      data %>% filter(cdm_name %in% input$cdm_name,
                      group_level %in% input$group_level,
                      variable_level %in% input$variable_level,
                      strata_name %in% input$strata_name,
                      estimate_name %in% input$estimate_name,
                      estimate_type %in% input$estimate_type
                      )
    })

    demographicsPlot <- reactive({
      p <- mtcars %>% ggplot(aes(x=cyl,y=mpg,color=carb)) + geom_point()

      ggplotly(p)

    })

    output$table <- renderReactable({
      reactable(filtered_table(),filterable = T,striped = T,resizable = T, bordered = T)
      })

    output$plot <- renderPlotly({
      demographicsPlot()
    })
  })
}
