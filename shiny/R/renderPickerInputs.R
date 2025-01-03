pickerInputUI <- function(id,data,picker_columns,col_choices=NULL,col_selected=NULL,col_multiple=NULL){

  ns <- NS(id)

  uiOutput(ns("pickerUI"))

}



pickerInputServer <- function(id, data, picker_columns, col_choices = NULL, col_selected = NULL, col_multiple = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$pickerUI <- renderUI({

      lapply(picker_columns, function(col){
        pickerInput(inputId = ns(col),
                    label = col,
                    choices = if_else(is.null(col_choices),unique(data[[col]]),col_choices),
                    selected = if_else(is.null(col_selected),unique(data[[col]]),col_selected),
                    options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                    multiple = if_else(is.null(col_multiple),unique(data[[col]]),col_multiple)
        )

    })
})
    })
}

