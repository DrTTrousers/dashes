#' @title 
#' Cohort menu item
#' @include 
#' ShinyModule.R
#' @description 
#' CohortMenuItem Module
#' @details 
#' Defines a Shiny module for a cohort menu item in a Shiny application
#' @export
#' @examples
#' library(DarwinShinyModules)
#' cohortMenuItem <- CohortMenuItem$new(appId = "id", data = mtcars)
#'
#' if (interactive()) {
#'   preview(cohortMenuItem)
#' }

CohortMenuItem <- R6::R6Class(
  classname = "CohortMenuItem",
  inherit = ShinyModule, # defines an R6 class names CohortMenuItem from ShinyModule 
  
  # Public
  public = list(
    
    ## Methods
    #' @description initialize CohortMenuItem
    #' @details
        #' Constructor method to initialize an instance of Cohort Menu Item.
        #' It sets private fields; .appID, .data, and creates a new Tables object stored in .cohortTable
    #' @param appId (`character(1)`) ID of the app, to use for namespacing.
    #' @param data Data to plot with, usually a `data.frame`-like object.
    #' @return `self`
    
    initialize = function(appId, data) {
      super$initialize(appId)
      private$.data <- data
      private$.cohortTable <- Table$new(appId = appId,
                                        data = data,
                                        options = list(scrollX = TRUE, dom = 't'),
                                        filter = 'top')
      
      return(invisible(self))
    },
    
    #' @description validate inputs
    #' @details
        #' Validates the inputs using the checkmate package,
        #'  to ensure appID is a character of length 1 and data is a data frame
    #' @return `self`
    
    validate = function() {
      super$validate()
      assertions <- checkmate::makeAssertCollection()
      checkmate::assertCharacter(
        .var.name = "appId",
        x = private$.appId,
        len = 1
      )
      checkmate::assertDataFrame(
        .var.name = "data",
        x = private$.data,
        add = assertions
      )
      checkmate::reportAssertions(assertions)
      return(invisible(self))
    },
    
    #' UI
    #' @details
        #' Defines the UI elements for the menu item and sub-menu items
        #' Uses menuItem() and menuSubItem() functions
    #' @param text (`character(1)`) Menu item text.
    #' @param subItemText (`character(1)`) Sub menu item text.
    #' @param tabName (`character(1)`) Title to use for the tab.
    #' @param tableTitle (`character(1)`) Title to use for the cohort table.
    #' @return `shiny.tag`
    
    UI = function(text = "Cohorts",
                  subItemText = "Cohort attrition",
                  subItemTabName = "cohort_attrition",
                  tableTitle = "Cohort attrition") {
      menuItem(
        text = text,
        tabName = "cohorts",
        menuSubItem(
          text = subItemText,
          tabName = subItemTabName
        )
      )
    },
    
    #' tabItem
    #' @details
        #' Creates a tab item for the cohort using the tableTitle
    #' @param tabName (`character(1)`) Title to use for the tab.
    #' @param tableTitle (`character(1)`) Title to use for the cohort table.
    #' @return `tabItem`
    
    tabItem = function(tabName = "cohort_attrition", tableTitle = "Cohort Attrition") {
      tabItem(
        tabName = tabName,
        private$.cohortTable$UI(tableTitle)
      )
    },
    
    #' server
    #' @details
        #' Defines server-side logic for cohort table
        #' Uses future_promise for asynchronous processing
    #' @param input (`input`)
    #' @param output (`output`)
    #' @param session (`session`)
    #' @return `NULL`
    
    server = function(input, output, session) {
      promises::future_promise(private$.cohortTable$server(input, output, session))
    }
  ),
  
  # Active
  # Defines an active binding for cohortTable to acces the private .cohortTable
  active = list(
    #' @field cohortTable (`Table`) Module.
    cohortTable = function() return(private$.cohortTable)
  ),
  
  # Private
  # Defines private fields .data and .cohortTable
  private = list(
    .data = NULL,
    .cohortTable = NULL
  )
)