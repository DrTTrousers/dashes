# Front-end structure
# Define UI --------------------

incidenceModuleUI <- function(id,data) {

  ns <- NS(id)


  style <- "display: inline-block;vertical-align:top; width: 200px;"
  fluidRow(
  #layout_columns(
    fill = TRUE,
    fillable = TRUE,
     tagList(
      div(
        style = style,
        pickerInput(
          inputId = ns("cdm_name"),
          label = "CDM name",
          choices = unique(data$cdm_name),
          selected =  unique(data$cdm_name),
          options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
          multiple = FALSE
        )
      ),

      div(
        style = style,
        pickerInput(
          inputId = ns("outcome_cohort_name"),
          label = "Cohort name",
          choices = unique(data$outcome_cohort_name),
          selected =  unique(data$outcome_cohort_name),
          options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
          multiple = FALSE
        )
      ),

      div(
        style = style,
        pickerInput(
          inputId = ns("denominator_age_group"),
          label = "Age Group",
          choices = unique(data$denominator_age_group),
          selected =  unique(data$denominator_age_group),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("denominator_sex"),
          label = "Sex",
          choices = unique(data$denominator_sex),
          selected =  unique(data$denominator_sex),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("incidence_start_date"),
          label = "Incidence Start Date",
          choices = unique(data$incidence_start_date),
          selected =  unique(data$incidence_start_date),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      ),
      div(
        style = style,
        pickerInput(
          inputId = ns("incidence_end_date"),
          label = "Incidence End Date",
          choices = unique(data$incidence_end_date),
          selected =  unique(data$incidence_end_date),
          options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
          multiple = TRUE
        )
      )
      ),
      br(),
    #),

    #   # Add Incidence Table panel -------------------
    tabsetPanel(
      type = "tabs",
      tabPanel(
        "Incidence Estimates",
        icon = icon("th"),
        downloadButton(
          outputId = ns("downloadTable"),
          label = "Download current estimates (CSV)",
          icon = shiny::icon("download")
        ),
        card(
          full_screen = TRUE,
          fill = TRUE,
          card_header("Incidence Estimates Table"),
        reactableOutput(ns("table"))
        )
       ),

      # Add Incidence Plot panel -------------------
      tabPanel(
        "Plot Incidence Estimates",
        icon = icon("chart-line"),
    tagList(
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = ns("incidenceSepInput_xAxis"),
            label = "x-axis",
            choices = grep("incidence_100000_pys",colnames(data), value = T,invert = T),
            selected =  c("incidence_start_date"),
            options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
            multiple = FALSE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = ns("incidenceSepInput_facetBy"),
            label = "Facet by",
            choices = grep("incidence_100000_pys",colnames(data), value = T,invert = T),
            selected = c("denominator_sex","denominator_age_group") ,
            options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
            multiple = TRUE
          )
        ),
        div(
          style = "display: inline-block;vertical-align:top; width: 200px;",
          pickerInput(
            inputId = ns("incidenceSepInput_colourBy"),
            label = "Colour by",
            choices = grep("incidence_100000_pys",colnames(data), value = T,invert = T),
            selected =  c("denominator_sex"),
            options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
            multiple = FALSE
          )
        )
        ),
        #br(), plotSettingsUI(ns("plotSettings")),br(),
        # card(
        #   full_screen = TRUE,
        #   fill = TRUE,
        # card_header("Incidence Estimates Plot"),
          #plotlyOutput(ns("plot"))
          girafeOutput(ns("plot"), width = "75%", height = "50%")
        # )


    )
    ))



}


# Back-end functionality
# Define Server --------------------

incidenceServerModule <- function(id,data) {
  #stopifnot(is.reactive(cdm_name))



  moduleServer(id, function(input,output,session) {



    # Data rendering for Incidence All Products -------------------------------

    get_incidenceTable_data <- reactive({
      data %>% filter(!is.na(incidence_100000_pys)) |> #
        filter(cdm_name %in% input$cdm_name) %>%
        filter(outcome_cohort_name %in% input$outcome_cohort_name) %>%
        # filter(cohort_obscured %in% input$cohort_obscured) %>%
        # filter(result_obscured %in% input$result_obscured) %>%
        filter(denominator_age_group %in% input$denominator_age_group) %>%
        filter(denominator_sex %in% input$denominator_sex) %>%
      # filter(denominator_days_prior_observation %in% input$denominator_days_prior_observation) %>%
      # filter(denominator_start_date %in% input$denominator_start_date) %>%
      # filter(denominator_end_date %in% input$denominator_end_date) %>%
      # filter(analysis_outcome_washout %in% input$analysis_outcome_washout) %>%
      # filter(analysis_repeated_events %in% input$analysis_repeated_events) %>%
      # filter(analysis_complete_database_intervals %in% input$analysis_complete_database_intervals) %>%
      # filter(analysis_min_cell_count %in% input$analysis_min_cell_count) %>%
      # filter(analysis_interval %in% input$analysis_interval) %>%
       filter(incidence_start_date %in% input$incidence_start_date) %>%
       filter(incidence_end_date %in% input$incidence_end_date) %>%
        mutate(incidence_1000_pys = as.numeric(incidence_100000_pys)/100,
               incidence_1000_pys_95CI_lower = as.numeric(incidence_100000_pys_95CI_lower)/100,
               incidence_1000_pys_95CI_upper = as.numeric(incidence_100000_pys_95CI_upper)/100) %>%
        select(cdm_name,outcome_cohort_name,denominator_age_group,denominator_sex,n_persons,
               n_events,person_years,incidence_1000_pys,incidence_1000_pys_95CI_lower,incidence_1000_pys_95CI_upper, incidence_start_date,incidence_end_date)

    })




    output$table <- renderReactable({
      summaryTable <- get_incidenceTable_data()

      #summaryTable$n_persons <- as.numeric(summaryTable$n_persons)


      summaryTable <- summaryTable |>
        mutate_at(vars(one_of(c("n_persons","n_events","person_years",
                                "incidence_1000_pys","incidence_1000_pys_95CI_lower","incidence_1000_pys_95CI_upper"))), function(x) as.numeric(x))

      summaryTable <- summaryTable %>% mutate(across(c(n_persons,n_events,person_years,incidence_1000_pys), ~ scales::comma(.x,big.mark = ",",accuracy = 0.0001)))

      summaryTable <- summaryTable %>% dplyr::select("Database" = cdm_name, "Cohort name"=outcome_cohort_name,"Age group"=denominator_age_group,
                                                     "Sex"=denominator_sex, "N persons"=n_persons,"N events"=n_events,"Person years"=person_years,
                                                     "Incidence 1000 pys"=incidence_1000_pys,"Start date"=incidence_start_date, "End date"=incidence_end_date)



      # select(cdm_name,outcome_cohort_name,denominator_age_group,denominator_sex,n_persons,
      #        n_events,person_years,incidence_1000_pys,incidence_1000_pys_95CI_lower,incidence_1000_pys_95CI_upper)

      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
      summaryTable %>% reactable(.,
                                 #theme = clean(),
                                 filterable = T,striped = T,resizable = T, bordered = T,
                                 # defaultColDef = colDef(
                                 #   cell = data_bars(.,fill_color = pals::brewer.blues(10),
                                 #                    fill_gradient = FALSE,
                                 #                    text_position = "inside-base",background = "transparent"))
                                 )
    })



    # Download filtered incidence table
    output$downloadTable <-  downloadHandler(
      filename = function() {
        paste("incidence_estimates_", Sys.Date(), ".csv", sep="")
      },
      content = function(file) {
        write.csv(get_incidenceTable_data(), file, row.names = FALSE)
      }
    )



    filterLegends <- function(p,n_legends){
      # ggplotly bug, redundant legends, selecting all traces which have a lengend and removing the redundant ones:
      pp <- ggplotly(p,tooltip = c("x","y"))

      n_traces <- seq_along(pp$x$data)

      traces_with_fill <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ !is.null(pp$x$data[[i]]$fillcolor) }))]
      traces_with_markers <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$mode })) %in% "markers"]
      traces_with_legend <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name != "" }))]

      traces_with_color <- n_traces[unlist(sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$line$color != "transparent"}))]

      all_legends <- sapply(1:length(pp$x$data), function(i){ pp$x$data[[i]]$name })
      legends <- unique(all_legends)

      traces_to_keep <- union(traces_with_legend,traces_with_color) #union(traces_with_legend,traces_with_fill) #traces_with_legend #setdiff(intersect(traces_with_legend,traces_with_color),traces_with_fill)

      match_legends <- match(legends,all_legends[traces_to_keep])
      match_legends <- match_legends[!is.na(match_legends)]

      traces_to_keep <- sort(traces_to_keep[match_legends])

      traces_to_keep <- traces_to_keep[1:n_legends]

      # Replace to TRUE the traces_to_keep:
      for (i in seq_along(pp$x$data)) {
        # message("current showlegend": pp$x$data[[i]]$showlegend)
        pp$x$data[[i]]$showlegend <- i %in% traces_to_keep
      }


      return(pp)
    }


    # Create plot
    plotSettingsInc <- plotSettingsServer("plotSettings")

    incidencePlot <- reactive({
      summaryTable <- get_incidenceTable_data()
      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))

      # Replace NA values using the Last Observation Carried Forward function from the zoo package:
      summaryTable$incidence_1000_pys <- zoo::na.locf(as.numeric(summaryTable$incidence_1000_pys))
      summaryTable$incidence_1000_pys_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$incidence_1000_pys_95CI_lower))
      summaryTable$incidence_1000_pys_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$incidence_1000_pys_95CI_upper))


      #
      x_var <- input$incidenceSepInput_xAxis


      if(x_var =="incidence_start_date"){
        summaryTable[[input$incidenceSepInput_xAxis]] <- as.Date(summaryTable[[input$incidenceSepInput_xAxis]])
      }

      summaryTable[[input$incidenceSepInput_xAxis]] <- as.Date(summaryTable[[input$incidenceSepInput_xAxis]])

      x_min <- min(summaryTable[[input$incidenceSepInput_xAxis]])
      x_max <- max(summaryTable[[input$incidenceSepInput_xAxis]])

      cdm_title <- paste0(unique(summaryTable$cdm_name),collapse = ", ")

      #
      # if(length(input$incidenceSepInput_facetBy) == 1) {
      #   facet_var <- as.formula(paste("~",input$incidenceSepInput_facetBy))
      # } else{
      #   facet_var <- as.formula(paste("~",paste(input$incidenceSepInput_facetBy,collapse = "+")))
      # }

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

      #---------------------------------------------------------------------------------------
      # summaryTable <- summaryTable |> mutate(incidence_100000_pys = as.numeric(incidence_100000_pys)/100,
      #                                        incidence_100000_pys_95CI_lower = incidence_100000_pys_95CI_lower/100,
      #                                        incidence_100000_pys_95CI_upper = incidence_100000_pys_95CI_upper/100)

      # class(summaryTable) <- c("IncidenceResult", "IncidencePrevalenceResult", class(summaryTable))
      #
      # p <- IncidencePrevalence:::plotEstimates(
      #   result = summaryTable ,
      #   x = input$incidenceSepInput_xAxis,
      #   y = "incidence_1000_pys",
      #   ylim = c(0, NA),
      #   ribbon = TRUE,#as.logical(input$incidence_estimates_ribbon),
      #   facet = input$incidenceSepInput_facetBy,#input$incidence_estimates_plot_facet,
      #   colour = input$incidenceSepInput_colourBy,
      #   #colour_name = input$incidenceSepInput_colourBy, #IncPrev v0.8.0
      #   #ytype = "count", #IncPrev v0.8.0
      #   options = list("hideConfidenceInterval" = FALSE, facetScales ="free_x",facetNcols=length(input$incidenceSepInput_facetBy))
      # ) +
      #   ggplot2::scale_fill_hue() +
      #   ggplot2::scale_color_hue() +
      #   guides(fill = "none", color = guide_legend(override.aes = list(linetype = "solid"))) +
      #   themeVisOmop() +
      #   theme_bw() +
      #   theme(axis.text.y = element_text(size = plotSettingsInc$y_font_size, margin = margin(0,0,0,0)),
      #         axis.text.x = element_text(angle = 0, size = plotSettingsInc$x_font_size,margin = margin(0,0,0,0)),
      #         #aspect.ratio = 0.33,
      #         axis.title.x = element_text(margin = ggplot2::margin(t = 0.5, unit = "lines")),
      #         axis.title.y = element_text(margin = ggplot2::margin(r = 0.5,unit = "lines")),
      #         strip.background = element_rect(linewidth = NA,colour = NA),
      #         strip.text = element_text(size=12),
      #         panel.spacing.y = unit(plotSettingsInc$y_panel_spacing,"lines"),
      #         panel.border = element_rect(colour = "black"),
      #         panel.spacing.x = unit(plotSettingsInc$x_panel_spacing,"lines"),#unit(0,"cm"),
      #         plot.margin = ggplot2::margin(t=1,r = 1, b = 1, l = 1, "lines"),
      #         plot.title = element_text(size = plotSettingsInc$title_font_size)) +
      #   labs(x=formatLabel(x_var), y="Incidence 1000 pys",
      #        title= paste0("Incidence ",cdm_title),
      #        color=formatLabel(input$incidenceSepInput_colourBy), fill=NULL)
      #
      #
      # n_legends <- summaryTable[[input$incidenceSepInput_colourBy]] |> unique() |> length()
      # pp <-  filterLegends(p, n_legends)
      #
      # pp %>% plotly::layout(
      #   boxmode = "group",
      #   height = plotSettingsInc$height,width = plotSettingsInc$width) %>%
      #   style(hovertemplate = paste0('X: ',input$incidenceSepInput_xAxis,': %{x} <br> Y: Incidence 1000 pys: %{y}')) %>%
      #   config(
      #     displayModeBar = TRUE,
      #     displaylogo = FALSE,
      #     setBackground = 'opaque',
      #     modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
      #   )


      #--------------

      ymin <- summaryTable$incidence_1000_pys_95CI_lower
      ymax <- summaryTable$incidence_1000_pys_95CI_lower

      if(length(input$incidenceSepInput_facetBy) == 1) {
        facet_var <- as.formula(paste("~",input$incidenceSepInput_facetBy))
      } else{
        facet_var <- as.formula(paste("~",paste(input$incidenceSepInput_facetBy,collapse = "+")))
      }

      p <- ggplot(data = summaryTable, aes(x = !!rlang::sym(x_var), y = incidence_1000_pys,
                                           group = !!rlang::sym(input$incidenceSepInput_colourBy),
                                           colour = !!rlang::sym(input$incidenceSepInput_colourBy))) +
        geom_line_interactive(aes(tooltip = paste0("Start Date: ", !!rlang::sym(x_var), "\n", "Incidence: ", scales::comma(incidence_1000_pys,accuracy = 0.0001)), data_id = incidence_1000_pys)) +
        geom_point_interactive(aes(tooltip = paste0("Start Date: ", !!rlang::sym(x_var), "\n", "Incidence: ", scales::comma(incidence_1000_pys,accuracy = 0.0001)), data_id = incidence_1000_pys)) +

        geom_ribbon_interactive(aes(ymin = ymin, ymax = ymax, fill = !!rlang::sym(input$incidenceSepInput_colourBy)), alpha = 0.3, show.legend = FALSE) +
        geom_errorbar(aes(ymin = incidence_1000_pys_95CI_lower, ymax = incidence_1000_pys_95CI_lower), width = 0) +
        facet_wrap_interactive(facet_var, labeller = labeller_interactive()) +
        theme_minimal() +
        labs(x=formatLabel(x_var), y="Incidence 1000 pys",
                     title= paste0("Incidence ",cdm_title),
                     color=formatLabel(input$incidenceSepInput_colourBy), fill=NULL)

      pp <- girafe(ggobj = p)

      # pp <- girafe_options(
      #   pp,
      #   opts_hover(css = "fill:cyan;stroke:black;cursor:pointer;")
      # )

      pp

      pp

    })


    # Render Incidence Plot :
    # output$plot <- renderPlotly({
    #   incidencePlot() # Reactive plot call
    # })

    output$plot <- renderGirafe({
      incidencePlot() # Reactive plot call
    })






  })
}







# Test module -------------------------------------------------------

 thematic::thematic_shiny() # Change plot theme to match general "dark" or "light" theme
#
#
# mytheme <- create_theme(
#   bs4dash_vars(
#     sidebar_light_bg = "#DDDDDD",  # Light gray sidebarnavbar_height = "70px",  # Adjust the height
#     navbar_light_color = "#bec5cb",
#     navbar_light_active_color = "#FFF",
#     navbar_light_hover_color = "#FFF"
#   ),
#   bs4dash_yiq(
#     contrasted_threshold = 10,
#     text_dark = "#000000",
#     text_light = "#000000"
#   ),
#   bs4dash_layout(
#     main_bg = "#FFFFFF"  # White background for the main content
#   ),
#   bs4dash_sidebar_light(
#     bg = "#DDDDDD",  # Light gray sidebar
#     color = "#000000",  # Black text
#     hover_color = "#000000",  # Black text on hover
#     active_color = "#000000",
#     header_color = "#FFFFFF" # Black text when active
#   ),
#   bs4dash_status(
#     primary = "#DDDDDD",#"#003399",  # EU Blue
#     info = "#FFD700",     # EU Yellow
#     success = "#28a745",
#     warning = "#ffc107",
#     danger = "#dc3545"
#   ),
#   bs4dash_color(
#     blue = "#003399",  # EU Blue
#     yellow = "#FFD700"  # EU Yellow
#   )#,output_file = "shiny/www/custom_theme.css"
# )

# Server ------------------------------------------------------------------
#
# ui <- dashboardPage(
#   title = "Dashboard",
#   dashboardHeader(
#     title = bs4Dash::bs4DashBrand(
#       title = "Study Results 00-00-00",
#       color = "primary",
#       href = "https://github.com/darwin-eu-studies",
#       image = "shiny/www/darwin-eu-logo.png"
#     ),
#     status = "primary",
#     border = FALSE
#
#   ),
#   fullscreen = TRUE,
#   controlbar = dashboardControlbar(collapsed = TRUE, div(class ="p-3", skinSelector())),
#   dashboardSidebar(
#     collapsed = FALSE,
#     width = 600,
#     sidebarMenu(
#       menuItem(
#       icon = icon("user"),
#       text = "Characteristics",
#       tabName = "characteristics",
#       menuSubItem(text = "Incidence",
#                   tabName = "incidence_results")
#       )
#     )
#   ),
#   dashboardBody(
#
#     use_theme(mytheme), # Use custom theme
#     tags$head(
#       tags$style(HTML("
#         .main-header {
#             height: 70px; /* Adjust the height as needed */
#         }
#         .main-header .navbar {
#             min-height: 50px; /* Ensure the navbar matches the header height */
#         }
#
#       "))
#     ),
#     tabItem(
#       tabName = "incidence_results",
#       width =6,
#       h2("Indicence"),
#       incidenceUI("incidenceModule", data = incidence)
#     )
#
#
#
#   )
# )
#
# server <- function(input,output,session) {
#
#   incidenceServer("incidenceModule",data = incidence)
#
# }
#
# shinyApp(ui,server)
#


