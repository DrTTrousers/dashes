# Front-end structure
# Define UI --------------------

incidenceUI <- function(id,data) {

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
                   options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = FALSE
                 )
               ),

               div(
                 style = style,
                 pickerInput(
                   inputId = ns("outcome_cohort_name"),
                   label = "Outcome cohort name",
                   choices = unique(data$outcome_cohort_name),
                   selected =  unique(data$outcome_cohort_name),
                   options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = FALSE
                 )
               ),

               div(
                 style = style,
                 pickerInput(
                   inputId = ns("cohort_obscured"),
                   label = "Cohort Obscured",
                   choices = unique(data$cohort_obscured),
                   selected =  unique(data$cohort_obscured),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),

               div(
                 style = style,
                 pickerInput(
                   inputId = ns("result_obscured"),
                   label = "Result Obscured",
                   choices = unique(data$result_obscured),
                   selected =  unique(data$result_obscured),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),

               # br(),
               # h4("Denominator population settings"),
               # br(),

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
                   inputId = ns("denominator_days_prior_observation"),
                   label = "Days prior observation",
                   choices = unique(data$denominator_days_prior_observation),
                   selected =  unique(data$denominator_days_prior_observation),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("denominator_start_date"),
                   label = "Denominator Start date",
                   choices = unique(data$denominator_start_date),
                   selected =  unique(data$denominator_start_date),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("denominator_end_date"),
                   label = "Denominator End date",
                   choices = unique(data$denominator_end_date),
                   selected =  unique(data$denominator_end_date),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               # br(),
               # h4("Analysis settings"),
               # br(),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("analysis_outcome_washout"),
                   label = "Outcome washout",
                   choices = unique(data$analysis_outcome_washout),
                   selected =  unique(data$analysis_outcome_washout),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("analysis_repeated_events"),
                   label = "Repeated events",
                   choices = unique(data$analysis_repeated_events),
                   selected =  unique(data$analysis_repeated_events),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("analysis_complete_database_intervals"),
                   label = "Complete period",
                   choices = unique(data$analysis_complete_database_intervals),
                   selected =  unique(data$analysis_complete_database_intervals),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("analysis_min_cell_count"),
                   label = "Minimum counts",
                   choices = unique(data$analysis_min_cell_count),
                   selected =  unique(data$analysis_min_cell_count),
                   options = list(`actions-box` = TRUE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = TRUE
                 )
               ),
               # br(),
               # h4("Dates"),
               div(
                 style = style,
                 pickerInput(
                   inputId = ns("analysis_interval"),
                   label = "Interval",
                   choices = unique(data$analysis_interval ),
                   selected =  unique(data$analysis_interval ),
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
               ),
               br(),
),
      tabsetPanel(
        type = "tabs",
        # Add Incidence Table panel -------------------
        tabPanel(
          "Incidence Estimates",
          icon = icon("th"),
          downloadButton(
            outputId = ns("downloadTable"),
            label = "Download current estimates (CSV)",
            icon = shiny::icon("download")
          ),
          reactableOutput(ns("table"))
        ),

        # Add Incidence Plot panel -------------------
        tabPanel(
          "Plot Incidence Estimates",
          icon = icon("chart-line"),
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
                   selected = c("cdm_name") ,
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
                   selected =  c("cdm_name"),
                   options = list(`actions-box` = FALSE, size = 10, `selected-text-format` = "count > 0"),
                   multiple = FALSE
                 )
               ),
          br(), plotSettingsUI(ns("plotSettings")),br(),
          box(
            height = "1600px",
            width = 12,
            plotlyOutput(ns("plot"),height = "1600px",width = "100%")
      ),



      )

      # bslib::layout_sidebar(
      #   fillable = TRUE,
      #   fill = TRUE,
      #   sidebar = sidebar(
      #     #br(),
      #     plotSettingsUI(ns("plotSettings_inc"))#,br(),
      #   ),
      #   plotlyOutput(ns("plot"))
      # )


    )
  )



}


# Back-end functionality
# Define Server --------------------

incidenceServer <- function(id,data) {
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
        filter(denominator_sex %in% input$denominator_sex) #%>%
        # filter(denominator_days_prior_observation %in% input$denominator_days_prior_observation) %>%
        # filter(denominator_start_date %in% input$denominator_start_date) %>%
        # filter(denominator_end_date %in% input$denominator_end_date) %>%
        # filter(analysis_outcome_washout %in% input$analysis_outcome_washout) %>%
        # filter(analysis_repeated_events %in% input$analysis_repeated_events) %>%
        # filter(analysis_complete_database_intervals %in% input$analysis_complete_database_intervals) %>%
        # filter(analysis_min_cell_count %in% input$analysis_min_cell_count) %>%
        # filter(analysis_interval %in% input$analysis_interval) %>%
        # filter(incidence_start_date %in% input$incidence_start_date) %>%
        # filter(incidence_end_date %in% input$incidence_end_date)

    })




    output$table <- renderReactable({
      summaryTable <- get_incidenceTable_data()

      #summaryTable$n_persons <- as.numeric(summaryTable$n_persons)


      summaryTable <- summaryTable |>
        # mutate(incidence_1000_pys = as.numeric(incidence_100000_pys)/100,
        #        incidence_1000_pys_95CI_lower = as.numeric(incidence_100000_pys_95CI_lower)/100,
        #        incidence_1000_pys_95CI_upper = as.numeric(incidence_100000_pys_95CI_upper)/100) |> # Convert incidence rates from 10000 PYs to 1000 PYs
        # select(-c("incidence_100000_pys","incidence_100000_pys_95CI_lower","incidence_100000_pys_95CI_upper")) |>
        # relocate(c("incidence_1000_pys","incidence_1000_pys_95CI_lower","incidence_1000_pys_95CI_upper"), .after = c("person_years")) |>
        mutate_at(vars(one_of(c("n_persons","person_days","n_events","person_years",
                                "incidence_100000_pys","incidence_100000_pys_95CI_lower","incidence_100000_pys_95CI_upper"))), function(x) as.numeric(x))

      # shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
      # reactable(summaryTable,filterable = T,striped = T,resizable = T, bordered = T)

      shiny::validate(need(nrow(summaryTable) > 0, "No results for selected inputs"))
      summaryTable %>% reactable(.,
                                 #theme = clean(),
                                 filterable = T,striped = T,resizable = T, bordered = T,
                                 defaultColDef = colDef(
                                   cell = data_bars(.,fill_color = pals::brewer.blues(10),
                                                    fill_gradient = FALSE,
                                                    text_position = "inside-base",background = "transparent")))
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
      summaryTable$incidence_100000_pys <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys))
      summaryTable$incidence_100000_pys_95CI_lower <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_lower))
      summaryTable$incidence_100000_pys_95CI_upper <- zoo::na.locf(as.numeric(summaryTable$incidence_100000_pys_95CI_upper))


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
      summaryTable <- summaryTable |> mutate(incidence_100000_pys = as.numeric(incidence_100000_pys)/100,
                                             incidence_100000_pys_95CI_lower = incidence_100000_pys_95CI_lower/100,
                                             incidence_100000_pys_95CI_upper = incidence_100000_pys_95CI_upper/100)

      class(summaryTable) <- c("IncidenceResult", "IncidencePrevalenceResult", class(summaryTable))

      p <- IncidencePrevalence:::plotEstimates(
        result = summaryTable ,
        x = input$incidenceSepInput_xAxis,
        y = "incidence_100000_pys",
        ylim = c(0, NA),
        ribbon = TRUE,#as.logical(input$incidence_estimates_ribbon),
        facet = input$incidenceSepInput_facetBy,#input$incidence_estimates_plot_facet,
        colour = input$incidenceSepInput_colourBy,
        colour_name = input$incidenceSepInput_colourBy, #IncPrev v0.8.0
        ytype = "count", #IncPrev v0.8.0
        options = list("hideConfidenceInterval" = FALSE, facetScales ="free_x")
      ) +
        ggplot2::scale_fill_hue() +
        ggplot2::scale_color_hue() +
        guides(fill = "none", color = guide_legend(override.aes = list(linetype = "solid"))) +
        themeVisOmop() +
      theme_bw() +
      theme(axis.text.y = element_text(size = plotSettingsInc$y_font_size, margin = margin(0,0,0,0)),
            axis.text.x = element_text(angle = 0, size = plotSettingsInc$x_font_size,margin = margin(0,0,0,0)),
            #aspect.ratio = 0.33,
            axis.title.x = element_text(margin = ggplot2::margin(t = 0.5, unit = "lines")),
            axis.title.y = element_text(margin = ggplot2::margin(r = 0.5,unit = "lines")),
            strip.background = element_rect(linewidth = NA,colour = NA),
            strip.text = element_text(size=12),
            panel.spacing.y = unit(plotSettingsInc$y_panel_spacing,"lines"),
            panel.border = element_rect(colour = "black"),
            panel.spacing.x = unit(plotSettingsInc$x_panel_spacing,"lines"),#unit(0,"cm"),
            plot.margin = ggplot2::margin(t=1,r = 1, b = 1, l = 1, "lines"),
            plot.title = element_text(size = plotSettingsInc$title_font_size)) +
      labs(x=formatLabel(x_var), y="Incidence 1000 pys",
           title= paste0("Incidence ",cdm_title),
           color=formatLabel(input$incidenceSepInput_colourBy), fill=NULL)


      n_legends <- summaryTable[[input$incidenceSepInput_colourBy]] |> unique() |> length()
      pp <-  filterLegends(p, n_legends)

      pp %>% plotly::layout(
        boxmode = "group",
        height = plotSettingsInc$height,width = plotSettingsInc$width) %>%
        style(hovertemplate = paste0('X: ',input$incidenceSepInput_xAxis,': %{x} <br> Y: Incidence 1000 pys: %{y}')) %>%
        config(
          displayModeBar = TRUE,
          displaylogo = FALSE,
          setBackground = 'opaque',
          modeBarButtonsToRemove = list('lasso2d','hoverClosestCartesian','hoverCompareCartesian')
        )

    })


    # Render Incidence Plot :
    output$plot <- renderPlotly({
      incidencePlot() # Reactive plot call
    })






  })
}




