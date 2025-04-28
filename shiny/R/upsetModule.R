# Front-end structure
# Define UI --------------------

# Module based on https://github.com/dongwei1220/shiny-upsetr/tree/master
upsetModuleUI <- function(id, data) {
  ns <- NS(id)

  style <- "display: inline-block;vertical-align:top; width: 200px;"


  fluidRow(


    #Upload file -----
    column(width = 6,
    card(
      card_header("Input file"),
      full_screen = TRUE,
      fill = TRUE,
      # fileInput(
      #   inputId = 'infile',
      #   label = h5('Choose Multiple Set File'),
      #   multiple = F,
      #   accept=c('.txt', 'txt'),
      #   buttonLabel = "Browse",
      #   placeholder = "No file selected"
      # ),

      sliderInput(
        inputId = ns("nSets"),
        label = h5("Number of sets to look at"),
        min = 1,
        max = 10,
        value = 5,
        step = 1,
        round = T,
        ticks = T,
        animate = T,
        width = NULL
      ),

      radioButtons(
        inputId = ns("keepOrder"),
        label = h5("Keep order"),
        choices = c("TRUE","FALSE"),
        selected = "FALSE"
      ),

      selectInput(
        inputId = ns("orderBy"),
        label = h5("Order by:"),
        choices = c("freq","degree"),
        multiple = F,
        selected = "freq"
      ),

      selectInput(
        inputId = ns("groupBy"),
        label = h5("Group by:"),
        choices = c("degree","sets"),
        multiple = F,
        selected = "degree"
      ),

      textInput(
        inputId = ns("yLabel"),
        label = h5("Y-axis Label:"),
        value = "Genre Intersections",
        width = NULL,
        placeholder = "Please input y-axis title"
      ),

      textInput(
        inputId = ns("xLabel"),
        label = h5("X-axis Label:"),
        value = "Movies Per Genre",
        width = NULL,
        placeholder = "Please input x-axis title"
      ),

      selectInput(
        inputId = ns("sets"),
        label = h5('Selected Sets:'),
        choices = names(data),
        #selected = names(data),
        multiple = TRUE
      )
    )
    ),

    # Select parameters ----
    column(
      width = 6,
    card(
      card_header("Plot settings"),
      full_screen = TRUE,
      fill = TRUE,

      sliderInput(
        inputId = ns("size1"),
        label = h4("Point size:"),
        min = 0,
        max = 5,
        value = 3,
        step = 0.5),

      sliderInput(
        inputId = ns("size2"),
        label = h4("Line size:"),
        min = 0,
        max = 2,
        value = 1,
        step = 0.2),

      sliderInput(
        inputId = ns("size3"),
        label = h4("Font size:"),
        min = 0,
        max = 2,
        value = 1.4,
        step = 0.2),

      selectInput(
        inputId = ns("color1"),
        label = h4("Main bar color:"),
        choices = c(
          "Red" = "red","Blue" = "blue","Green" = "green",
          "Pink" = "pink","Purple" = "purple","Yellow" = "yellow",
          "Cyan" = "cyan","Maroon" = "maroon","Orange" = "orange",
          "Black" = "black","Magenta" = "magenta","Orchid" = "orchid",
          "Brown" = "brown","Grey" = "grey","Salmon"="salmon"),
        selected = "black"),

      selectInput(
        inputId = ns("color2"),
        label = h4("Sets bar color:"),
        choices = c(
          "Red" = "red","Blue" = "#4285F4","Green" = "green",
          "Pink" = "pink","Purple" = "purple","Yellow" = "yellow",
          "Cyan" = "cyan","Maroon" = "maroon","Orange" = "orange",
          "Black" = "black","Magenta" = "magenta","Orchid" = "orchid",
          "Brown" = "brown","Grey" = "grey","Salmon"="salmon"),
        selected = "#4285F4"),

      selectInput(
        inputId = ns("color3"),
        label = h4("Matrix color:"),
        choices = c(
          "Red" = "red","Blue" = "blue","Green" = "green",
          "Pink" = "pink","Purple" = "purple","Yellow" = "yellow",
          "Cyan" = "cyan","Maroon" = "maroon","Orange" = "orange",
          "Black" = "black","Magenta" = "magenta","Orchid" = "orchid",
          "Brown" = "brown","Grey" = "grey","Salmon"="salmon"),
        selected = "black"),

      selectInput(
        inputId = ns("color4"),
        label = h4("Matrix shading color:"),
        choices = c(
          "Red" = "red","Blue" = "blue","Green" = "green",
          "Pink" = "pink","Purple" = "purple","Yellow" = "yellow",
          "Cyan" = "cyan","Maroon" = "maroon","Orange" = "orange",
          "Black" = "black","Magenta" = "magenta","Orchid" = "orchid",
          "Brown" = "brown","Grey" = "grey","Salmon"="salmon"),
        selected = "grey")
    )
),
column(
  width = 12,
    plotOutput(
      outputId = ns("Plot"),
      height = 720)
    )


)



}




# Back-end functionality
# Define Server --------------------
upsetServerModule <- function(id,data) {

  moduleServer(id, function(input,output,session) {

    # setsSelected <- eventReactive(
    #   input$submitButton, {
    #     input$sets
    #   })

    setsSelected <- reactive({ input$sets })

    dataContent <- reactive({
      inFile <- input$infile

      if (is.null(inFile)){
        data <- data
        #return(NULL)
      }else{
        data <- read.table(inFile$datapath,header = T,sep = "\t",check.names = F)
      }
      data
    })


    ##### Basic plots #####
  # Plot the Basic Plot
  output$Plot <- renderPlot({
    if (is.null(input$sets)){
      p <- upset(data = data,
                 nsets = input$nSets,
                 number.angles = 30,
                 keep.order = input$keepOrder,
                 point.size = input$size1,
                 line.size = input$size2,
                 mainbar.y.label = input$yLabel,
                 sets.x.label = input$xLabel,
                 mb.ratio = c(0.6, 0.4),
                 main.bar.color = input$color1,
                 sets.bar.color = input$color2,
                 matrix.color = input$color3,
                 shade.color = input$color4,
                 text.scale = input$size3,
                 order.by = input$orderBy,
                 group.by = input$groupBy)
    }else{
      p <- upset(data = data,
                 sets = setsSelected(),
                 number.angles = 30,
                 keep.order = input$keepOrder,
                 point.size = input$size1,
                 line.size = input$size2,
                 mainbar.y.label = input$yLabel,
                 sets.x.label = input$xLabel,
                 mb.ratio = c(0.6, 0.4),
                 main.bar.color = input$color1,
                 sets.bar.color = input$color2,
                 matrix.color = input$color3,
                 shade.color = input$color4,
                 text.scale = input$size3,
                 order.by = input$orderBy,
                 group.by = input$groupBy)
    }
    p
  })

  # Download the Basic Plot
  output$download1 <- downloadHandler(
    filename = function(){
      paste0("UpSetPlot-", Sys.Date(), ".pdf")
    },
    contentType = "image/pdf",
    content = function(file){
      pdf(file, onefile = F,width = 16,height = 8)
      if (is.null(input$sets)){
        p <- upset(data = data,
                   nsets = input$nSets,
                   number.angles = 30,
                   keep.order = input$keepOrder,
                   point.size = input$size1,
                   line.size = input$size2,
                   mainbar.y.label = input$yLabel,
                   sets.x.label = input$xLabel,
                   mb.ratio = c(0.6, 0.4),
                   main.bar.color = input$color1,
                   sets.bar.color = input$color2,
                   matrix.color = input$color3,
                   shade.color = input$color4,
                   text.scale = input$size3,
                   order.by = input$orderBy,
                   group.by = input$groupBy)
      }else{
        p <- upset(data = data,
                   sets = setsSelected(),
                   number.angles = 30,
                   keep.order = input$keepOrder,
                   point.size = input$size1,
                   line.size = input$size2,
                   mainbar.y.label = input$yLabel,
                   sets.x.label = input$xLabel,
                   mb.ratio = c(0.6, 0.4),
                   main.bar.color = input$color1,
                   sets.bar.color = input$color2,
                   matrix.color = input$color3,
                   shade.color = input$color4,
                   text.scale = input$size3,
                   order.by = input$orderBy,
                   group.by = input$groupBy)
      }
      print(p)
      dev.off()
  })

  # View ad download the DateSets
  output$dataSet <- DT::renderDataTable({
    dataContent()
  },
  options = list(
    pageLength = 15,
    lengthMenu = c("10","25","50","100"),
    initComplete = I("function(settings, json) {alert('Done.');}")
  )
  )

  output$download2 <- downloadHandler(
    filename = function(){
      paste0("UpSetDataSet-", Sys.Date(), ".csv")
    },
    content = function(file){
      write.csv(dataContent(), file, row.names = FALSE)
    }
  )


  ##### Basic plots #####
  # Plot the Basic Plot
  output$Plot <- renderPlot({
    if (is.null(input$sets)){
      p <- upset(data = data,
                 nsets = input$nSets,
                 number.angles = 30,
                 keep.order = input$keepOrder,
                 point.size = input$size1,
                 line.size = input$size2,
                 mainbar.y.label = input$yLabel,
                 sets.x.label = input$xLabel,
                 mb.ratio = c(0.6, 0.4),
                 main.bar.color = input$color1,
                 sets.bar.color = input$color2,
                 matrix.color = input$color3,
                 shade.color = input$color4,
                 text.scale = input$size3,
                 order.by = input$orderBy,
                 group.by = input$groupBy)
    }else{
      p <- upset(data = data,
                 sets = setsSelected(),
                 number.angles = 30,
                 keep.order = input$keepOrder,
                 point.size = input$size1,
                 line.size = input$size2,
                 mainbar.y.label = input$yLabel,
                 sets.x.label = input$xLabel,
                 mb.ratio = c(0.6, 0.4),
                 main.bar.color = input$color1,
                 sets.bar.color = input$color2,
                 matrix.color = input$color3,
                 shade.color = input$color4,
                 text.scale = input$size3,
                 order.by = input$orderBy,
                 group.by = input$groupBy)
    }
    p
  })

  # Download the Basic Plot
  output$download1 <- downloadHandler(
    filename = function(){
      paste0("UpSetPlot-", Sys.Date(), ".pdf")
    },
    contentType = "image/pdf",
    content = function(file){
      pdf(file, onefile = F,width = 16,height = 8)
      if (is.null(input$sets)){
        p <- upset(data = data,
                   nsets = input$nSets,
                   number.angles = 30,
                   keep.order = input$keepOrder,
                   point.size = input$size1,
                   line.size = input$size2,
                   mainbar.y.label = input$yLabel,
                   sets.x.label = input$xLabel,
                   mb.ratio = c(0.6, 0.4),
                   main.bar.color = input$color1,
                   sets.bar.color = input$color2,
                   matrix.color = input$color3,
                   shade.color = input$color4,
                   text.scale = input$size3,
                   order.by = input$orderBy,
                   group.by = input$groupBy)
      }else{
        p <- upset(data = data,
                   sets = setsSelected(),
                   number.angles = 30,
                   keep.order = input$keepOrder,
                   point.size = input$size1,
                   line.size = input$size2,
                   mainbar.y.label = input$yLabel,
                   sets.x.label = input$xLabel,
                   mb.ratio = c(0.6, 0.4),
                   main.bar.color = input$color1,
                   sets.bar.color = input$color2,
                   matrix.color = input$color3,
                   shade.color = input$color4,
                   text.scale = input$size3,
                   order.by = input$orderBy,
                   group.by = input$groupBy)
      }
      print(p)
      dev.off()
    })

  # View ad download the DateSets
  output$dataSet <- DT::renderDataTable({
    dataContent()
  },
  options = list(
    pageLength = 15,
    lengthMenu = c("10","25","50","100"),
    initComplete = I("function(settings, json) {alert('Done.');}")
  )
  )

  output$download2 <- downloadHandler(
    filename = function(){
      paste0("UpSetDataSet-", Sys.Date(), ".csv")
    },
    content = function(file){
      write.csv(dataContent(), file, row.names = FALSE)
    }
  )



  })
}



