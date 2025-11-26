#Nama : Raihan Akbar
#Prodi: Sistem Informasi

data_awal <- readxl::read_excel(
  path = "D:/3. Data Kuliah/Semester 4/Ananlisis dan visualisasi data/tugas 3/Tugas 3 - weather.xlsx",
  skip = 1
)
dataAkhir <- as.data.frame(data_awal)

num <- function(x) is.numeric(x) || inherits(x, "integer")
cat <- function(x) is.factor(x) || is.character(x)

#ui
interface <- fluidPage(
  titlePanel("Aplikasi Visual data Interaktif"),
  sidebarLayout(
    sidebarPanel(
      helpText(
        "Pilih jenis visualisasi dan variabel"
      ),
      selectInput(
        "plot_type",
        "jenis tampilan: ",
        choices = c(
          "scatter plot" = "scatter",
          "line plot" = "line",
          "bar plot" = "bar",
          "tabel data" = "table"
        ),
        selected = "scatter"
      ),
      uiOutput("ui_x"),
      uiOutput("ui_y"),
      uiOutput("ui_agg"),
      checkboxInput(
        "show_points",
        "tampilkan titik pada line plot (jika ada)",
        value = TRUE
      ),
      hr(),
      actionButton(
        "reset",
        "reset pilihan"
      )
    ),
    #habis hr turun 1 tingkat
    mainPanel(
      conditionalPanel(
        condition = "input.plot_type != 'table'",
        plotlyOutput("main_plot", height = "600px")
      ),
      conditionalPanel(
        condition = "input.plot_type == 'table'",
        DTOutput("data_table")
      )
    )
  )
)

#server
server <- function(input, output, session){
  
  #daftar kolom dinamis
  nomor_cols <- reactive({
    names(dataAkhir)[sapply(dataAkhir, is.numeric)]
  })
  kategori_cols <- reactive({
    names(dataAkhir)[sapply(dataAkhir, function(x) is.character(x) || is.factor(x))]
  })
  
  #ui dinamis 
  #ui x
  output$ui_x <- renderUI({
    req(input$plot_type)
    
    if (input$plot_type == "scatter") {
      tagList(
        selectInput(
          "xvar", "variable x (numerik):", 
          choices = nomor_cols(), selected = nomor_cols()[1]
        ),
        selectInput(
          "yvar", "variable y (numerik):", 
          choices = nomor_cols(), selected = nomor_cols()[2]
        )
      )
    }
    else if (input$plot_type == "line") {
      date_like <- names(dataAkhir)[sapply(dataAkhir, function(x)
        inherits(x, "Date") || inherits(x, "POSIXct") || is.numeric(x))]
      selectInput(
        "xvar", "variable x (waktu/numerik):",
        choices = date_like, selected = date_like[1]
      )
    }
    else if (input$plot_type == "bar") {
      tagList(
        selectInput(
          "xvar", "variable kategori:", 
          choices = c(kategori_cols(), nomor_cols()),
          selected = kategori_cols()[1]
        ),
        selectInput(
          "yvar", "variable y (numerik):",
          choices = nomor_cols(), selected = nomor_cols()[1]
        )
      )
    }
    else {
      selectInput(
        "xvar", "pilihan kolom filter:",
        choices = names(data), selected = names(data)[1]
      )
    }
  })
  
  #ui y
  output$ui_y <- renderUI({
    if (input$plot_type == "scatter") return(NULL)
    if (input$plot_type == "line") {
      selectInput(
        "yvar", "variable y (numerik):",
        choices = nomor_cols(), selected = nomor_cols()[1]
      )
    }
  })
  
  #ui agg
  output$ui_agg <- renderUI({
    if (input$plot_type == "bar") {
      selectInput(
        "agg_fun", "fungsi agregasi:",
        choices = c("rata-rata" = "mean", "jumlah" = "sum", "jumlah baris" = "count"),
        selected = "mean"
      )
    }
  })
  
  #fungsi reset
  observeEvent(input$reset, {
    updateSelectInput(session, "plot_type", selected = "scatter")
  })
  
  #plot autput
  output$main_plot <- renderPlotly({
    req(input$plot_type)
    d <- dataAkhir
    
    #secatter plot
    if (input$plot_type == "scatter") {
      req(input$xvar, input$yvar)
      p <- plot_ly (
        data = d,
        x = ~.data[[input$xvar]],
        y = ~.data[[input$yvar]],
        type = 'scatter',
        mode = 'markers',
        text = ~paste("baris:", rownames(d))
      ) %>%
        layout(
          xaxis = list(title = input$xvar),
          yaxis = list(title = input$yvar)
        )
      return(p)
    }
    
    #line plot
    if (input$plot_type == "line") {
      req(input$xvar, input$yvar)
      p <- plot_ly(
        d,
        x = d[[input$xvar]],
        y = d[[input$yvar]],
        type = 'scatter',
        mode = ifelse(input$show_points, "lines+marker", "lines")
      ) %>%
        layout(xaxis = list(title = input$xvar),
               yaxis = list(title = input$yvar))
      return(p)
    }
    
    #bar plot
    if (input$plot_type == "bar") {
      req(input$xvar, input$yvar, input$agg_fun)
      
      if (input$agg_fun == "count") {
        d2 <- d %>% group_by(.data[[input$xvar]]) %>%
          summarise(value = n()) %>%
          ungroup()
      }
      else if (input$agg_fun == 'sum') {
        d2 <- d %>% group_by(across(all_of(input$xvar))) %>%
          summarise(value = sum(.data[[input$yvar]], na.rm = TRUE), .groups = 'drop')
      }
      else {
        d2 <- d %>% group_by(across(all_of(input$xvar))) %>%
          summarise(value = mean(.data[[input$yvar]], na.rm = TRUE), .groups = 'drop')
      }
      
      p <- plot_ly(
        d2,
        x = d2[[input$xvar]],
        y = ~value,
        type = "bar"
      ) %>%
        layout(
          xaxis = list(title = input$xvar),
          yaxis = list(title = paste("hasil", input$agg_fun, input$yvar))
        )
      return(p)
    }
  })
  
  #table data
  output$data_table <- renderDT({
    datatable(
      dataAkhir,
      options = list(pageLength = 20, scrollX = TRUE)
    )
  })
}

shinyApp(interface, server)