library(shiny)
library(ggplot2)
library(dplyr)

# UI
ui <- fluidPage(
  tags$style(HTML("body {background-color: #ffe6f0;}")),
  
  titlePanel("Pregnancy Blood Pressure Monitoring"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("name", "Mother ID or Name"),
      dateInput("bp_date", "Select Measurement Date", value = Sys.Date()),
      numericInput("systolic", "Systolic BP", value = 120, min = 50, max = 250),
      numericInput("diastolic", "Diastolic BP", value = 80, min = 30, max = 150),
      actionButton("save", "Save Reading"),
      hr(),
      textInput("search_name", "Search Mother ID"),
      actionButton("search", "Search Readings")
    ),
    
    mainPanel(
      uiOutput("status_message"),
      tableOutput("history"),
      plotOutput("bp_plot")
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # CSV path
  csv_file <- "bp_readings.csv"
  
  # Initialize CSV if it doesn't exist
  if(!file.exists(csv_file)){
    write.csv(data.frame(Name=character(),
                         Date=as.Date(character()),
                         Systolic=numeric(),
                         Diastolic=numeric(),
                         Status=character(),
                         stringsAsFactors=FALSE),
              csv_file, row.names=FALSE)
  }
  
  # BP classification
  classify_bp <- function(sys, dia) {
    if (sys >= 160 | dia >= 110) return("Severe")
    else if (sys >= 140 | dia >= 90) return("High")
    else if (sys < 90 | dia < 60) return("Low")
    else return("Normal")
  }
  
  # Reactive status message
  status_msg <- reactiveVal("")
  
  # Reactive dataset
  bp_data <- reactiveVal({
    df <- read.csv(csv_file, stringsAsFactors = FALSE)
    if(nrow(df) > 0) df$Date <- as.Date(df$Date)
    df
  })
  
  # Save new reading
  observeEvent(input$save, {
    req(input$name)
    status <- classify_bp(input$systolic, input$diastolic)
    color <- ifelse(status == "Normal", "green", "red")
    
    new_row <- data.frame(
      Name = input$name,
      Date = input$bp_date,
      Systolic = input$systolic,
      Diastolic = input$diastolic,
      Status = status,
      stringsAsFactors = FALSE
    )
    
    updated <- rbind(bp_data(), new_row)
    bp_data(updated)
    write.csv(updated, csv_file, row.names=FALSE)
    
    status_msg(paste0("<span style='color:", color, "; font-weight:bold;'>Saved! Status: ", status, "</span>"))
  })
  
  output$status_message <- renderUI({ HTML(status_msg()) })
  
  # Filtered data reactive
  filtered_data <- eventReactive(input$search, {
    req(input$search_name)
    df <- bp_data() %>% filter(Name == input$search_name)
    if(nrow(df) == 0) return(NULL)
    df
  })
  
  # Table
  output$history <- renderTable({
    df <- filtered_data()
    if(is.null(df)) return(data.frame(Message="No readings found for this Mother ID"))
    
    # Display date as DD/MM/YYYY
    df$Date <- format(df$Date, "%d/%m/%Y")
    df
  })
  
  # Plot
  output$bp_plot <- renderPlot({
    df <- filtered_data()
    if(is.null(df)) return(NULL)
    
    # Make sure Date column is Date type
    df$Date <- as.Date(df$Date, "%d/%m/%Y")
    
    ggplot(df, aes(x = Date)) +
      geom_line(aes(y = Systolic, color = "Systolic"), size = 1.2) +
      geom_line(aes(y = Diastolic, color = "Diastolic"), size = 1.2) +
      labs(y = "Blood Pressure", color = "Legend") +
      ylim(40, 200) +
      theme_minimal()
  })
  
}

# Run app
shinyApp(ui = ui, server = server)

