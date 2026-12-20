# ==========================================
# STS3409 - BANGKOK CLIMATE DASHBOARD
# TAB 1: DATA EXPLORER
# ==========================================

library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(bslib)
library(readr)
library(lubridate)

# Import cleaned dataset

# Import cleaned dataset
data_file <- if (file.exists("data/climate_cleaned.csv")) {
  "data/climate_cleaned.csv"
} else if (file.exists("../data/climate_cleaned.csv")) {
  "../data/climate_cleaned.csv"
} else {
  stop("Cannot find climate_cleaned.csv")
}

climate <- read_csv(data_file, show_col_types = FALSE)

# Convert Date if necessary
climate <- climate %>%
  mutate(Date = as.Date(Date))


# Define user interface
ui <- fluidPage(
  
  titlePanel("Bangkok Climate Data Explorer"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      h4("Data Filters"),
      
      dateRangeInput(
        "date",
        "Select Date Range",
        start = min(climate$Date),
        end = max(climate$Date)
      ),
      
      selectInput(
        "season",
        "Select Season",
        choices = c(
          "All",
          "Hot",
          "Northeast Dry",
          "Southwest Wet"
        ),
        selected = "All"
      ),
      
      selectInput(
        "variable",
        "Select Variable",
        choices = c(
          "Temperature" = "Temp_C",
          "Specific Humidity" = "Humidity_g_kg"
        )
      )
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        tabPanel(
          "Time Series",
          plotlyOutput("time_plot")
        ),
        
        tabPanel(
          "Histogram",
          plotlyOutput("hist_plot")
        ),
        
        tabPanel(
          "Seasonal Boxplot",
          plotlyOutput("box_plot")
        ),
        
        tabPanel(
          "Summary Statistics",
          DTOutput("summary_table")
        )
        
      )
    )
  )
)

# Server logic
server <- function(input, output, session) {
  
  
  
  server <- function(input, output, session) {
    
    # 1. Reactive dataset filtering
    filtered_data <- reactive({
      
      data <- climate %>%
        filter(
          Date >= input$date[1],
          Date <= input$date[2]
        )
      
      if (input$season != "All") {
        data <- data %>%
          filter(Season == input$season)
      }
      
      data
    })
    
    
    # 2. Time Series Plot
    output$time_plot <- renderPlotly({
      
      data <- filtered_data()
      req(nrow(data) > 0)
      
      ggplot(
        data,
        aes(
          x = Date,
          y = .data[[input$variable]]
        )
      ) +
        geom_line(color = "steelblue") +
        labs(
          title = "Climate Time Series",
          x = "Date",
          y = input$variable
        ) +
        theme_minimal()
    })
    
    
    # 3. Histogram
    output$hist_plot <- renderPlotly({
      
      data <- filtered_data()
      req(nrow(data) > 0)
      
      ggplot(
        data,
        aes(x = .data[[input$variable]])
      ) +
        geom_histogram(
          bins = 30,
          fill = "steelblue",
          color = "white"
        ) +
        labs(
          title = "Empirical Distribution",
          x = input$variable,
          y = "Frequency"
        ) +
        theme_minimal()
    })
    
    
    # 4. Seasonal Boxplot
    output$box_plot <- renderPlotly({
      
      data <- filtered_data()
      req(nrow(data) > 0)
      
      ggplot(
        data,
        aes(
          x = Season,
          y = .data[[input$variable]],
          fill = Season
        )
      ) +
        geom_boxplot() +
        labs(
          title = "Climate Distribution by Season",
          x = "Season",
          y = input$variable
        ) +
        theme_minimal() +
        theme(legend.position = "none")
    })
    
    
    # 5. Summary Statistics Table
    output$summary_table <- renderDT({
      
      data <- filtered_data()
      req(nrow(data) > 0)
      
      variable_data <- data[[input$variable]]
      
      summary_result <- data.frame(
        Statistic = c(
          "Observations",
          "Mean",
          "Median",
          "Standard Deviation",
          "Minimum",
          "Maximum"
        ),
        Value = c(
          length(variable_data),
          mean(variable_data),
          median(variable_data),
          sd(variable_data),
          min(variable_data),
          max(variable_data)
        )
      )
      
      datatable(
        summary_result,
        options = list(
          dom = "t",
          pageLength = 6
        ),
        rownames = FALSE
      )
    })
    
  }
  
  
  
}

# Run application
shinyApp(ui = ui, server = server)
