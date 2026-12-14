
# ============================================================
# BANGKOK CLIMATE DASHBOARD
# STS3409 - Computational Statistics
# ============================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(readr)
library(lubridate)
library(bslib)

# -------------------------
# 1. LOAD DATA
# -------------------------

data_file <- if (file.exists("data/climate_cleaned.csv")) {
  "data/climate_cleaned.csv"
} else if (file.exists("../data/climate_cleaned.csv")) {
  "../data/climate_cleaned.csv"
} else {
  stop("Cannot find climate_cleaned.csv")
}

climate <- read_csv(data_file, show_col_types = FALSE)

climate$Date <- as.Date(climate$Date)

if (all(is.na(climate$Date))) {
  climate$Date <- dmy(climate$Date)
}

climate <- climate %>%
  mutate(
    Year = year(Date),
    Month = month(Date)
  )

if (!"Season" %in% names(climate)) {
  climate <- climate %>%
    mutate(
      Season = case_when(
        Month %in% c(5:10) ~ "Southwest Wet",
        Month %in% c(11, 12, 1, 2) ~ "Northeast Dry",
        Month %in% c(3, 4) ~ "Hot"
      )
    )
}

season_order <- c("Southwest Wet", "Northeast Dry", "Hot")

climate$Season <- factor(
  climate$Season,
  levels = season_order
)

# -------------------------
# 2. DASHBOARD DESIGN
# -------------------------

ui <- fluidPage(
  
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    primary = "#287C75",
    secondary = "#6C8F89",
    base_font = font_google("Inter")
  ),
  
  tags$head(
    tags$style(HTML("
      body {
        background-color: #F5F8F7;
      }

      .main-title {
        font-size: 30px;
        font-weight: 750;
        color: #174C48;
        margin-bottom: 5px;
      }

      .subtitle {
        color: #71817D;
        margin-bottom: 25px;
      }

      .kpi-card {
        background: white;
        padding: 22px;
        border-radius: 14px;
        box-shadow: 0 3px 12px rgba(0,0,0,0.05);
        border-left: 5px solid #287C75;
        min-height: 115px;
        margin-bottom: 15px;
      }

      .kpi-label {
        color: #71817D;
        font-size: 13px;
        font-weight: 600;
        text-transform: uppercase;
      }

      .kpi-value {
        color: #174C48;
        font-size: 27px;
        font-weight: 750;
        margin-top: 8px;
      }

      .section-heading {
        color: #174C48;
        font-weight: 700;
        margin-top: 10px;
      }

      .well {
        background: white;
        border: none;
        border-radius: 14px;
        box-shadow: 0 3px 12px rgba(0,0,0,0.04);
      }
    "))
  ),
  
  titlePanel(
    div(
      class = "main-title",
      "Bangkok Climate Explorer"
    )
  ),
  
  p(
    class = "subtitle",
    "Exploring daily temperature and specific humidity | 1960–2014"
  ),
  
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      
      h4("Dashboard Filters"),
      
      dateRangeInput(
        "date_range",
        "Select Date Range",
        start = min(climate$Date, na.rm = TRUE),
        end = max(climate$Date, na.rm = TRUE)
      ),
      
      selectInput(
        "season",
        "Select Season",
        choices = c("All Seasons", season_order),
        selected = "All Seasons"
      ),
      
      selectInput(
        "variable",
        "Select Variable",
        choices = c(
          "Temperature (°C)" = "Temp_C",
          "Specific Humidity (g/kg)" = "Humidity_g_kg"
        ),
        selected = "Temp_C"
      ),
      
      hr(),
      
      p(
        style = "font-size: 12px; color: #71817D;",
        "Data source: Bangkok Climate Daily Dataset"
      )
    ),
    
    mainPanel(
      width = 9,
      
      # KPI CARDS
      fluidRow(
        column(
          4,
          div(
            class = "kpi-card",
            div(class = "kpi-label", "Observations"),
            textOutput("total_obs", inline = TRUE)
          )
        ),
        
        column(
          4,
          div(
            class = "kpi-card",
            div(class = "kpi-label", "Mean Temperature"),
            div(class = "kpi-value",
                textOutput("mean_temp", inline = TRUE))
          )
        ),
        
        column(
          4,
          div(
            class = "kpi-card",
            div(class = "kpi-label", "Mean Humidity"),
            div(class = "kpi-value",
                textOutput("mean_humidity", inline = TRUE))
          )
        )
      ),
      
      tabsetPanel(
        
        tabPanel(
          "Time Series",
          br(),
          h4(class = "section-heading", "Climate Trend Over Time"),
          plotlyOutput("time_plot", height = "400px")
        ),
        
        tabPanel(
          "Histogram",
          br(),
          h4(class = "section-heading", "Distribution of Climate Variable"),
          plotlyOutput("hist_plot", height = "400px")
        ),
        
        tabPanel(
          "Seasonal Boxplot",
          br(),
          h4(class = "section-heading", "Seasonal Climate Comparison"),
          plotlyOutput("box_plot", height = "400px")
        ),
        
        tabPanel(
          "Summary Statistics",
          br(),
          h4(class = "section-heading", "Descriptive Statistics"),
          DTOutput("summary_table")
        )
      )
    )
  )
)

# -------------------------
# 3. SERVER
# -------------------------

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    
    data <- climate %>%
      filter(
        Date >= input$date_range[1],
        Date <= input$date_range[2]
      )
    
    if (input$season != "All Seasons") {
      data <- data %>%
        filter(Season == input$season)
    }
    
    data
  })
  
  # KPI: Total observations
  output$total_obs <- renderText({
    format(nrow(filtered_data()), big.mark = ",")
  })
  
  # KPI: Mean temperature
  output$mean_temp <- renderText({
    paste0(
      round(mean(filtered_data()$Temp_C, na.rm = TRUE), 2),
      " °C"
    )
  })
  
  # KPI: Mean humidity
  output$mean_humidity <- renderText({
    paste0(
      round(mean(filtered_data()$Humidity_g_kg, na.rm = TRUE), 2),
      " g/kg"
    )
  })
  
  # TIME SERIES
  output$time_plot <- renderPlotly({
    
    data <- filtered_data()
    
    req(nrow(data) > 0)
    
    p <- ggplot(
      data,
      aes(
        x = Date,
        y = .data[[input$variable]]
      )
    ) +
      geom_line(
        color = "#287C75",
        linewidth = 0.5,
        alpha = 0.8
      ) +
      labs(
        x = "Date",
        y = input$variable,
        title = "Daily Climate Time Series"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(
          face = "bold",
          color = "#174C48"
        )
      )
    
    ggplotly(p)
  })
  
  # HISTOGRAM
  output$hist_plot <- renderPlotly({
    
    data <- filtered_data()
    
    req(nrow(data) > 0)
    
    p <- ggplot(
      data,
      aes(x = .data[[input$variable]])
    ) +
      geom_histogram(
        bins = 30,
        fill = "#287C75",
        color = "white",
        alpha = 0.9
      ) +
      labs(
        x = input$variable,
        y = "Frequency",
        title = "Empirical Distribution"
      ) +
      theme_minimal(base_size = 13)
    
    ggplotly(p)
  })
  
  # SEASONAL BOXPLOT
  output$box_plot <- renderPlotly({
    
    data <- filtered_data()
    
    req(nrow(data) > 0)
    
    p <- ggplot(
      data,
      aes(
        x = Season,
        y = .data[[input$variable]],
        fill = Season
      )
    ) +
      geom_boxplot(alpha = 0.85) +
      scale_fill_manual(
        values = c(
          "Southwest Wet" = "#287C75",
          "Northeast Dry" = "#E6AD65",
          "Hot" = "#D77B65"
        )
      ) +
      labs(
        x = "Season",
        y = input$variable,
        title = "Climate Distribution by Season"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none"
      )
    
    ggplotly(p)
  })
  
  # SUMMARY STATISTICS
  output$summary_table <- renderDT({
    
    data <- filtered_data()
    
    summary_data <- data %>%
      summarise(
        Variable = c("Temperature (°C)", "Specific Humidity (g/kg)"),
        Mean = c(
          mean(Temp_C, na.rm = TRUE),
          mean(Humidity_g_kg, na.rm = TRUE)
        ),
        Median = c(
          median(Temp_C, na.rm = TRUE),
          median(Humidity_g_kg, na.rm = TRUE)
        ),
        Standard_Deviation = c(
          sd(Temp_C, na.rm = TRUE),
          sd(Humidity_g_kg, na.rm = TRUE)
        ),
        Minimum = c(
          min(Temp_C, na.rm = TRUE),
          min(Humidity_g_kg, na.rm = TRUE)
        ),
        Maximum = c(
          max(Temp_C, na.rm = TRUE),
          max(Humidity_g_kg, na.rm = TRUE)
        )
      )
    
    datatable(
      summary_data,
      rownames = FALSE,
      options = list(
        pageLength = 5,
        searching = FALSE,
        lengthChange = FALSE,
        dom = "tip"
      )
    ) %>%
      formatRound(
        columns = 2:6,
        digits = 2
      )
  })
}

# -------------------------
# 4. RUN APP
# -------------------------

shinyApp(ui = ui, server = server)
