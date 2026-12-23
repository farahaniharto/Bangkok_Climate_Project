# GA2 – Bangkok Climate Intelligence
# Independent Shiny application for Group Assignment 2.

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(DT)
})

app_dir <- normalizePath(getwd(), mustWork = FALSE)
repo_candidates <- unique(c(
  app_dir,
  normalizePath(file.path(app_dir, ".."), mustWork = FALSE),
  normalizePath(file.path(app_dir, "../.."), mustWork = FALSE)
))
repo_root <- repo_candidates[
  file.exists(file.path(repo_candidates, "GA2", "R", "data_preparation.R")) &
    file.exists(file.path(repo_candidates, "data", "climate_cleaned.csv"))
]
if (!length(repo_root)) {
  stop("Cannot locate repository root. Run the app from the repository root or GA2/app.")
}
repo_root <- repo_root[[1]]

source(file.path(repo_root, "GA2", "R", "data_preparation.R"))
source(file.path(repo_root, "GA2", "R", "anova_module.R"))
source(file.path(repo_root, "GA2", "R", "glm_module.R"))
source(file.path(repo_root, "GA2", "R", "outlier_module.R"))

climate <- climate_ga2
climate_choices <- c(
  "Temperature (°C)" = "Temp_C",
  "Rainfall (mm/day)" = "Rain_mm_day",
  "Wind speed (m/s)" = "Wind_ms",
  "Specific humidity (g/kg)" = "Humidity_g_kg"
)

ui <- fluidPage(
  titlePanel("Bangkok Climate Intelligence | GA2"),
  p("Advanced Statistical Inference and Anomaly Detection"),
  tabsetPanel(
    tabPanel(
      "Overview",
      h3("Dataset overview"),
      verbatimTextOutput("overview"),
      h4("Seasonal observations"),
      plotOutput("season_plot", height = 320)
    ),
    tabPanel(
      "Hypothesis Testing & ANOVA",
      sidebarLayout(
        sidebarPanel(
          selectInput("anova_var", "Climate variable", choices = climate_choices),
          selectInput("anova_group", "Grouping variable",
                      choices = c("Season" = "Season", "Decade" = "Decade"))
        ),
        mainPanel(
          h4("Group summaries"),
          tableOutput("anova_summary"),
          h4("ANOVA table"),
          tableOutput("anova_table"),
          h4("Assumption checks"),
          verbatimTextOutput("anova_checks"),
          h4("Tukey post-hoc comparisons"),
          tableOutput("tukey_table")
        )
      )
    ),
    tabPanel(
      "General Linear Models",
      sidebarLayout(
        sidebarPanel(
          selectInput("glm_response", "Response variable", choices = climate_choices),
          selectInput("glm_family", "Family",
                      choices = c("Gaussian" = "gaussian", "Gamma" = "Gamma")),
          checkboxGroupInput(
            "glm_predictors", "Predictors",
            choices = c("Season", "Decade", "Year"),
            selected = c("Season", "Year")
          ),
          helpText("Gamma requires strictly positive response values.")
        ),
        mainPanel(
          h4("Model summary"),
          verbatimTextOutput("glm_summary"),
          h4("Coefficient estimates"),
          tableOutput("glm_coefficients"),
          h4("Diagnostics"),
          plotOutput("glm_diagnostics", height = 380)
        )
      )
    ),
    tabPanel(
      "Outlier Detection",
      sidebarLayout(
        sidebarPanel(
          selectInput("outlier_var", "Climate variable", choices = climate_choices),
          selectInput("outlier_method", "Method",
                      choices = c("Z-score and IQR" = "univariate",
                                  "Mahalanobis distance" = "mahalanobis"))
        ),
        mainPanel(
          h4("Detection summary"),
          verbatimTextOutput("outlier_summary"),
          plotOutput("outlier_plot", height = 380),
          DTOutput("outlier_table")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  output$overview <- renderPrint({
    list(
      observations = nrow(climate),
      date_range = range(climate$Date, na.rm = TRUE),
      variables = names(climate),
      season_counts = table(climate$Season),
      decade_counts = table(climate$Decade)
    )
  })

  output$season_plot <- renderPlot({
    ggplot(climate, aes(x = Season, y = Temp_C, fill = Season)) +
      geom_boxplot(outlier.alpha = 0.15) +
      labs(x = NULL, y = "Daily temperature (°C)") +
      theme_minimal() +
      theme(legend.position = "none")
  })

  anova_result <- reactive({
    req(input$anova_var, input$anova_group)
    run_oneway_anova(climate, input$anova_var, input$anova_group)
  })

  output$anova_summary <- renderTable({
    as.data.frame(anova_result()$group_summary)
  }, rownames = TRUE)

  output$anova_table <- renderTable({
    as.data.frame(anova_result()$anova_table)
  }, rownames = TRUE)

  output$anova_checks <- renderPrint({
    result <- anova_result()
    list(
      shapiro_wilk_residuals = if (is.null(result$shapiro)) {
        "Not calculated: Shapiro-Wilk is only run here for 3 to 5000 residuals."
      } else result$shapiro,
      bartlett_test = result$bartlett
    )
  })

  output$tukey_table <- renderTable({
    result <- anova_result()
    if (is.null(result$tukey)) return(data.frame(Note = "Tukey post-hoc requires at least three groups."))
    as.data.frame(result$tukey[[1]])
  }, rownames = TRUE)

  glm_result <- reactive({
    req(input$glm_response, input$glm_family, input$glm_predictors)
    fit_ga2_glm(
      climate,
      response = input$glm_response,
      predictors = input$glm_predictors,
      family_name = input$glm_family
    )
  })

  output$glm_summary <- renderPrint({
    summary(glm_result()$fit)
  })

  output$glm_coefficients <- renderTable({
    as.data.frame(glm_result()$coefficients)
  }, rownames = TRUE)

  output$glm_diagnostics <- renderPlot({
    d <- ga2_glm_diagnostics(glm_result()$fit)
    ggplot(d, aes(x = fitted, y = deviance_residual)) +
      geom_point(alpha = 0.35) +
      geom_hline(yintercept = 0, linetype = 2) +
      labs(x = "Fitted values", y = "Deviance residuals") +
      theme_minimal()
  })

  outlier_result <- reactive({
    req(input$outlier_var, input$outlier_method)
    if (input$outlier_method == "univariate") {
      detect_univariate_outliers(climate[[input$outlier_var]])
    } else {
      detect_multivariate_outliers(
        climate,
        variables = c("Temp_C", "Rain_mm_day", "Wind_ms", "Humidity_g_kg")
      )
    }
  })

  output$outlier_summary <- renderPrint({
    result <- outlier_result()
    flags <- grep("^flag_", names(result), value = TRUE)
    if (length(flags)) {
      lapply(flags, function(flag) sum(result[[flag]], na.rm = TRUE))
    } else {
      sum(result$flag_mahalanobis, na.rm = TRUE)
    }
  })

  output$outlier_plot <- renderPlot({
    if (input$outlier_method == "univariate") {
      d <- outlier_result()
      ggplot(d, aes(x = seq_along(value), y = value)) +
        geom_point(aes(color = flag_iqr), alpha = 0.65) +
        labs(x = "Observation index", y = input$outlier_var,
             color = "IQR flagged") +
        theme_minimal()
    } else {
      d <- outlier_result()
      ggplot(d, aes(x = seq_along(mahalanobis_d2), y = mahalanobis_d2)) +
        geom_point(aes(color = flag_mahalanobis), alpha = 0.65) +
        geom_hline(yintercept = unique(d$cutoff), linetype = 2) +
        labs(x = "Observation index", y = "Squared Mahalanobis distance",
             color = "Flagged") +
        theme_minimal()
    }
  })

  output$outlier_table <- renderDT({
    d <- outlier_result()
    d$Date <- climate$Date
    datatable(
      d %>% filter(if_any(starts_with("flag_"), ~ .x %in% TRUE)),
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
}

shinyApp(ui, server)
