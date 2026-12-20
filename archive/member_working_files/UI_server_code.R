library(shiny)
library(ggplot2)
source("mle_engine.R")

# --- 1. UI SNIPPET (Place inside tabsetPanel / navbarPage) --------------------
tab2_ui <- tabPanel(
  title = "Tab 2: MLE Engine & Inference",
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput(
        inputId  = "mle_dist",
        label    = "Select Candidate Distribution:",
        choices  = c("Gamma", "Weibull", "Log-Normal", "Normal"),
        selected = "Gamma"
      ),
      hr(),
      helpText("Positive-support distributions (Gamma, Weibull, Log-Normal) automatically filter x > 0."),
      verbatimTextOutput("mle_meta_info")
    ),
    
    mainPanel(
      width = 9,
      fluidRow(
        column(
          width = 7,
          h4("MLE Estimates, Standard Errors & 95% CIs"),
          tableOutput("mle_param_table")
        ),
        column(
          width = 5,
          h4("Goodness-of-Fit & Convergence Diagnostics"),
          tableOutput("mle_diag_table")
        )
      ),
      
      hr(),
      
      fluidRow(
        column(
          width = 6,
          h4("Observed Fisher Information Matrix I(θ̂)"),
          verbatimTextOutput("mle_fisher_out"),
          h4("Score Function Roots ∇ℓ(θ̂) ≈ 0"),
          verbatimTextOutput("mle_score_out")
        ),
        column(
          width = 6,
          h4("Profile Log-Likelihood vs. Wald 95% CI (Parameter 1)"),
          plotOutput("mle_profile_plot", height = "340px")
        )
      )
    )
  )
)

# --- 2. SERVER SNIPPET (Place inside server <- function(input, output, session))
# Assumes `filtered_var()` is a reactive numeric vector of the selected climate variable
tab2_server <- function(input, output, session, filtered_var) {
  
  mle_res <- reactive({
    req(filtered_var())
    fit_mle(x = filtered_var(), dist = input$mle_dist)
  })
  
  # Sample size & positive-value filtering summary
  output$mle_meta_info <- renderText({
    res <- mle_res()
    paste0(
      "Distribution : ", res$dist, "\n",
      "Obs. Used    : ", res$n_used, "\n",
      "<= 0 Dropped : ", res$n_removed, "\n",
      "Convergence  : ", ifelse(res$convergence == 0, "0 (Success)", res$convergence)
    )
  })
  
  # Parameter estimates, SEs, Wald 95% CI, and Profile 95% CI
  output$mle_param_table <- renderTable({
    res <- mle_res()
    p_names <- names(res$par)
    
    data.frame(
      Parameter     = p_names,
      MLE_Estimate  = round(res$par, 5),
      Std_Error     = round(res$se, 5),
      Wald_Lower    = round(res$wald_ci[, "Lower"], 5),
      Wald_Upper    = round(res$wald_ci[, "Upper"], 5),
      Profile_Lower = c(round(res$profile_ci["Lower"], 5), NA),
      Profile_Upper = c(round(res$profile_ci["Upper"], 5), NA),
      row.names     = NULL
    )
  }, digits = 5, na = "—")
  
  # Log-likelihood, AIC, BIC summary
  output$mle_diag_table <- renderTable({
    res <- mle_res()
    data.frame(
      Metric = c("Maximized Log-Likelihood", "AIC", "BIC"),
      Value  = round(c(res$loglik, res$aic, res$bic), 3)
    )
  }, digits = 3)
  
  # Observed Fisher Information Matrix
  output$mle_fisher_out <- renderPrint({
    round(mle_res()$fisher_info, 4)
  })
  
  # Score vector check (should be ~ 0)
  output$mle_score_out <- renderPrint({
    signif(mle_res()$score, 4)
  })
  
  # Profile Log-Likelihood Curve vs. Wald CI Plot
  output$mle_profile_plot <- renderPlot({
    res    <- mle_res()
    p1     <- names(res$par)[1]
    theta1 <- res$par[1]
    w_low  <- res$wald_ci[1, "Lower"]
    w_high <- res$wald_ci[1, "Upper"]
    p_low  <- res$profile_ci["Lower"]
    p_high <- res$profile_ci["Upper"]
    
    ggplot(res$profile_data, aes(x = param1, y = profile_loglik)) +
      geom_line(color = "#1f77b4", linewidth = 1.1) +
      geom_hline(
        aes(yintercept = res$profile_cut, linetype = "95% Chi-Sq Cutoff (max_ll - 1.92)"),
        color = "#d62728", linewidth = 0.8
      ) +
      geom_vline(
        aes(xintercept = p_low, color = "Profile 95% CI"),
        linetype = "dashed", linewidth = 0.9
      ) +
      geom_vline(
        aes(xintercept = p_high, color = "Profile 95% CI"),
        linetype = "dashed", linewidth = 0.9
      ) +
      geom_vline(
        aes(xintercept = w_low, color = "Wald 95% CI"),
        linetype = "dotted", linewidth = 1.0
      ) +
      geom_vline(
        aes(xintercept = w_high, color = "Wald 95% CI"),
        linetype = "dotted", linewidth = 1.0
      ) +
      geom_point(aes(x = theta1, y = res$loglik), color = "black", size = 3) +
      scale_color_manual(
        name   = "95% Intervals",
        values = c("Profile 95% CI" = "#2ca02c", "Wald 95% CI" = "#ff7f0e")
      ) +
      scale_linetype_manual(
        name   = "Threshold",
        values = c("95% Chi-Sq Cutoff (max_ll - 1.92)" = "dashed")
      ) +
      labs(
        title    = paste0(res$dist, " Profile Log-Likelihood for ", p1),
        subtitle = paste0("MLE = ", round(theta1, 4), " | Profile CI: [", round(p_low, 4), ", ", round(p_high, 4), "]"),
        x        = paste0("Parameter 1 (", p1, ")"),
        y        = "Profile Log-Likelihood"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
  })
}