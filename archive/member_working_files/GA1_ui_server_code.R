library(shiny)
library(ggplot2)
library(plotly)

# --- 1. MLE & DIAGNOSTICS ENGINE ---------------------------------------------
fit_dist_mle <- function(x, dist = c("Gamma", "Weibull", "Log-Normal", "Normal")) {
  dist <- match.arg(dist)
  x <- na.omit(as.numeric(x))
  if (dist != "Normal") {
    x <- x[x > 0]
  }
  n <- length(x)
  if (n < 3) {
    stop("At least 3 valid observations are required to fit parameters.")
  }
  
  m <- mean(x)
  v <- stats::var(x)
  if (!is.finite(v) || v <= 0) {
    v <- 1e-4
  }
  
  if (dist == "Gamma") {
    p_names <- c("shape", "rate")
    init <- c(max(m^2 / v, 0.1), max(m / v, 1e-3))
    nll <- function(par) {
      if (any(!is.finite(par)) || par[1] <= 0 || par[2] <= 0) return(1e12)
      val <- -sum(stats::dgamma(x, shape = par[1], rate = par[2], log = TRUE))
      if (!is.finite(val)) 1e12 else val
    }
  } else if (dist == "Weibull") {
    p_names <- c("shape", "scale")
    init <- c(1.5, max(m, 1e-3))
    nll <- function(par) {
      if (any(!is.finite(par)) || par[1] <= 0 || par[2] <= 0) return(1e12)
      val <- -sum(stats::dweibull(x, shape = par[1], scale = par[2], log = TRUE))
      if (!is.finite(val)) 1e12 else val
    }
  } else if (dist == "Log-Normal") {
    lx <- log(x)
    p_names <- c("meanlog", "sdlog")
    init <- c(mean(lx), max(stats::sd(lx), 1e-3))
    nll <- function(par) {
      if (any(!is.finite(par)) || par[2] <= 0) return(1e12)
      val <- -sum(stats::dlnorm(x, meanlog = par[1], sdlog = par[2], log = TRUE))
      if (!is.finite(val)) 1e12 else val
    }
  } else {
    p_names <- c("mu", "sigma")
    init <- c(m, max(sqrt(v), 1e-3))
    nll <- function(par) {
      if (any(!is.finite(par)) || par[2] <= 0) return(1e12)
      val <- -sum(stats::dnorm(x, mean = par[1], sd = par[2], log = TRUE))
      if (!is.finite(val)) 1e12 else val
    }
  }
  
  opt <- stats::optim(
    par = init,
    fn = nll,
    method = "BFGS",
    hessian = TRUE,
    control = list(maxit = 1000)
  )
  
  par_hat <- stats::setNames(opt$par, p_names)
  max_ll <- -opt$value
  
  se_hat <- rep(NA_real_, 2)
  inv_h <- tryCatch(solve(opt$hessian), error = function(e) NULL)
  if (!is.null(inv_h)) {
    diag_v <- diag(inv_h)
    se_hat <- ifelse(is.finite(diag_v) & diag_v > 0, sqrt(diag_v), NA_real_)
  }
  se_hat <- stats::setNames(se_hat, p_names)
  
  list(
    dist   = dist,
    n      = n,
    par    = par_hat,
    se     = se_hat,
    loglik = max_ll,
    aic    = 2 * length(par_hat) - 2 * max_ll,
    bic    = length(par_hat) * log(n) - 2 * max_ll
  )
}

compute_loglik_surface <- function(x, dist = c("Gamma", "Weibull", "Log-Normal", "Normal"),
                                   par1_grid, par2_grid) {
  dist <- match.arg(dist)
  x <- na.omit(as.numeric(x))
  if (dist != "Normal") {
    x <- x[x > 0]
  }
  
  ll_fn <- switch(
    dist,
    "Gamma" = function(p1, p2) {
      if (is.na(p1) || is.na(p2) || p1 <= 0 || p2 <= 0) return(NA_real_)
      sum(stats::dgamma(x, shape = p1, rate = p2, log = TRUE))
    },
    "Weibull" = function(p1, p2) {
      if (is.na(p1) || is.na(p2) || p1 <= 0 || p2 <= 0) return(NA_real_)
      sum(stats::dweibull(x, shape = p1, scale = p2, log = TRUE))
    },
    "Log-Normal" = function(p1, p2) {
      if (is.na(p1) || is.na(p2) || p2 <= 0) return(NA_real_)
      sum(stats::dlnorm(x, meanlog = p1, sdlog = p2, log = TRUE))
    },
    "Normal" = function(p1, p2) {
      if (is.na(p1) || is.na(p2) || p2 <= 0) return(NA_real_)
      sum(stats::dnorm(x, mean = p1, sd = p2, log = TRUE))
    }
  )
  
  grid_df <- expand.grid(
    param1 = par1_grid,
    param2 = par2_grid,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  grid_df$loglik <- mapply(ll_fn, grid_df$param1, grid_df$param2)
  grid_df$nll <- -grid_df$loglik
  grid_df
}

eval_fitted_density <- function(q, dist, par) {
  switch(
    dist,
    "Gamma"      = stats::dgamma(q, shape = par[1], rate = par[2]),
    "Weibull"    = stats::dweibull(q, shape = par[1], scale = par[2]),
    "Log-Normal" = stats::dlnorm(q, meanlog = par[1], sdlog = par[2]),
    "Normal"     = stats::dnorm(q, mean = par[1], sd = par[2])
  )
}

eval_fitted_cdf <- function(q, dist, par) {
  switch(
    dist,
    "Gamma"      = stats::pgamma(q, shape = par[1], rate = par[2]),
    "Weibull"    = stats::pweibull(q, shape = par[1], scale = par[2]),
    "Log-Normal" = stats::plnorm(q, meanlog = par[1], sdlog = par[2]),
    "Normal"     = stats::pnorm(q, mean = par[1], sd = par[2])
  )
}

eval_fitted_quantile <- function(p, dist, par) {
  switch(
    dist,
    "Gamma"      = stats::qgamma(p, shape = par[1], rate = par[2]),
    "Weibull"    = stats::qweibull(p, shape = par[1], scale = par[2]),
    "Log-Normal" = stats::qlnorm(p, meanlog = par[1], sdlog = par[2]),
    "Normal"     = stats::qnorm(p, mean = par[1], sd = par[2])
  )
}

build_seasonal_ic_table <- function(df, value_col = "Wind_ms", season_col = "Season",
                                    criterion = c("AIC", "BIC")) {
  criterion <- match.arg(criterion)
  dists <- c("Gamma", "Weibull", "Log-Normal", "Normal")
  
  if (is.null(df) || !(season_col %in% names(df)) || !(value_col %in% names(df))) {
    return(data.frame(
      Message = "No seasonal data frame supplied yet; showing placeholder notice.",
      stringsAsFactors = FALSE
    ))
  }
  
  seasons <- unique(na.omit(as.character(df[[season_col]])))
  rows <- list()
  
  for (s in seasons) {
    sub_x <- na.omit(df[[value_col]][as.character(df[[season_col]]) == s])
    if (length(sub_x) < 5) next
    
    scores <- sapply(dists, function(d) {
      fit_obj <- tryCatch(fit_dist_mle(sub_x, dist = d), error = function(e) NULL)
      if (is.null(fit_obj)) return(NA_real_)
      if (criterion == "AIC") fit_obj$aic else fit_obj$bic
    })
    
    best_idx <- if (all(is.na(scores))) integer(0) else which.min(scores)
    rows[[length(rows) + 1]] <- data.frame(
      Season     = s,
      Gamma      = round(scores["Gamma"], 2),
      Weibull    = round(scores["Weibull"], 2),
      Log_Normal = round(scores["Log-Normal"], 2),
      Normal     = round(scores["Normal"], 2),
      Best_Model = if (length(best_idx) > 0) dists[best_idx] else NA_character_,
      stringsAsFactors = FALSE
    )
  }
  
  if (length(rows) == 0) {
    return(data.frame(Message = "Not enough observations per season.", stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# --- 2. UI (TAB 3 & TAB 4) ---------------------------------------------------
app_ui <- navbarPage(
  title = "Likelihood Surfaces & Diagnostics",
  tabPanel(
    title = "Tab 3: Likelihood Surfaces",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          inputId  = "t3_dist",
          label    = "Candidate Distribution:",
          choices  = c("Gamma", "Weibull", "Log-Normal", "Normal"),
          selected = "Weibull"
        ),
        sliderInput(
          inputId = "t3_span_se",
          label   = "Grid Half-Width (in SE units):",
          min     = 1.5,
          max     = 6.0,
          value   = 3.0,
          step    = 0.5
        ),
        sliderInput(
          inputId = "t3_grid_n",
          label   = "Grid Resolution (per axis):",
          min     = 25,
          max     = 70,
          value   = 40,
          step    = 5
        ),
        radioButtons(
          inputId  = "t3_surface_type",
          label    = "3D Surface Metric:",
          choices  = c("Log-Likelihood l(theta)" = "loglik", "Neg. Log-Likelihood -l(theta)" = "nll"),
          selected = "loglik"
        )
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(
            width = 6,
            h4("2D Filled Contour Plot Around MLE"),
            plotOutput("t3_contour_plot", height = "420px")
          ),
          column(
            width = 6,
            h4("Interactive 3D Likelihood Surface"),
            plotlyOutput("t3_3d_surface", height = "420px")
          )
        )
      )
    )
  ),
  tabPanel(
    title = "Tab 4: Diagnostics & GoF",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          inputId  = "t4_dist",
          label    = "Diagnostic Distribution:",
          choices  = c("Gamma", "Weibull", "Log-Normal", "Normal"),
          selected = "Weibull"
        ),
        sliderInput(
          inputId = "t4_bins",
          label   = "Histogram Bins:",
          min     = 15,
          max     = 80,
          value   = 35,
          step    = 5
        ),
        radioButtons(
          inputId  = "t4_ic_metric",
          label    = "Seasonal Model Comparison Metric:",
          choices  = c("AIC", "BIC"),
          selected = "AIC"
        )
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(
            width = 6,
            h4("Fitted PDF Overlay on Histogram"),
            plotOutput("t4_pdf_plot", height = "320px")
          ),
          column(
            width = 6,
            h4("Empirical vs. Theoretical CDF"),
            plotOutput("t4_cdf_plot", height = "320px")
          )
        ),
        hr(),
        fluidRow(
          column(
            width = 6,
            h4("Theoretical vs. Sample Quantiles (Q-Q Plot)"),
            plotOutput("t4_qq_plot", height = "320px")
          ),
          column(
            width = 6,
            h4("CDF / Quantile Residual Plot"),
            plotOutput("t4_resid_plot", height = "320px")
          )
        ),
        hr(),
        h4("Seasonal AIC / BIC Ranking Across All 4 Candidate Models"),
        tableOutput("t4_seasonal_table")
      )
    )
  )
)

# --- 3. SERVER (RUNS STANDALONE WITH BUILT-IN DEMO DATA) --------------------
app_server <- function(input, output, session) {
  set.seed(3409)
  demo_df <- data.frame(
    Season = rep(c("Southwest Wet", "Northeast Dry", "Hot"), each = 600),
    Wind_ms = c(
      stats::rweibull(600, shape = 2.1, scale = 4.2),
      stats::rweibull(600, shape = 1.8, scale = 3.5),
      stats::rweibull(600, shape = 2.4, scale = 4.8)
    ),
    stringsAsFactors = FALSE
  )
  
  clean_x_t3 <- reactive({
    x <- na.omit(demo_df$Wind_ms)
    if (input$t3_dist != "Normal") x <- x[x > 0]
    x
  })
  
  mle_t3 <- reactive({
    fit_dist_mle(clean_x_t3(), dist = input$t3_dist)
  })
  
  surface_data <- reactive({
    res <- mle_t3()
    th1 <- res$par[1]
    th2 <- res$par[2]
    se1 <- if (is.na(res$se[1]) || !is.finite(res$se[1])) max(abs(th1) * 0.05, 0.05) else max(res$se[1], 1e-3)
    se2 <- if (is.na(res$se[2]) || !is.finite(res$se[2])) max(abs(th2) * 0.05, 0.05) else max(res$se[2], 1e-3)
    
    p1_min <- th1 - input$t3_span_se * se1
    p1_max <- th1 + input$t3_span_se * se1
    if (input$t3_dist %in% c("Gamma", "Weibull")) {
      p1_min <- max(1e-4, p1_min)
    }
    
    p2_min <- max(1e-4, th2 - input$t3_span_se * se2)
    p2_max <- th2 + input$t3_span_se * se2
    
    g1 <- seq(p1_min, p1_max, length.out = input$t3_grid_n)
    g2 <- seq(p2_min, p2_max, length.out = input$t3_grid_n)
    
    list(
      grid1   = g1,
      grid2   = g2,
      df      = compute_loglik_surface(clean_x_t3(), input$t3_dist, g1, g2),
      mle1    = th1,
      mle2    = th2,
      max_ll  = res$loglik,
      p_names = names(res$par)
    )
  })
  
  output$t3_contour_plot <- renderPlot({
    s <- surface_data()
    df_plot <- subset(s$df, is.finite(loglik))
    
    ggplot(df_plot, aes(x = param1, y = param2, z = loglik)) +
      geom_contour_filled(bins = 18) +
      geom_contour(color = "white", alpha = 0.35, bins = 18, linewidth = 0.3) +
      annotate(
        "point",
        x = s$mle1, y = s$mle2,
        color = "#ff2a55", fill = "white", shape = 21, size = 3.5, stroke = 1.2
      ) +
      labs(
        title = paste0(input$t3_dist, " Log-Likelihood Contour"),
        subtitle = paste0(
          "MLE (", s$p_names[1], ", ", s$p_names[2], ") = (",
          round(s$mle1, 4), ", ", round(s$mle2, 4), ") | Max ll = ", round(s$max_ll, 2)
        ),
        x = s$p_names[1],
        y = s$p_names[2],
        fill = "ll(theta)"
      ) +
      theme_minimal(base_size = 12)
  })
  
  output$t3_3d_surface <- renderPlotly({
    s <- surface_data()
    z_vec <- if (input$t3_surface_type == "loglik") s$df$loglik else s$df$nll
    z_mat <- matrix(z_vec, nrow = length(s$grid1), ncol = length(s$grid2), byrow = FALSE)
    z_mle <- if (input$t3_surface_type == "loglik") s$max_ll else -s$max_ll
    z_label <- if (input$t3_surface_type == "loglik") "Log-Likelihood" else "Neg. Log-Likelihood"
    
    plot_ly(
      x = ~s$grid1,
      y = ~s$grid2,
      z = ~z_mat,
      type = "surface",
      colorscale = "Viridis"
    ) %>%
      add_markers(
        x = c(s$mle1),
        y = c(s$mle2),
        z = c(z_mle),
        marker = list(size = 6, color = "red"),
        name = "MLE",
        showlegend = TRUE
      ) %>%
      layout(
        title = paste0(input$t3_dist, " - ", z_label),
        scene = list(
          xaxis = list(title = s$p_names[1]),
          yaxis = list(title = s$p_names[2]),
          zaxis = list(title = z_label)
        )
      )
  })
  
  clean_x_t4 <- reactive({
    x <- na.omit(demo_df$Wind_ms)
    if (input$t4_dist != "Normal") x <- x[x > 0]
    x
  })
  
  mle_t4 <- reactive({
    fit_dist_mle(clean_x_t4(), dist = input$t4_dist)
  })
  
  output$t4_pdf_plot <- renderPlot({
    x <- clean_x_t4()
    res <- mle_t4()
    x_grid <- seq(min(x), max(x), length.out = 300)
    pdf_df <- data.frame(
      x = x_grid,
      density = eval_fitted_density(x_grid, input$t4_dist, res$par)
    )
    
    ggplot(data.frame(x = x), aes(x = x)) +
      geom_histogram(
        aes(y = after_stat(density)),
        bins = input$t4_bins,
        fill = "#a6bddb",
        color = "white",
        alpha = 0.85
      ) +
      geom_line(data = pdf_df, aes(x = x, y = density), color = "#b2182b", linewidth = 1.2) +
      labs(
        title = paste0("Histogram & Fitted ", input$t4_dist, " PDF"),
        x = "Observation",
        y = "Density"
      ) +
      theme_minimal(base_size = 12)
  })
  
  output$t4_cdf_plot <- renderPlot({
    x <- sort(clean_x_t4())
    res <- mle_t4()
    n <- length(x)
    emp_cdf <- (seq_len(n) - 0.5) / n
    theo_cdf <- eval_fitted_cdf(x, input$t4_dist, res$par)
    
    cdf_df <- data.frame(
      x = rep(x, 2),
      cdf = c(emp_cdf, theo_cdf),
      Curve = rep(c("Empirical CDF", paste0("Fitted ", input$t4_dist, " CDF")), each = n)
    )
    
    ggplot(cdf_df, aes(x = x, y = cdf, color = Curve, linetype = Curve)) +
      geom_line(linewidth = 1.1) +
      scale_color_manual(values = c("#1b9e77", "#d95f02")) +
      labs(
        title = "Empirical vs. Theoretical CDF",
        x = "Observation",
        y = "Cumulative Probability"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
  })
  
  output$t4_qq_plot <- renderPlot({
    x <- sort(clean_x_t4())
    res <- mle_t4()
    n <- length(x)
    probs <- (seq_len(n) - 0.5) / n
    theo_q <- eval_fitted_quantile(probs, input$t4_dist, res$par)
    
    ggplot(data.frame(Theoretical = theo_q, Sample = x), aes(x = Theoretical, y = Sample)) +
      geom_point(alpha = 0.45, size = 1.4, color = "#2b5c8f") +
      geom_abline(slope = 1, intercept = 0, color = "#d62728", linetype = "dashed", linewidth = 1) +
      labs(
        title = paste0("Q-Q Plot (", input$t4_dist, ")"),
        x = paste0("Theoretical ", input$t4_dist, " Quantiles"),
        y = "Sample Quantiles"
      ) +
      theme_minimal(base_size = 12)
  })
  
  output$t4_resid_plot <- renderPlot({
    x <- clean_x_t4()
    res <- mle_t4()
    u_i <- pmin(pmax(eval_fitted_cdf(x, input$t4_dist, res$par), 1e-12), 1 - 1e-12)
    z_res <- stats::qnorm(u_i)
    
    ggplot(data.frame(Index = seq_along(z_res), Quantile_Residual = z_res),
           aes(x = Index, y = Quantile_Residual)) +
      geom_point(alpha = 0.35, size = 1.2, color = "#4d4d4d") +
      geom_hline(yintercept = 0, color = "#1f77b4", linewidth = 0.9) +
      geom_hline(yintercept = c(-1.96, 1.96), color = "#d62728", linetype = "dashed", linewidth = 0.8) +
      labs(
        title = "Randomized Quantile Residuals",
        x = "Observation Index",
        y = "Quantile Residual"
      ) +
      theme_minimal(base_size = 12)
  })
  
  output$t4_seasonal_table <- renderTable({
    build_seasonal_ic_table(
      df = demo_df,
      value_col = "Wind_ms",
      season_col = "Season",
      criterion = input$t4_ic_metric
    )
  }, striped = TRUE, hover = TRUE)
}

shinyApp(ui = app_ui, server = app_server)
```[cite: 1, 2, 5]