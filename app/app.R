# ============================================================
# BANGKOK CLIMATE INTELLIGENCE
# STS3409 - COMPUTATIONAL STATISTICS
# FUTURISTIC ANALYTICS EDITION | DARK + LIGHT MODE
# ============================================================

library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(readr)
library(lubridate)
library(bslib)

# ============================================================
# 1. PROJECT PATHS
# ============================================================

project_candidates <- c(".", "..")

project_root <- project_candidates[
  vapply(
    project_candidates,
    function(path) {
      file.exists(file.path(path, "R", "mle_engine_v2.R")) &&
        file.exists(file.path(path, "data", "climate_cleaned.csv"))
    },
    logical(1)
  )
]

if (length(project_root) == 0) {
  stop("Cannot locate project root. Run the app from the project root or app folder.")
}

project_root <- normalizePath(project_root[1])

data_file <- file.path(project_root, "data", "climate_cleaned.csv")
mle_file <- file.path(project_root, "R", "mle_engine_v2.R")

source(mle_file)

if (!exists("fit_mle_v2")) {
  stop("fit_mle_v2() could not be loaded.")
}

# ============================================================
# 2. LOAD DATA
# ============================================================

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
        Month %in% 5:10 ~ "Southwest Wet",
        Month %in% c(11, 12, 1, 2) ~ "Northeast Dry",
        Month %in% c(3, 4) ~ "Hot",
        TRUE ~ NA_character_
      )
    )
}

season_order <- c("Southwest Wet", "Northeast Dry", "Hot")
climate$Season <- factor(climate$Season, levels = season_order)

climate_variables <- c(
  "Temperature (°C)" = "Temp_C",
  "Rainfall (mm/day)" = "Rain_mm_day",
  "Wind Speed (m/s)" = "Wind_ms",
  "Specific Humidity (g/kg)" = "Humidity_g_kg"
)

# One display label for every plot axis; never expose raw column names.
climate_variable_label <- function(variable) {
  labels <- c(
    Temp_C = "Daily temperature (°C)",
    Rain_mm_day = "Daily rainfall (mm/day)",
    Wind_ms = "Wind speed (m/s)",
    Humidity_g_kg = "Specific humidity (g/kg)"
  )
  if (variable %in% names(labels)) unname(labels[[variable]]) else gsub("_", " ", variable)
}

distribution_choices <- c("Gamma", "Weibull", "Log-Normal", "Normal")

# ============================================================
# 3. HELPER FUNCTIONS
# ============================================================

prepare_mle_data <- function(variable, distribution) {
  x <- climate[[variable]]
  x <- x[is.finite(x)]
  
  # Positive-support distributions require strictly positive observations.
  # Normal supports zero and negative values, so retain all finite observations.
  if (distribution != "Normal") {
    x <- x[x > 0]
  }
  
  x
}

get_fitted_density <- function(x, distribution, parameters) {
  switch(
    distribution,
    "Gamma" = dgamma(
      x,
      shape = parameters["shape"],
      rate = parameters["rate"]
    ),
    "Weibull" = dweibull(
      x,
      shape = parameters["shape"],
      scale = parameters["scale"]
    ),
    "Log-Normal" = dlnorm(
      x,
      meanlog = parameters["meanlog"],
      sdlog = parameters["sdlog"]
    ),
    "Normal" = dnorm(
      x,
      mean = parameters["mu"],
      sd = parameters["sigma"]
    )
  )
}


# Member 3 helper functions: shared MLE V2 parameterization
get_fitted_cdf <- function(q, distribution, parameters) {
  switch(distribution,
         "Gamma" = pgamma(q, shape=parameters["shape"], rate=parameters["rate"]),
         "Weibull" = pweibull(q, shape=parameters["shape"], scale=parameters["scale"]),
         "Log-Normal" = plnorm(q, meanlog=parameters["meanlog"], sdlog=parameters["sdlog"]),
         "Normal" = pnorm(q, mean=parameters["mu"], sd=parameters["sigma"])
  )
}
get_fitted_quantile <- function(prob, distribution, parameters) {
  switch(distribution,
         "Gamma" = qgamma(prob, shape=parameters["shape"], rate=parameters["rate"]),
         "Weibull" = qweibull(prob, shape=parameters["shape"], scale=parameters["scale"]),
         "Log-Normal" = qlnorm(prob, meanlog=parameters["meanlog"], sdlog=parameters["sdlog"]),
         "Normal" = qnorm(prob, mean=parameters["mu"], sd=parameters["sigma"])
  )
}
get_loglik_surface <- function(x, distribution, par1_grid, par2_grid) {
  grid <- expand.grid(param1=par1_grid, param2=par2_grid, KEEP.OUT.ATTRS=FALSE)
  ll <- switch(distribution,
               "Gamma" = function(a,b) sum(dgamma(x, shape=a, rate=b, log=TRUE)),
               "Weibull" = function(a,b) sum(dweibull(x, shape=a, scale=b, log=TRUE)),
               "Log-Normal" = function(a,b) sum(dlnorm(x, meanlog=a, sdlog=b, log=TRUE)),
               "Normal" = function(a,b) sum(dnorm(x, mean=a, sd=b, log=TRUE))
  )
  grid$loglik <- mapply(ll, grid$param1, grid$param2)
  grid$nll <- -grid$loglik
  grid
}


# ============================================================
# PROFILE LIKELIHOOD (Member 2 integration; uses V2 MLE estimates)
# ============================================================
profile_likelihood_v2 <- function(x, dist, fit, grid_n = 121) {
  x <- x[is.finite(x)]
  if (dist != "Normal") x <- x[x > 0]
  p <- fit$par
  p1_hat <- unname(p[1]); p2_hat <- unname(p[2])
  se1 <- unname(fit$se[1])
  if (!is.finite(se1) || se1 <= 0) stop("Invalid standard error for parameter 1.")
  
  ll <- switch(dist,
               "Gamma" = function(a,b) sum(stats::dgamma(x, shape=a, rate=b, log=TRUE)),
               "Weibull" = function(a,b) sum(stats::dweibull(x, shape=a, scale=b, log=TRUE)),
               "Log-Normal" = function(a,b) sum(stats::dlnorm(x, meanlog=a, sdlog=b, log=TRUE)),
               "Normal" = function(a,b) sum(stats::dnorm(x, mean=a, sd=b, log=TRUE))
  )
  prof <- function(a) {
    if (!is.finite(a) || (dist %in% c("Gamma","Weibull") && a <= 0)) return(NA_real_)
    opt <- stats::optimize(function(log_b) {
      val <- ll(a, exp(log_b))
      if (is.finite(val)) -val else .Machine$double.xmax^0.5
    }, interval=c(log(p2_hat)-8, log(p2_hat)+8))
    -opt$objective
  }
  
  cutoff <- fit$loglik - 0.5 * stats::qchisq(0.95, df=1)
  span <- 5 * se1
  lo <- p1_hat - span; hi <- p1_hat + span
  if (dist %in% c("Gamma","Weibull")) lo <- max(lo, p1_hat * 1e-4, 1e-8)
  grid <- seq(lo, hi, length.out=grid_n)
  vals <- vapply(grid, prof, numeric(1))
  ok <- is.finite(vals)
  grid <- grid[ok]; vals <- vals[ok]
  if (length(grid) < 10) stop("Could not construct a stable profile likelihood curve.")
  peak_i <- which.max(vals)
  left <- which(seq_along(grid) < peak_i & vals <= cutoff)
  right <- which(seq_along(grid) > peak_i & vals <= cutoff)
  if (!length(left) || !length(right)) stop("Profile CI cutoff was not crossed within the search range.")
  il <- max(left); ir <- min(right)
  # Linear interpolation of the two nearest cutoff crossings.
  interp <- function(i,j) grid[i] + (cutoff-vals[i])*(grid[j]-grid[i])/(vals[j]-vals[i])
  ci_low <- interp(il, il+1); ci_high <- interp(ir-1, ir)
  list(data=data.frame(parameter=grid, profile_loglik=vals), cutoff=cutoff,
       ci=c(Lower=ci_low, Upper=ci_high), mle=p1_hat)
}

# ============================================================
# 4. FUTURISTIC THEME
# ============================================================

app_theme <- bs_theme(
  version = 5,
  bootswatch = "darkly",
  primary = "#45D9F5",
  secondary = "#9B8CFF",
  success = "#43D9A3",
  base_font = font_google("Inter")
)

# ============================================================
# 5. USER INTERFACE
# ============================================================

ui <- fluidPage(
  theme = app_theme,
  
  tags$head(
    tags$title("Bangkok Climate Intelligence"),
    
    tags$link(
      rel = "preconnect",
      href = "https://fonts.googleapis.com"
    ),
    tags$link(
      rel = "preconnect",
      href = "https://fonts.gstatic.com",
      crossorigin = "anonymous"
    ),
    tags$link(
      href = paste0(
        "https://fonts.googleapis.com/css2?",
        "family=Inter:wght@400;500;600;700;800&",
        "family=Space+Grotesk:wght@500;600;700&",
        "display=swap"
      ),
      rel = "stylesheet"
    ),
    
    # --------------------------------------------------------
    # CSS
    # --------------------------------------------------------
    
    tags$style(HTML("
      :root {
        --bg: #080E1B;
        --bg-soft: #0D1728;
        --panel: #111D31EB;
        --panel-solid: #111D31;
        --panel-hover: #172740;
        --text: #F1F6FF;
        --muted: #A8B7D0;
        --muted-2: #778AA8;
        --border: #84A4CD30;
        --cyan: #45D9F5;
        --blue: #568BFF;
        --purple: #A18BFF;
        --coral: #FF9278;
        --green: #43D9A3;
        --gold: #FFD166;
        --shadow: 0 14px 38px #0000003D;
        --grid: #5B8BC013;
      }

      body.light-mode {
        --bg: #EDF3FA;
        --bg-soft: #E4ECF6;
        --panel: #FFFFFFF5;
        --panel-solid: #FFFFFF;
        --panel-hover: #F1F6FC;
        --text: #14243B;
        --muted: #526780;
        --muted-2: #71839A;
        --border: #2E4D7329;
        --shadow: 0 12px 32px #223B5B17;
        --grid: #37649613;
      }

      html, body {
        min-height: 100%;
        background: var(--bg) !important;
        color: var(--text) !important;
        font-family: 'Inter', sans-serif;
        transition: background .3s ease, color .3s ease;
      }

      body {
        background-image:
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: 42px 42px;
        background-attachment: fixed;
      }

      .container-fluid {
        padding-left: 24px;
        padding-right: 24px;
      }

      /* Ambient aurora */
      .ambient {
        position: fixed;
        z-index: 0;
        pointer-events: none;
        width: 420px;
        height: 420px;
        border-radius: 50%;
        filter: blur(100px);
        opacity: .13;
        animation: aurora 16s ease-in-out infinite alternate;
      }

      .ambient.one {
        background: #168FCA;
        top: -170px;
        left: 20%;
      }

      .ambient.two {
        background: #7954D9;
        top: 38%;
        right: -220px;
        animation-delay: -7s;
      }

      .ambient.three {
        background: #16BFA5;
        bottom: -250px;
        left: 8%;
        animation-delay: -11s;
      }

      @keyframes aurora {
        0% { transform: translate3d(0,0,0) scale(.85); }
        50% { transform: translate3d(65px,35px,0) scale(1.12); }
        100% { transform: translate3d(-35px,75px,0) scale(.95); }
      }

      @keyframes riseIn {
        from { opacity: 0; transform: translateY(18px); }
        to { opacity: 1; transform: translateY(0); }
      }

      @keyframes glowPulse {
        0%, 100% { box-shadow: 0 0 12px #45D9F514; }
        50% { box-shadow: 0 0 25px #45D9F538; }
      }

      @keyframes scan {
        0% { transform: translateX(-130%); }
        100% { transform: translateX(230%); }
      }

      @keyframes countPop {
        from { opacity: .25; transform: translateY(7px); }
        to { opacity: 1; transform: translateY(0); }
      }

      .app-shell {
        position: relative;
        z-index: 1;
      }

      /* Header */
      .topbar {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 16px;
        padding: 18px 4px 20px;
        border-bottom: 1px solid var(--border);
        margin-bottom: 22px;
        animation: riseIn .55s ease both;
      }

      .brand-lockup {
        display: flex;
        align-items: center;
        gap: 13px;
      }

      .brand-mark {
        width: 43px;
        height: 43px;
        border-radius: 13px;
        display: flex;
        align-items: center;
        justify-content: center;
        color: #071421;
        font-size: 21px;
        font-weight: 900;
        background: linear-gradient(135deg, var(--cyan), var(--purple));
        box-shadow: 0 0 24px #45D9F540;
      }

      .brand-name {
        font-family: 'Space Grotesk', sans-serif;
        color: var(--text) !important;
        font-size: 17px;
        font-weight: 700;
        letter-spacing: .3px;
      }

      .brand-sub {
        color: var(--muted) !important;
        font-size: 10px;
        letter-spacing: 1.7px;
        margin-top: 3px;
      }

      .system-status {
        display: inline-flex;
        align-items: center;
        gap: 7px;
        color: var(--green);
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 1.2px;
        padding: 8px 11px;
        border: 1px solid #43D9A347;
        background: #43D9A312;
        border-radius: 30px;
      }

      .status-dot {
        width: 7px;
        height: 7px;
        background: var(--green);
        border-radius: 50%;
        box-shadow: 0 0 10px var(--green);
        animation: glowPulse 2s infinite;
      }

      .theme-switch {
        border: 1px solid var(--border) !important;
        border-radius: 10px !important;
        color: var(--text) !important;
        background: var(--panel) !important;
        padding: 9px 14px !important;
        font-weight: 700 !important;
        transition: all .2s ease !important;
      }

      .theme-switch:hover {
        border-color: var(--cyan) !important;
        box-shadow: 0 0 18px #45D9F526;
        transform: translateY(-2px);
      }

      /* Hero */
      .hero {
        position: relative;
        overflow: hidden;
        border: 1px solid #45D9F540;
        border-radius: 20px;
        padding: 28px 30px;
        margin-bottom: 20px;
        background:
          radial-gradient(circle at 82% 15%, #A18BFF38, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F52B, transparent 34%),
          linear-gradient(115deg, #101D34 0%, #122B45 55%, #172344 100%);
        box-shadow: var(--shadow), 0 0 32px #45D9F50F;
        animation: riseIn .65s ease both;
      }

      body.light-mode .hero {
        background:
          radial-gradient(circle at 82% 15%, #A18BFF3B, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F540, transparent 34%),
          linear-gradient(115deg, #173A5A 0%, #155A78 55%, #343A70 100%);
      }

      .hero:after {
        content: '';
        position: absolute;
        top: 0;
        left: -50%;
        width: 35%;
        height: 100%;
        background: linear-gradient(90deg, transparent, #FFFFFF0E, transparent);
        transform: skewX(-20deg);
        animation: scan 8s ease-in-out infinite;
        pointer-events: none;
      }

      .hero-kicker {
        color: var(--cyan) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 2.4px;
        margin-bottom: 12px;
      }

      .hero-title {
        font-family: 'Space Grotesk', sans-serif;
        font-size: clamp(29px, 4vw, 43px);
        line-height: 1.12;
        font-weight: 700;
        color: #FFFFFF !important;
        margin: 0 0 10px;
      }

      .hero-copy {
        color: #C5D5EA !important;
        font-size: 13px;
        line-height: 1.7;
        max-width: 680px;
      }

      .hero-meta {
        margin-top: 17px;
        color: #AFC6E0 !important;
        font-size: 10px;
        font-weight: 700;
        letter-spacing: 1.1px;
      }

      .hero-orbit {
        width: 145px;
        height: 145px;
        border: 1px solid #45D9F54C;
        border-radius: 50%;
        position: absolute;
        right: 8%;
        top: 14px;
        box-shadow: 0 0 0 17px #45D9F509,
                    0 0 0 36px #A18BFF09;
        animation: orbitPulse 5s ease-in-out infinite;
      }

      .hero-orbit:before {
        content: '';
        position: absolute;
        width: 9px;
        height: 9px;
        background: var(--cyan);
        border-radius: 50%;
        top: 15px;
        left: 28px;
        box-shadow: 0 0 15px var(--cyan);
      }

      @keyframes orbitPulse {
        0%, 100% { transform: scale(.96); opacity: .65; }
        50% { transform: scale(1.04); opacity: 1; }
      }

      /* KPI cards */
      .kpi-card {
        position: relative;
        overflow: hidden;
        min-height: 128px;
        padding: 17px 18px;
        margin-bottom: 17px;
        border-radius: 15px;
        border: 1px solid var(--border);
        background: var(--panel);
        box-shadow: var(--shadow);
        transition: transform .25s ease, border-color .25s ease, box-shadow .25s ease;
        animation: riseIn .7s ease both;
      }

      .kpi-card:hover {
        transform: translateY(-5px);
        border-color: var(--kpi-color);
        box-shadow: 0 12px 30px #00000033, 0 0 20px color-mix(in srgb, var(--kpi-color) 20%, transparent);
      }

      .kpi-card:before {
        content: '';
        position: absolute;
        height: 2px;
        left: 0;
        top: 0;
        width: 100%;
        background: linear-gradient(90deg, transparent, var(--kpi-color), transparent);
      }

      .kpi-icon {
        color: var(--kpi-color);
        font-size: 18px;
        margin-bottom: 11px;
      }

      .kpi-label {
        color: var(--muted) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 1.35px;
        text-transform: uppercase;
      }

      .kpi-value {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 25px;
        font-weight: 700;
        margin-top: 5px;
      }

      .kpi-note {
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 600;
        letter-spacing: .25px;
        margin-top: 5px;
      }

      .kpi-cyan { --kpi-color: #45D9F5; }
      .kpi-purple { --kpi-color: #A18BFF; }
      .kpi-coral { --kpi-color: #FF9278; }
      .kpi-green { --kpi-color: #43D9A3; }

      .count-up {
        display: inline-block;
        animation: countPop .45s ease both;
      }

      /* Main panels */
      /* Transparent plot canvases: preserve the Aurora Neon Glow panels */
.shiny-plot-output,
.plotly,
.plot-container,
.html-widget,
.html-widget-output {
  background: transparent !important;
}
.shiny-plot-output img {
  background: transparent !important;
}

.content-panel {
        background: var(--panel);
        border: 1px solid var(--border);
        border-radius: 16px;
        padding: 21px;
        margin-bottom: 18px;
        box-shadow: var(--shadow);
        animation: riseIn .45s ease both;
      }

      .section-kicker {
        color: var(--cyan) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 2px;
        text-transform: uppercase;
        margin-bottom: 7px;
      }

      .section-title {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 19px;
        font-weight: 700;
        margin: 0 0 7px;
      }

      .section-copy {
        color: var(--muted) !important;
        font-size: 12px;
        line-height: 1.65;
        margin-bottom: 16px;
      }

      .metric-tile {
        border: 1px solid var(--border);
        border-radius: 13px;
        padding: 17px;
        background: var(--panel-solid);
        min-height: 118px;
        transition: all .2s ease;
      }

      .metric-tile:hover {
        transform: translateY(-3px);
        border-color: var(--cyan);
      }

      .metric-tile .tile-icon {
        font-size: 19px;
        margin-bottom: 10px;
      }

      .metric-tile .tile-name {
        color: var(--muted) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: .9px;
      }

      .metric-tile .tile-desc {
        color: var(--text) !important;
        font-size: 12px;
        margin-top: 5px;
      }

      .info-banner {
        background: #45D9F512;
        border: 1px solid #45D9F533;
        border-left: 3px solid var(--cyan);
        border-radius: 10px;
        padding: 13px 15px;
        color: var(--text) !important;
        font-size: 12px;
        line-height: 1.6;
        margin-bottom: 17px;
      }

      /* Vertical navigation */
      .navlist {
        background: transparent !important;
      }

      .navlist > li {
        margin-bottom: 5px;
      }

      .navlist > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 10px !important;
        padding: 12px 13px !important;
        font-size: 12px;
        font-weight: 700;
        transition: all .2s ease;
      }

      .navlist > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-color: var(--border) !important;
        transform: translateX(3px);
      }

      .navlist > li.active > a,
      .navlist > li.active > a:hover {
        color: var(--cyan) !important;
        background: #45D9F51A !important;
        border: 1px solid #45D9F540 !important;
        box-shadow: inset 3px 0 0 var(--cyan), 0 0 18px #45D9F50F;
      }

      /* Light-mode fix for Shiny navlistPanel sidebar.
         navlistPanel renders Bootstrap nav-pills; these selectors
         target the actual sidebar links even when .navlist is absent. */
      body.light-mode .nav-pills > li > a,
      body.light-mode ul#main_tabs > li > a {
        color: #526780 !important;
        background: transparent !important;
      }

      body.light-mode .nav-pills > li > a:hover,
      body.light-mode ul#main_tabs > li > a:hover {
        color: #14243B !important;
        background: #DCEAF7 !important;
        border-color: #2E4D7329 !important;
      }

      body.light-mode .nav-pills > li.active > a,
      body.light-mode .nav-pills > li.active > a:hover,
      body.light-mode ul#main_tabs > li.active > a,
      body.light-mode ul#main_tabs > li.active > a:hover {
        color: #12324A !important;
        background: #45D9F538 !important;
        border: 1px solid #2391AF4C !important;
        box-shadow: inset 3px 0 0 #159DB8;
      }

      /* Nested tabs */
      .nav-tabs {
        border-bottom: 1px solid var(--border) !important;
        gap: 5px;
        margin-bottom: 16px;
      }

      .nav-tabs > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 8px 8px 0 0 !important;
        font-size: 11px;
        font-weight: 700;
        padding: 10px 13px;
      }

      .nav-tabs > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover {
        background: transparent !important;
        color: var(--cyan) !important;
        border: 1px solid transparent !important;
        border-bottom: 2px solid var(--cyan) !important;
      }

      /* Controls */
      label {
        color: var(--muted) !important;
        font-size: 11px;
        font-weight: 700;
      }

      .form-control,
      .selectize-input {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
        border-radius: 9px !important;
        box-shadow: none !important;
      }

      .selectize-dropdown {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      .selectize-dropdown .option {
        color: var(--text) !important;
      }

      .selectize-dropdown .active {
        background: #45D9F526 !important;
      }

      /* Let the MLE selectize menu extend beyond the glass panel. */
      .mle-controls-panel {
        overflow: visible !important;
        position: relative !important;
        z-index: 100 !important;
      }
      .mle-controls-panel .selectize-dropdown,
      .mle-controls-panel .selectize-dropdown-content {
        z-index: 10000 !important;
      }
      .mle-controls-panel .selectize-control {
        position: relative !important;
        z-index: 10001 !important;
      }

      .btn-default {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      /* Tables */
      .dataTables_wrapper {
        color: var(--muted) !important;
        font-size: 12px;
      }

      table.dataTable {
        border-collapse: collapse !important;
        color: var(--text) !important;
      }

      table.dataTable thead th {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-bottom: 1px solid var(--border) !important;
      }

      table.dataTable tbody tr,
      table.dataTable tbody td {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border-color: var(--border) !important;
      }

      table.dataTable tbody tr:hover td {
        background: var(--panel-hover) !important;
      }

      .dataTables_info,
      .dataTables_paginate {
        color: var(--muted) !important;
      }

      /* Plot containers */
      .plotly,
      .plot-container {
        border-radius: 10px;
      }

      /* Footer */
      .app-footer {
        text-align: center;
        padding: 23px 10px 30px;
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 700;
        letter-spacing: 1.5px;
      }

      /* Responsive */
      @media (max-width: 900px) {
        .container-fluid {
          padding-left: 12px;
          padding-right: 12px;
        }

        .hero-orbit {
          opacity: .25;
          right: -35px;
        }

        .topbar {
          flex-wrap: wrap;
        }

        .navlist > li > a {
          padding: 9px !important;
        }
      }

      @media (prefers-reduced-motion: reduce) {
        *, *:before, *:after {
          animation-duration: .01ms !important;
          animation-iteration-count: 1 !important;
          transition-duration: .01ms !important;
        }
      }
      /* ======================================================
         PREMIUM AURORA / GLASS FINISH
         ====================================================== */
      body {
        background-color: var(--bg) !important;
        background-image:
          radial-gradient(ellipse at 12% 8%, #45D9F51F, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF24, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43D9A312, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: auto, auto, auto, 42px 42px, 42px 42px !important;
      }

      body.light-mode {
        background-image:
          radial-gradient(ellipse at 12% 8%, #45A0DC21, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF1F, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43BEA314, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
      }

      .ambient {
        opacity: .23;
        filter: blur(115px);
      }
      .ambient.one { background: #24BFEA; }
      .ambient.two { background: #906BFF; opacity: .20; }
      .ambient.three { background: #27D6B0; opacity: .15; }
      body.light-mode .ambient { opacity: .10; }

      .topbar {
        border-bottom: 1px solid #7DA5DC38;
        box-shadow: 0 12px 35px -30px #45D9F5A6;
      }
      .brand-mark {
        background: linear-gradient(135deg, #45D9F5 0%, #7A8CFF 52%, #C18BFF 100%) !important;
        box-shadow: 0 0 24px #45D9F547, 0 0 42px #A18BFF29 !important;
      }

      .hero {
        border: 1px solid #68CDF561 !important;
        background:
          radial-gradient(ellipse at 82% 10%, #AD84FF59, transparent 30%),
          radial-gradient(ellipse at 12% 110%, #28D0D645, transparent 42%),
          linear-gradient(118deg, #10233B 0%, #153D59 48%, #302D5B 100%) !important;
        box-shadow: 0 20px 55px #00000033, 0 0 32px #45D9F51A, inset 0 1px 0 #FFFFFF21 !important;
      }