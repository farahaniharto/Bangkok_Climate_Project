
# ==========================================
# STS3409 - BANGKOK CLIMATE PROJECT
# MEMBER 1: GEV ANALYSIS
# ==========================================

# 1. Load packages
library(readr)
library(dplyr)
library(extRemes)

# 2. Import annual maxima dataset
annual_maxima <- read_csv(
  "data/annual_maxima.csv",
  show_col_types = FALSE
)

# 3. Check dataset
dim(annual_maxima)
names(annual_maxima)
summary(annual_maxima)

# ==========================================
# 4. FIT GEV DISTRIBUTIONS
# ==========================================

gev_temp <- fevd(
  annual_maxima$Temp_C,
  type = "GEV"
)

gev_rain <- fevd(
  annual_maxima$Rain_mm_day,
  type = "GEV"
)

gev_wind <- fevd(
  annual_maxima$Wind_ms,
  type = "GEV"
)

gev_humidity <- fevd(
  annual_maxima$Humidity_g_kg,
  type = "GEV"
)

# ==========================================
# 5. DISPLAY GEV RESULTS
# ==========================================

summary(gev_temp)
summary(gev_rain)
summary(gev_wind)
summary(gev_humidity)


# ==========================================
# 6. MODEL COMPARISON
# ==========================================

gev_model_comparison <- data.frame(
  Variable = c(
    "Temperature",
    "Rainfall",
    "Wind",
    "Humidity"
  ),
  Location = c(
    gev_temp$results$par[1],
    gev_rain$results$par[1],
    gev_wind$results$par[1],
    gev_humidity$results$par[1]
  ),
  Scale = c(
    gev_temp$results$par[2],
    gev_rain$results$par[2],
    gev_wind$results$par[2],
    gev_humidity$results$par[2]
  ),
  Shape = c(
    gev_temp$results$par[3],
    gev_rain$results$par[3],
    gev_wind$results$par[3],
    gev_humidity$results$par[3]
  ),
  NLL = c(
    gev_temp$results$value,
    gev_rain$results$value,
    gev_wind$results$value,
    gev_humidity$results$value
  )
) %>%
  mutate(
    AIC = 2 * 3 + 2 * NLL,
    BIC = log(nrow(annual_maxima)) * 3 + 2 * NLL
  )

gev_model_comparison

write_csv(
  gev_model_comparison,
  "outputs/gev_model_comparison.csv"
)

# ==========================================
# 7. RETURN LEVELS
# ==========================================

return_periods <- c(10, 20, 50, 100)

temp_return_levels <- return.level(
  gev_temp,
  return.period = return_periods
)

rain_return_levels <- return.level(
  gev_rain,
  return.period = return_periods
)

wind_return_levels <- return.level(
  gev_wind,
  return.period = return_periods
)

humidity_return_levels <- return.level(
  gev_humidity,
  return.period = return_periods
)

return_level_results <- data.frame(
  Return_Period = return_periods,
  Temperature = as.numeric(temp_return_levels),
  Rainfall = as.numeric(rain_return_levels),
  Wind = as.numeric(wind_return_levels),
  Humidity = as.numeric(humidity_return_levels)
)

return_level_results

write_csv(
  return_level_results,
  "outputs/gev_return_levels.csv"
)

# ==========================================
# 8. GEV DIAGNOSTIC PLOTS
# ==========================================

dir.create(
  "plots/gev",
  showWarnings = FALSE,
  recursive = TRUE
)

png("plots/gev/temperature_diagnostic.png",
    width = 1200, height = 1000)
plot(gev_temp)
dev.off()

png("plots/gev/rainfall_diagnostic.png",
    width = 1200, height = 1000)
plot(gev_rain)
dev.off()

png("plots/gev/wind_diagnostic.png",
    width = 1200, height = 1000)
plot(gev_wind)
dev.off()

png("plots/gev/humidity_diagnostic.png",
    width = 1200, height = 1000)
plot(gev_humidity)
dev.off()

# ==========================================
# 9. FINAL CHECK
# ==========================================

cat("GEV analysis completed.\n")

list.files("outputs")
list.files("plots/gev")
