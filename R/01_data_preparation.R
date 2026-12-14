
# ==========================================
# STS3409 - BANGKOK CLIMATE PROJECT
# MEMBER 1: DATA PREPARATION
# ==========================================

# 1. Load packages
library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidyr)

# 2. Import dataset
climate_raw <- read_csv("data/bangkok_climate_daily.csv")

# 3. Convert date format
climate <- climate_raw %>%
  mutate(Date = dmy(Date)) %>%
  arrange(Date)

# 4. Validate dataset
dim(climate)
names(climate)
str(climate)

# 5. Check missing values
colSums(is.na(climate))

# 6. Check duplicates
sum(duplicated(climate))
sum(duplicated(climate$Date))

# 7. Check date range
range(climate$Date)

# 8. Check missing daily dates
sum(diff(climate$Date) != 1)




# ==========================================
# 9. SEASONAL CLASSIFICATION
# ==========================================

climate <- climate %>%
  mutate(
    Year = year(Date),
    Month = month(Date),
    Season = case_when(
      Month %in% 5:10 ~ "Southwest Wet",
      Month %in% c(11, 12, 1, 2) ~ "Northeast Dry",
      Month %in% c(3, 4) ~ "Hot"
    )
  )

# Check seasonal observations
climate %>%
  count(Season)

# View first observations
head(climate)




# ==========================================
# 10. CREATE SEASONAL SUBSETS
# ==========================================

southwest_wet <- climate %>%
  filter(Season == "Southwest Wet")

northeast_dry <- climate %>%
  filter(Season == "Northeast Dry")

hot_season <- climate %>%
  filter(Season == "Hot")

# Check number of observations
nrow(southwest_wet)
nrow(northeast_dry)
nrow(hot_season)



# ==========================================
# 11. SAVE SEASONAL DATASETS
# ==========================================

write_csv(southwest_wet, "data/southwest_wet.csv")

write_csv(northeast_dry, "data/northeast_dry.csv")

write_csv(hot_season, "data/hot_season.csv")






# ==========================================
# 12. ANNUAL BLOCK MAXIMA
# ==========================================

annual_maxima <- climate %>%
  group_by(Year) %>%
  summarise(
    Temp_C = max(Temp_C, na.rm = TRUE),
    Rain_mm_day = max(Rain_mm_day, na.rm = TRUE),
    Wind_ms = max(Wind_ms, na.rm = TRUE),
    Humidity_g_kg = max(Humidity_g_kg, na.rm = TRUE),
    .groups = "drop"
  )

# Check annual maxima
head(annual_maxima)

dim(annual_maxima)

summary(annual_maxima)


# ==========================================
# 13. SAVE ANNUAL MAXIMA
# ==========================================

write_csv(annual_maxima, "data/annual_maxima.csv")

dim(annual_maxima)


# ==========================================
# 14. DESCRIPTIVE STATISTICS
# ==========================================

climate %>%
  summarise(
    # Temperature
    Temp_Mean = mean(Temp_C),
    Temp_Median = median(Temp_C),
    Temp_SD = sd(Temp_C),
    Temp_Min = min(Temp_C),
    Temp_Max = max(Temp_C),
    
    # Specific Humidity
    Humidity_Mean = mean(Humidity_g_kg),
    Humidity_Median = median(Humidity_g_kg),
    Humidity_SD = sd(Humidity_g_kg),
    Humidity_Min = min(Humidity_g_kg),
    Humidity_Max = max(Humidity_g_kg)
  )


# ==========================================
# 15A. TEMPERATURE TIME SERIES
# ==========================================

temp_plot <- ggplot(climate, aes(x = Date, y = Temp_C)) +
  geom_line(alpha = 0.6) +
  labs(
    title = "Daily Temperature in Bangkok (1960–2014)",
    x = "Year",
    y = "Temperature (°C)"
  ) +
  theme_minimal()

temp_plot


# ==========================================
# 15B. HUMIDITY TIME SERIES
# ==========================================

humidity_plot <- ggplot(climate, aes(x = Date, y = Humidity_g_kg)) +
  geom_line(alpha = 0.6) +
  labs(
    title = "Daily Specific Humidity in Bangkok (1960–2014)",
    x = "Year",
    y = "Specific Humidity (g/kg)"
  ) +
  theme_minimal()

humidity_plot


# ==========================================
# 16A. TEMPERATURE HISTOGRAM
# ==========================================

temp_hist <- ggplot(climate, aes(x = Temp_C)) +
  geom_histogram(
    bins = 30,
    color = "black"
  ) +
  labs(
    title = "Distribution of Daily Temperature",
    x = "Temperature (°C)",
    y = "Frequency"
  ) +
  theme_minimal()

temp_hist


# ==========================================
# 16B. HUMIDITY HISTOGRAM
# ==========================================

humidity_hist <- ggplot(climate, aes(x = Humidity_g_kg)) +
  geom_histogram(
    bins = 30,
    color = "black"
  ) +
  labs(
    title = "Distribution of Daily Specific Humidity",
    x = "Specific Humidity (g/kg)",
    y = "Frequency"
  ) +
  theme_minimal()

humidity_hist


# ==========================================
# 17A. SEASONAL TEMPERATURE BOXPLOT
# ==========================================

temp_boxplot <- ggplot(
  climate,
  aes(x = Season, y = Temp_C, fill = Season)
) +
  geom_boxplot() +
  labs(
    title = "Temperature Distribution by Season",
    x = "Season",
    y = "Temperature (°C)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

temp_boxplot


# ==========================================
# 17B. SEASONAL HUMIDITY BOXPLOT
# ==========================================

humidity_boxplot <- ggplot(
  climate,
  aes(x = Season, y = Humidity_g_kg, fill = Season)
) +
  geom_boxplot() +
  labs(
    title = "Specific Humidity Distribution by Season",
    x = "Season",
    y = "Specific Humidity (g/kg)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

humidity_boxplot


# ==========================================
# 18. SAVE PLOTS
# ==========================================

ggsave("plots/temperature_timeseries.png",
       temp_plot, width = 10, height = 5)

ggsave("plots/humidity_timeseries.png",
       humidity_plot, width = 10, height = 5)

ggsave("plots/temperature_histogram.png",
       temp_hist, width = 8, height = 5)

ggsave("plots/humidity_histogram.png",
       humidity_hist, width = 8, height = 5)

ggsave("plots/temperature_boxplot.png",
       temp_boxplot, width = 8, height = 5)

ggsave("plots/humidity_boxplot.png",
       humidity_boxplot, width = 8, height = 5)


# ==========================================
# 19. SEASONAL SUMMARY STATISTICS
# ==========================================

seasonal_summary <- climate %>%
  group_by(Season) %>%
  summarise(
    Temp_Mean = mean(Temp_C),
    Temp_SD = sd(Temp_C),
    Temp_Min = min(Temp_C),
    Temp_Max = max(Temp_C),
    
    Humidity_Mean = mean(Humidity_g_kg),
    Humidity_SD = sd(Humidity_g_kg),
    Humidity_Min = min(Humidity_g_kg),
    Humidity_Max = max(Humidity_g_kg),
    
    .groups = "drop"
  )

seasonal_summary

write_csv(seasonal_summary, "outputs/seasonal_summary.csv")

seasonal_summary %>%
  select(
    Season,
    Humidity_Mean,
    Humidity_SD,
    Humidity_Min,
    Humidity_Max
  )

seasonal_summary %>%
  select(Season, Humidity_Max)


# ==========================================
# 20. FINAL DATA VALIDATION AND EXPORT
# ==========================================

# Save cleaned dataset
write_csv(climate, "data/climate_cleaned.csv")
saveRDS(climate, "data/climate_cleaned.rds")

# Save seasonal summary
write_csv(seasonal_summary, "outputs/seasonal_summary.csv")

# Save annual maxima
write_csv(annual_maxima, "data/annual_maxima.csv")

# Final checks
cat("Daily observations:", nrow(climate), "\n")
cat("Annual maxima observations:", nrow(annual_maxima), "\n")
cat("Number of seasons:", n_distinct(climate$Season), "\n")

# Check saved files
list.files("data")
list.files("plots")
list.files("outputs")
