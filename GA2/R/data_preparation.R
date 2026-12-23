# GA2 data preparation
# Run from the repository root or source this file from GA2/app/app.R.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(lubridate)
})

find_project_root <- function(start = getwd()) {
  candidates <- unique(normalizePath(c(start, file.path(start, "..")), mustWork = FALSE))
  valid <- candidates[
    file.exists(file.path(candidates, "data", "climate_cleaned.csv"))
  ]
  if (!length(valid)) {
    stop("Cannot find data/climate_cleaned.csv. Open the project root or run from GA2.")
  }
  valid[[1]]
}

load_ga2_data <- function(path = NULL) {
  if (is.null(path)) {
    root <- find_project_root()
    path <- file.path(root, "data", "climate_cleaned.csv")
  }

  if (!file.exists(path)) stop("Dataset not found: ", path)

  dat <- readr::read_csv(path, show_col_types = FALSE)
  required <- c("Date", "Temp_C", "Rain_mm_day", "Wind_ms", "Humidity_g_kg")
  missing_cols <- setdiff(required, names(dat))
  if (length(missing_cols)) {
    stop("Required columns missing: ", paste(missing_cols, collapse = ", "))
  }

  dat <- dat %>%
    mutate(
      Date = as.Date(Date),
      Year = lubridate::year(Date),
      Month = lubridate::month(Date),
      Season = case_when(
        Month %in% 5:10 ~ "Southwest Wet",
        Month %in% c(11, 12, 1, 2) ~ "Northeast Dry",
        Month %in% c(3, 4) ~ "Hot",
        TRUE ~ NA_character_
      ),
      Decade = paste0((Year %/% 10) * 10, "s")
    ) %>%
    mutate(
      Season = factor(
        Season,
        levels = c("Southwest Wet", "Northeast Dry", "Hot")
      ),
      Decade = factor(Decade, levels = paste0(seq(1960, 2010, 10), "s"))
    ) %>%
    arrange(Date)

  dat
}

validate_ga2_data <- function(dat) {
  climate_vars <- c("Temp_C", "Rain_mm_day", "Wind_ms", "Humidity_g_kg")
  missing_by_variable <- vapply(dat[climate_vars], function(x) sum(is.na(x)), integer(1))

  list(
    rows = nrow(dat),
    date_range = range(dat$Date, na.rm = TRUE),
    duplicate_dates = sum(duplicated(dat$Date)),
    missing_by_variable = missing_by_variable,
    season_counts = table(dat$Season, useNA = "ifany"),
    decade_counts = table(dat$Decade, useNA = "ifany")
  )
}

# Load and validate once when this script is sourced by the GA2 application.
climate_ga2 <- load_ga2_data()
ga2_validation <- validate_ga2_data(climate_ga2)
