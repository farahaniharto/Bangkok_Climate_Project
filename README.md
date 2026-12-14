# Bangkok Climate Explorer

## STS3409 – Computational Statistics
**Group Assignment 1: Interactive Maximum Likelihood Estimation for ASEAN Climate Indicators**

### 1. Project Overview

This project analyses daily climate data from Bangkok, Thailand, covering the period 1960–2014. The project aims to develop an interactive Shiny dashboard for climate data exploration, Maximum Likelihood Estimation (MLE), likelihood visualisation, and statistical inference.

The project uses historical climate indicators to investigate temperature, rainfall, wind speed, and specific humidity.

### 2. Project Objectives

- Explore long-term climate patterns using interactive visualisations.
- Examine seasonal variations in climate indicators.
- Apply Maximum Likelihood Estimation to selected probability distributions.
- Visualise likelihood surfaces and statistical diagnostics.
- Investigate extreme climate values using annual block maxima and GEV models.
- Develop a reproducible and interactive Shiny application.

### 3. Dataset Description

| Item | Description |
|---|---|
| Location | Bangkok, Thailand |
| Period | 1960–2014 |
| Frequency | Daily |
| Number of observations | 20,088 |
| Number of variables | 5 columns, including Date |
| Climate indicators | Temperature, rainfall, wind speed, specific humidity |

**Data source:** TO BE CONFIRMED – insert the original approved data portal and dataset URL.

### 4. Seasonal Classification

The dataset is divided into three seasons:

| Season | Months |
|---|---|
| Southwest Wet | May–October |
| Northeast Dry | November–February |
| Hot | March–April |

### 5. Project Structure

```text
Bangkok_Climate_Project/
│
├── data/
│   ├── bangkok_climate_daily.csv
│   ├── climate_cleaned.csv
│   ├── climate_cleaned.rds
│   ├── annual_maxima.csv
│   ├── southwest_wet.csv
│   ├── northeast_dry.csv
│   └── hot_season.csv
│
├── R/
│   ├── 01_data_preparation.R
│   └── 02_gev_analysis.R
│
├── app/
│   ├── app.R
│   └── app_backup.R
│
├── plots/
│   ├── temperature_timeseries.png
│   ├── humidity_timeseries.png
│   ├── temperature_histogram.png
│   ├── humidity_histogram.png
│   ├── temperature_boxplot.png
│   ├── humidity_boxplot.png
│   └── gev/
│
├── outputs/
│   ├── seasonal_summary.csv
│   ├── gev_model_comparison.csv
│   └── gev_return_levels.csv
│
├── data_dictionary.md
└── README.md
```

### 6. Data Preparation

The data preparation process includes:

1. Importing the original daily climate dataset.
2. Converting the Date variable into the appropriate date format.
3. Sorting observations chronologically.
4. Checking missing values and duplicate observations.
5. Checking the continuity of daily dates.
6. Classifying observations into three seasons.
7. Creating seasonal subsets.
8. Constructing annual block maxima for each climate variable.
9. Generating descriptive statistics and exploratory data visualisations.

### 7. Extreme Value Analysis

Annual block maxima are used to fit Generalized Extreme Value (GEV) distributions for:

- Temperature
- Rainfall
- Wind speed
- Specific humidity

The analysis includes parameter estimation, AIC and BIC calculations, return level estimation, and diagnostic plots.

This is a supplementary extreme-value analysis and does not replace the distribution-fitting requirements of the main MLE application.

### 8. Shiny Application

The Shiny dashboard is organised into four main components:

1. **Data Explorer:** Interactive exploration of climate data.
2. **MLE Engine:** Maximum Likelihood Estimation and parameter estimation.
3. **Likelihood Surfaces:** Visualisation of log-likelihood surfaces.
4. **Inference & Diagnostics:** Fisher Information, standard errors, confidence intervals, and goodness-of-fit diagnostics.

### 9. How to Run the Project

**Requirements:** R and RStudio.

1. Download or clone the project repository.
2. Open `Bangkok_Climate_Project.Rproj` in RStudio, if provided.
3. Install the required R packages if they are not already installed.
4. Run the data preparation script:

```r
source("R/01_data_preparation.R")
```

5. Run the GEV analysis script:

```r
source("R/02_gev_analysis.R")
```

6. Launch the Shiny application using:

```r
shiny::runApp("app")
```

### 10. Reproducibility

All data preparation, analysis scripts, generated outputs, and application files should be maintained in the project repository.

A dependency file such as `renv.lock` should be included to document the R package environment.

### 11. Project Contributors

Add the names and specific contributions of all group members here.

### 12. Acknowledgements and References

Insert the original dataset citation, approved data portal URL, and relevant academic references used in the analysis.

