# Interactive Maximum Likelihood Estimation for Bangkok Climate Indicators

An interactive Shiny dashboard for exploring daily climate indicators in Bangkok, Thailand, and investigating their distributional characteristics using Maximum Likelihood Estimation (MLE).

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 1 (SCL)  
**Institution:** Universiti Putra Malaysia (UPM)

## Live Dashboard

**Shiny application:** https://farahaniharto.shinyapps.io/bangkokclimateapp/

## Project Overview

This project applies statistical computing and Maximum Likelihood Estimation to historical climate observations for Bangkok, Thailand. The dashboard brings together climate data exploration, distribution fitting, likelihood visualisation, and model diagnostics in one interactive application.

The analysis covers four climate variables:

- Daily temperature (`Temp_C`)
- Daily precipitation (`Rain_mm_day`)
- Wind speed (`Wind_ms`)
- Specific humidity (`Humidity_g_kg`)

The dataset contains **20,088 daily records** covering **1 January 1960 to 30 December 2014**. The analysis also considers three seasonal groups:

- Hot Season: March–April
- Southwest Wet Season: May–October
- Northeast Dry Season: November–February

For rainfall distribution fitting, zero-rainfall days are excluded when fitting positive-support distributions such as Gamma and Weibull. This leaves **12,133 wet-day observations**; these fitted distributions describe rainfall intensity on wet days, not the probability of rainfall occurrence.

## Data Source

The climate data were obtained from **NASA Giovanni**, using the **Global Land Data Assimilation System (GLDAS) Version 2.0**.

- **Study area:** Bangkok, Thailand
- **Spatial bounding box:** 100.32°E–100.94°E, 13.49°N–13.96°N
- **Temporal coverage:** 1960–2014
- **Number of daily records:** 20,088
- **Variables:** Temperature, precipitation, wind speed, and specific humidity

The original data and processed datasets are stored in the `data/` directory. Refer to the data dictionary and preparation scripts for variable descriptions and processing details.

- [NASA Giovanni](https://giovanni.gsfc.nasa.gov/giovanni/)
- [NASA GES DISC](https://disc.gsfc.nasa.gov/)

## Dashboard Features

1. **Overview** – Summary of the study and key climate indicators.
2. **Climate Explorer** – Interactive exploration of climate time series and distributions.
3. **Descriptive Analysis** – Descriptive summaries and seasonal comparisons.
4. **MLE Engine** – Parameter estimation for supported probability distributions.
5. **Likelihood Surfaces** – Two-dimensional likelihood contours and interactive three-dimensional likelihood surfaces around the MLE.
6. **Diagnostics** – Model assessment using fitted distributions and diagnostic visualisations.

Available distributions and outputs depend on the selected climate variable and the support requirements of each distribution.

## Repository Structure

```text
Bangkok_Climate_Project/
├── data/
│   ├── bangkok_climate_daily.csv
│   ├── climate_cleaned.csv
│   ├── climate_cleaned.rds
│   ├── hot_season.csv
│   ├── northeast_dry.csv
│   ├── southwest_wet.csv
│   ├── annual_maxima.csv
│   └── annual_rain_maxima.csv
├── R/
│   ├── 01_data_preparation.R
│   ├── 02_gev_analysis.R
│   ├── 03_mle_analysis.R
│   ├── mle_engine.R
│   ├── mle_engine_original.R
│   ├── mle_engine_v2.R
│   └── data_dictionary.html
├── app/
│   ├── app.R
│   ├── app_backup.R
│   └── app_old.R
├── deploy/
│   └── BangkokClimateApp/
│       ├── app.R
│       ├── data/
│       │   └── climate_cleaned.csv
│       └── R/
│           └── mle_engine_v2.R
├── plots/
├── outputs/
├── report/
│   └── scientific_report.Rmd
├── README.md
├── data_dictionary.md
├── renv.lock
└── Bangkok_Climate_Project.Rproj
```

## Run the Dashboard Locally

### 1. Clone or download the repository

```bash
git clone https://github.com/farahaniharto/Bangkok_Climate_Project.git
```

Open `Bangkok_Climate_Project.Rproj` in RStudio so that the project root is used as the working directory.

### 2. Restore the R package environment

The project includes an `renv.lock` file to record package versions. In the RStudio Console, run:

```r
install.packages("renv")
renv::restore()
```

### 3. Run the application

From the project root, run:

```r
shiny::runApp("app")
```

## Reproducibility Notes

- Run the application from the project root using the `.Rproj` file.
- Keep the `data/`, `R/`, and `app/` directories in their repository locations so relative file paths resolve correctly.
- Use `renv::restore()` to recreate the package environment recorded in `renv.lock`.
- The rainfall Gamma/Weibull positive-support fits use wet-day observations only (`Rain_mm_day > 0`).
- Daily climate observations may exhibit seasonality and temporal dependence. Interpret distributional results in the context of the modelling assumptions and the relevant seasonal or annual analysis.

## Team Members and Contributions

Replace the placeholders below with the final member names and confirm that the descriptions match the team's actual contributions.

| Member | Name | Main Contributions |
|---|---|---|
| Member 1 | [Name] | Project coordination; climate data acquisition and preprocessing; seasonal subsets and annual maxima; exploratory data analysis; dataset documentation; initial Shiny application architecture and Overview tab. |
| Member 2 | [Name] | MLE engine development; likelihood and score calculations; parameter estimation and statistical inference. |
| Member 3 | [Name] | Likelihood surface visualisations; contour and 3D surface implementation; distribution diagnostics. |
| Member 4 | [Name / N/A] | [Add actual assigned tasks and contributions, or remove this row if the group has three members.] |

## Project Deliverables

- **Live Shiny dashboard:** https://farahaniharto.shinyapps.io/bangkokclimateapp/
- **GitHub repository:** https://github.com/farahaniharto/Bangkok_Climate_Project
- **Scientific report:** see the `report/` directory.

## Acknowledgements

Climate data were accessed through NASA Giovanni and NASA GES DISC. This project was completed as part of STS3409 – Computational Statistics at Universiti Putra Malaysia.
