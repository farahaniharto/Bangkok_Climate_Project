# Bangkok Climate Intelligence: Interactive MLE Dashboard

An interactive Shiny dashboard for exploring daily climate indicators in Bangkok, Thailand, and investigating their distributional characteristics using Maximum Likelihood Estimation (MLE).

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 1  
**Institution:** Universiti Putra Malaysia (UPM)

## Live dashboard

[Open the Shiny application](https://farahaniharto.shinyapps.io/bangkokclimateapp/)

## Project overview

The project analyses four daily climate variables: temperature (`Temp_C`), precipitation (`Rain_mm_day`), wind speed (`Wind_ms`), and specific humidity (`Humidity_g_kg`). The supplied dataset contains 20,088 daily records from 1 January 1960 to 30 December 2014.

The seasonal categories are:
- **Hot:** March–April
- **Southwest Wet:** May–October
- **Northeast Dry:** November–February

For Gamma, Weibull, and Log-Normal rainfall fits, zero-rainfall days are excluded because these distributions have positive support. The 12,133 wet-day observations are used to model rainfall intensity, not the probability of rainfall occurrence.

## Data source

Climate data were obtained through **NASA Giovanni**, using the **Global Land Data Assimilation System (GLDAS) Version 2.0**. These are model-derived estimates, not direct ground-station measurements.

- Study area: Bangkok, Thailand
- Temporal coverage: 1960–2014
- Daily records: 20,088

References: [NASA Giovanni](https://giovanni.gsfc.nasa.gov/giovanni/) · [NASA GES DISC](https://disc.gsfc.nasa.gov/)

## Dashboard features

The Shiny application contains six tabs:
1. **Overview** – study summary and key climate indicators.
2. **Climate Explorer** – interactive exploration of climate data.
3. **Descriptive Analysis** – descriptive summaries and seasonal comparisons.
4. **MLE Engine** – parameter estimation for Gamma, Weibull, Log-Normal, and Normal distributions.
5. **Likelihood Surfaces** – two-dimensional likelihood contours and interactive three-dimensional likelihood surfaces.
6. **Diagnostics** – fitted-distribution and model diagnostic visualisations.

Available distributions depend on the support requirements of the selected variable.

## Repository structure

```text
Bangkok_Climate_Project/
├── R/
│   ├── 01_data_preparation.R
│   ├── 02_gev_analysis.R
│   └── mle_engine_v2.R
├── app/
│   └── app.R
├── data/
│   ├── bangkok_climate_daily.csv
│   ├── climate_cleaned.csv
│   ├── climate_cleaned.rds
│   ├── annual_maxima.csv
│   ├── annual_rain_maxima.csv
│   ├── hot_season.csv
│   ├── northeast_dry.csv
│   └── southwest_wet.csv
├── outputs/
├── plots/
├── archive/
├── data_dictionary.md
├── renv.lock
├── .Rprofile
├── .gitignore
└── Bangkok_Climate_Project.Rproj
```

The `archive/` directory retains earlier application and MLE versions, member working files, and the previous HTML data dictionary for reference. The active dashboard uses `app/app.R` and sources `R/mle_engine_v2.R`.

## Run the dashboard locally

1. Clone the repository and open `Bangkok_Climate_Project.Rproj` in RStudio.
2. Restore the recorded package environment:

```r
install.packages("renv")
renv::restore()
```

3. Run the app from the project root:

```r
shiny::runApp("app")
```

Keep the `data/`, `R/`, and `app/` directories in their repository locations. The application locates `data/climate_cleaned.csv` and `R/mle_engine_v2.R` relative to the project root or app directory.

## Reproducibility notes

- The data dictionary is available in [`data_dictionary.md`](data_dictionary.md).
- Data preparation and GEV analysis scripts are in `R/`.
- The active dashboard MLE engine is `R/mle_engine_v2.R`.
- Daily climate observations may exhibit seasonality and temporal dependence; interpret fitted distributions in the context of the modelling assumptions.

## Team members and contributions

| Member | Name | Main contributions |
|---|---|---|
| Member 1 | Farahani binti Harto | Project coordination; climate data acquisition and preprocessing; seasonal subsets and annual maxima; exploratory data analysis; dataset documentation; initial Shiny application architecture and Overview tab. |
| Member 2 | Cheah Hui Yin | MLE engine development; likelihood and score calculations; parameter estimation and statistical inference. |
| Member 3 | Fam Yvonne | Likelihood-surface visualisations; contour and 3D surface implementation; distribution diagnostics. |

## Project links

- [Live Shiny dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp/)
- [GitHub repository](https://github.com/farahaniharto/Bangkok_Climate_Project)

## Acknowledgements

Climate data were accessed through NASA Giovanni and NASA GES DISC. This project was completed as part of STS3409 – Computational Statistics at Universiti Putra Malaysia.
