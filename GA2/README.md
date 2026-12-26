# Bangkok Climate Intelligence — Group Assignment 2

**Course:** STS3409 — Computational Statistics  
**Assignment:** Group Assignment 2  
**Study area:** Bangkok, Thailand  
**Study period:** 1 January 1960–30 December 2014  
**Dashboard:** [Open Bangkok Climate Intelligence](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)

## Project overview

This project explores long-term daily climate patterns in Bangkok using an interactive Shiny dashboard. It brings together three statistical components: analysis of variance (ANOVA), generalized linear modelling (GLM), and graphical and quantitative outlier detection.

The dashboard is designed for exploratory analysis and statistical interpretation. A flagged observation is not automatically an error: unusual climate values may represent genuine extremes, while influential observations should be investigated in context.

## Dataset

The application uses `data/climate_cleaned.csv`, containing 20,088 daily records from 1 January 1960 to 30 December 2014.

| Variable | Description |
|---|---|
| `Date` | Daily observation date |
| `Temp_C` | Temperature (°C) |
| `Rain_mm_day` | Daily precipitation (mm/day) |
| `Wind_ms` | Wind speed (m/s) |
| `Humidity_g_kg` | Specific humidity (g/kg) |

The data were obtained from NASA Giovanni using GLDAS V2.0 model-derived estimates. They should therefore be interpreted as gridded/model-based estimates rather than direct measurements from a Bangkok weather station. The application derives temporal variables such as year, month, season, and time index for analysis.

## Statistical components

### 1. Analysis of variance (ANOVA)

The ANOVA component supports comparisons of climate variables across seasonal and temporal groups. Interpret the results alongside the relevant assumptions and study design. In particular, daily climate observations are time-ordered and may be autocorrelated; a very small p-value alone does not establish that the independence assumption is satisfied.

### 2. Generalized linear models (GLM)

The GLM component allows users to select a response, predictors, a model family, and a link function. Available model families include Gaussian, Gamma, Poisson, Negative Binomial, and Binomial. The response distribution must be appropriate for the selected family (for example, Gamma responses must be strictly positive, while Poisson and Negative Binomial responses must be non-negative integers). Review coefficient estimates, model-fit measures, and diagnostic plots before drawing conclusions.

### 3. Outlier and influence detection

The outlier component combines:
- Univariate Z-score screening
- Interquartile-range (IQR) screening
- Multivariate Mahalanobis distance
- Regression influence screening using Cook's distance

These methods identify observations for further investigation. They do not, by themselves, justify deleting data. Climate extremes and influential observations should be interpreted using their dates, variables, and scientific context.

## Repository structure

```text
Bangkok_Climate_Project/
├── app.R                         # GA1 application (kept separate)
├── data/
│   └── climate_cleaned.csv       # Daily climate dataset
├── GA2/
│   ├── README.md
│   ├── app/
│   │   └── app.R                 # GA2 Shiny dashboard
│   └── R/
│       ├── data_preparation.R
│       ├── anova_module.R
│       ├── glm_module.R
│       └── outlier_module.R
├── data_dictionary.md
└── renv.lock
```

The GA2 application is separate from the root-level GA1 `app.R`. Run the GA2 app from the repository root using the instructions below.

## Run locally

1. Clone or download this repository.
2. Open the repository as an RStudio Project, or set the working directory to the repository root.
3. Restore the project package environment (recommended):

   ```r
   install.packages("renv")
   renv::restore()
   ```

4. Launch the GA2 dashboard:

   ```r
   shiny::runApp("GA2/app")
   ```

The application expects the repository structure to remain intact, including `data/climate_cleaned.csv` and the four module files in `GA2/R/`. If packages are missing, install the packages reported by the app's startup message.

## Reproducibility and interpretation

- The root-level `renv.lock` records the project's R package environment.
- Keep the dataset and module paths intact when running the dashboard.
- Report the data source and its model-derived nature when presenting findings.
- Distinguish statistical significance from practical or climatological importance.
- Check model assumptions and diagnostics; do not treat automated outlier flags as proof of data error.

## Data source

NASA Giovanni — Global Land Data Assimilation System (GLDAS), Version 2.0. Cite the specific Giovanni/GLDAS product and retrieval details used for the dataset in the accompanying scientific report.
