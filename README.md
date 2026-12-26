# Bangkok Climate Intelligence

A two-part Shiny project developed for **STS3409 — Computational Statistics** at Universiti Putra Malaysia (UPM). The repository contains the original Group Assignment 1 (GA1) MLE dashboard and the separate Group Assignment 2 (GA2) statistical inference and outlier-detection dashboard.

## Applications

### Group Assignment 1 — Interactive MLE Dashboard

[Open GA1 Shiny dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp/)

GA1 explores the distributional characteristics of four daily climate variables in Bangkok using Maximum Likelihood Estimation (MLE), including distribution fitting, likelihood surfaces, and diagnostics.

### Group Assignment 2 — Bangkok Climate Intelligence

[Open GA2 Shiny dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)

GA2 extends the analysis through:
- Analysis of variance (ANOVA) for temporal and seasonal comparisons
- Generalized linear models (GLM)
- Univariate and multivariate outlier detection, including influence diagnostics

See [GA2/README.md](GA2/README.md) for the GA2 dataset description, methods, repository structure, and local setup instructions.

## Dataset

The project uses daily climate indicators for Bangkok, Thailand, covering **1 January 1960 to 30 December 2014** (20,088 records). Variables include temperature (`Temp_C`), precipitation (`Rain_mm_day`), wind speed (`Wind_ms`), and specific humidity (`Humidity_g_kg`).

The climate data were obtained through NASA Giovanni using the Global Land Data Assimilation System (GLDAS) Version 2.0. These are gridded/model-derived estimates rather than direct ground-station measurements.

Seasonal categories used in the analysis:
- **Hot:** March–April
- **Southwest Wet:** May–October
- **Northeast Dry:** November–February

## Repository structure

```text
Bangkok_Climate_Project/
├── app.R                         # GA1 app entry point (legacy/root)
├── app/                          # GA1 Shiny application
├── R/                            # GA1 analysis and MLE modules
├── data/                         # Shared climate dataset and derived data
├── GA2/
│   ├── README.md                 # GA2 documentation
│   ├── app/
│   │   └── app.R                 # GA2 Shiny dashboard
│   └── R/
│       ├── data_preparation.R
│       ├── anova_module.R
│       ├── glm_module.R
│       └── outlier_module.R
├── outputs/
├── plots/
├── archive/
├── data_dictionary.md
├── renv.lock
└── Bangkok_Climate_Project.Rproj
```

The GA1 and GA2 applications are kept separate. The root-level GA1 entry point and GA1 analysis files should not be replaced by GA2 files.

## Run locally

Open `Bangkok_Climate_Project.Rproj` in RStudio and restore the recorded package environment:

```r
install.packages("renv")
renv::restore()
```

Run GA1 from the repository root using its documented entry point. To run GA2 from the repository root:

```r
shiny::runApp("GA2/app")
```

Keep the data and module directories in their repository locations. See [GA2/README.md](GA2/README.md) for more detailed GA2 instructions.

## Reproducibility and interpretation

- The root-level `renv.lock` records the project's R package environment.
- Dataset definitions and variable descriptions are documented in [data_dictionary.md](data_dictionary.md).
- NASA GLDAS values are model-derived estimates; do not describe them as direct station observations.
- Climate data are time-ordered and may exhibit seasonality and temporal dependence. Interpret inferential tests and model diagnostics in light of their assumptions.
- Outlier flags identify observations for investigation and do not automatically imply data errors.

## Project links

- [GA1 live dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp/)
- [GA2 live dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)
- [GitHub repository](https://github.com/farahaniharto/Bangkok_Climate_Project)
