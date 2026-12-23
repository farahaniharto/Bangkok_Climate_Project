# GA2 – Advanced Statistical Inference and Anomaly Detection

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 2  
**Study area:** Bangkok, Thailand

## Project objective

Extend the existing Bangkok Climate Intelligence project with three statistical analysis modules:

1. Hypothesis Testing and ANOVA
2. General Linear Models (GLM)
3. Advanced Outlier Detection

The GA2 work is maintained separately from the completed GA1 application. The GA1 files in the repository root remain unchanged.

## Data

The project reuses the validated daily Bangkok climate dataset from GA1:

- File: `data/climate_cleaned.csv`
- Period: 1 January 1960 to 30 December 2014
- Frequency: Daily
- Variables: `Temp_C`, `Rain_mm_day`, `Wind_ms`, and `Humidity_g_kg`
- Derived grouping variables: `Year`, `Month`, and `Season`

The source and dataset suitability have been confirmed with the course lecturer. The data are model-derived estimates accessed through NASA Giovanni / GLDAS Version 2.0, not direct ground-station measurements.

## Proposed GA2 workspace

```text
GA2/
├── README.md
├── app/
│   └── app.R
├── R/
│   ├── data_preparation.R
│   ├── anova_module.R
│   ├── glm_module.R
│   └── outlier_module.R
├── outputs/
├── plots/
└── report/
```

## Analysis responsibilities

- **Hypothesis Testing & ANOVA:** seasonal and/or decade comparisons, test statistics, degrees of freedom, p-values, post-hoc comparisons, and interpretation.
- **GLM:** justify the response distribution and link function, estimate and interpret coefficients, report model fit, and assess diagnostics.
- **Outlier Detection:** implement and compare suitable methods, including Z-score, IQR, Mahalanobis distance, and Cook's distance where applicable; interpret detected observations in a climate context.

The final implementation and model choices must follow the assignment brief and be supported by diagnostic checks. Do not treat every method as suitable for every variable.

## Reproducibility

- Keep GA1's root-level application and deployment unchanged.
- Build and test the GA2 application independently from `GA2/app/app.R`.
- Record package dependencies and document how to run the GA2 app.
- Keep generated outputs and plots in the GA2 workspace.
- Do not merge GA2 changes into `main` until the team has reviewed and approved the final submission.
