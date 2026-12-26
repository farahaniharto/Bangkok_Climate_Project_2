# Bangkok Climate Intelligence — STS3409 Group Assignment 2

An interactive Shiny application and reproducible statistical analysis of long-term daily climate data for Bangkok, Thailand.

## Live dashboard

[Open Bangkok Climate Intelligence](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)

## Project overview

This repository contains the complete standalone project: the Shiny application, reusable R modules, analysis scripts, cleaned dataset, statistical outputs, and generated figures.

The dashboard contains three analytical components:

1. **Hypothesis Testing and ANOVA** — seasonal and temporal comparisons.
2. **Generalized Linear Models (GLM)** — model fitting, coefficient summaries, and diagnostics.
3. **Advanced Outlier Detection** — univariate and multivariate anomaly screening and influence diagnostics.

## Dataset

Daily Bangkok climate data from 1 January 1960 to 30 December 2014, comprising 20,088 observations. Variables include daily mean temperature (`Temp_C`), daily rainfall (`Rain_mm_day`), wind speed (`Wind_ms`), and specific humidity (`Humidity_g_kg`).

The data were obtained through NASA Giovanni using the GLDAS V2.0 product. These are model-derived estimates, not direct ground-station observations. The cleaned dataset is stored in `data/climate_cleaned.csv`.

## Repository structure

```text
Bangkok_Climate_Project_2/
├── README.md
├── app.R
├── data/
│   └── climate_cleaned.csv
├── R/
│   ├── data_preparation.R
│   ├── anova_module.R
│   ├── glm_module.R
│   ├── outlier_module.R
│   ├── run_anova_analysis.R
│   └── run_temporal_diagnostics.R
├── outputs/
└── plots/
```

## Run the Shiny application

Open this repository as the working directory in RStudio, then run:

```r
shiny::runApp()
```

The application expects `data/` and `R/` to remain in the repository root alongside `app.R`.

## Reproduce the statistical analyses

From the repository root, run either script in R:

```r
source("R/run_anova_analysis.R")
source("R/run_temporal_diagnostics.R")
```

The scripts save generated tables and reports in `outputs/`, and figures in `plots/`.

## Outputs and interpretation

The `outputs/` directory contains exported descriptive summaries, ANOVA results, and temporal diagnostic reports. The `plots/` directory contains seasonal, decade, trend, and autocorrelation visualisations. Existing outputs are retained as project artefacts; rerunning the analysis scripts may regenerate them.

Statistical outlier flags identify observations for investigation and do not automatically indicate data errors. Daily climate observations may exhibit temporal dependence and unequal variances, which should be considered when interpreting inferential results.

## Reproducibility

Install the R packages required by the app and analysis scripts before running them. A project dependency lockfile (`renv.lock`) will be added after the final package environment is confirmed.
