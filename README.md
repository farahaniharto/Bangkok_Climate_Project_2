# Bangkok Climate Intelligence: Seasonal Analysis & Statistical Diagnostics

An interactive Shiny dashboard and statistical analysis project for investigating seasonal climate patterns, analysing temperature differences, and examining temporal characteristics of daily climate indicators in Bangkok, Thailand.

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 2  
**Institution:** Universiti Putra Malaysia (UPM)

## Live dashboard

[Open the Shiny application](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)

## Project overview

This project analyses daily climate observations in Bangkok, Thailand, focusing on seasonal temperature patterns and statistical relationships among climate indicators.

The dataset contains four climate variables:

- **Temperature** (`Temp_C`)
- **Precipitation** (`Rain_mm_day`)
- **Wind speed** (`Wind_ms`)
- **Specific humidity** (`Humidity_g_kg`)

The dataset consists of 20,088 daily records covering 1 January 1960 to 30 December 2014.

The seasonal categories are:

- **Hot:** March–April
- **Southwest Wet:** May–October
- **Northeast Dry:** November–February

The analysis applies statistical methods to investigate seasonal differences, model climate-related relationships, identify unusual observations, and examine temporal patterns in the data.

## Data source

Climate data were obtained through **NASA Giovanni**, using the **Global Land Data Assimilation System (GLDAS) Version 2.0**. These are model-derived estimates rather than direct ground-station measurements.

- Study area: Bangkok, Thailand
- Temporal coverage: 1960–2014
- Daily records: 20,088

References: [NASA Giovanni](https://giovanni.gsfc.nasa.gov/giovanni/) · [NASA GES DISC](https://disc.gsfc.nasa.gov/)

## Statistical analysis and dashboard features

The project includes the following statistical analyses:

1. **Analysis of Variance (ANOVA)** – examines differences in temperature across seasonal categories.
2. **Generalized Linear Models (GLM)** – investigates relationships between climate variables using an appropriate modelling framework.
3. **Outlier Analysis** – identifies and examines unusual observations in the climate dataset.
4. **Temporal Diagnostics** – investigates temporal patterns, autocorrelation, residual behaviour, and seasonal characteristics.

The Shiny application provides an interactive interface for exploring the analysis results and their corresponding visualisations.

## Repository structure

```text
Bangkok_Climate_Project_2/
├── app.R
├── README.md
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
│   ├── Statistical analysis results
│   ├── Diagnostic reports
│   └── Saved analysis objects
└── plots/
    └── Statistical and diagnostic visualisations
```

The main Shiny application is `app.R`, located in the repository root. Supporting statistical modules and analysis scripts are stored in `R/`, while the cleaned dataset is located in `data/`. Generated analysis results and visualisations are organised in `outputs/` and `plots/`, respectively.

## Run the dashboard locally

1. Clone the repository:

```bash
git clone https://github.com/farahaniharto/Bangkok_Climate_Project_2.git
```

2. Open the project directory in RStudio.

3. Install the required packages if they are not already installed.

4. Run the application from the project root:

```r
shiny::runApp()
```

Ensure that the `data/`, `R/`, `outputs/`, and `plots/` directories remain in their respective repository locations.

## Reproducibility notes

- The cleaned dataset is provided in `data/climate_cleaned.csv`.
- Data preparation and statistical analysis scripts are available in `R/`.
- Generated statistical results and reports are stored in `outputs/`.
- Diagnostic plots and visualisations are stored in `plots/`.
- Daily climate observations may exhibit seasonality and temporal dependence. These characteristics should be considered when interpreting statistical results and model diagnostics.

## Project links

- [Live Shiny dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)
- [GitHub repository](https://github.com/farahaniharto/Bangkok_Climate_Project_2)

## Acknowledgements

Climate data were accessed through NASA Giovanni and NASA GES DISC. This project was completed as part of STS3409 – Computational Statistics at Universiti Putra Malaysia.
