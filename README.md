# Bangkok Climate Intelligence: Seasonal Analysis & Statistical Diagnostics

An interactive Shiny dashboard for analysing daily climate indicators in Bangkok, Thailand, with a focus on seasonal and decadal temperature patterns, hypothesis testing, generalized linear models, and outlier detection.

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 2  
**Institution:** Universiti Putra Malaysia (UPM)

## Live dashboard

[Open the Shiny application](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)

## Project overview

This project investigates historical climate patterns in Bangkok, Thailand, using daily climate observations obtained from the Global Land Data Assimilation System (GLDAS).

The analysis focuses on four climate indicators:

- **Temperature** (`Temp_C`)
- **Precipitation** (`Rain_mm_day`)
- **Wind speed** (`Wind_ms`)
- **Specific humidity** (`Humidity_g_kg`)

The dataset contains 20,088 daily records covering 1 January 1960 to 30 December 2014.

The analysis considers seasonal and decadal groupings to investigate climate variability and identify statistically significant differences and unusual observations.

The seasonal categories are:

- **Hot:** March–April
- **Southwest Wet:** May–October
- **Northeast Dry:** November–February

## Data source

Climate data were obtained through **NASA Giovanni**, using the **Global Land Data Assimilation System (GLDAS) Version 2.0**. These are model-derived estimates rather than direct ground-station measurements.

- Study area: Bangkok, Thailand
- Temporal coverage: 1960–2014
- Daily records: 20,088

References: [NASA Giovanni](https://giovanni.gsfc.nasa.gov/giovanni/) · [NASA GES DISC](https://disc.gsfc.nasa.gov/)

## Statistical analysis

The project consists of three main statistical components:

1. **Hypothesis Testing and ANOVA**
   - Data preparation and seasonal/decadal grouping.
   - t-tests and one-way/two-way ANOVA.
   - Comparisons of means across seasons and decades.
   - Test statistics, degrees of freedom, p-values, and post-hoc comparisons.

2. **Generalized Linear Models (GLM)**
   - GLM modelling using appropriate distribution families and link functions.
   - Estimation and interpretation of model coefficients.
   - Standard errors, p-values, AIC/BIC, and model diagnostics.
   - Diagnostic visualisations including residuals versus fitted values, Q-Q plots, and scale-location plots.

3. **Outlier Detection and Climatological Context**
   - Univariate outlier detection using Z-scores and the IQR method.
   - Multivariate outlier detection using Mahalanobis distance and Cook's distance.
   - Interactive visualisations of detected anomalies.
   - Examination of flagged observations in relation to historical extreme climate events.

## Dashboard features

The Shiny application consists of three main tabs:

1. **Hypothesis Testing & ANOVA Engine** – interactive hypothesis testing and comparisons across seasonal and decadal groups.
2. **General Linear Models (GLM)** – model fitting, coefficient summaries, statistical inference, and diagnostic plots.
3. **Advanced Outlier Detection & Publication Graphics** – univariate and multivariate outlier detection with interactive visualisations.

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
│   ├── Statistical analysis results
│   ├── Diagnostic reports
│   └── Saved analysis objects
└── plots/
    └── Statistical and diagnostic visualisations
```

The main Shiny application is `app.R`, located in the repository root. Supporting data preparation, statistical analysis, and module scripts are stored in `R/`. The cleaned dataset is located in `data/`, while generated results and visualisations are organised in `outputs/` and `plots/`, respectively.

## Run the dashboard locally

1. Clone the repository:

```bash
git clone https://github.com/farahaniharto/Bangkok_Climate_Project_2.git
```

2. Open the project directory in RStudio.

3. Install the required R packages if they are not already installed.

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
- Statistical interpretation should account for potential non-normality, autocorrelation, and multiple-testing considerations in historical climate observations.

## Team members and contributions

| Member | Role | Main contributions |
|---|---|---|
| Farahani binti Harto | Data, Hypothesis Testing & Deploy Lead | Bangkok GLDAS dataset preparation, seasonal and decadal grouping, data checks, t-tests, one-way and two-way ANOVA, hypothesis testing, Shiny Tab 1 development, GitHub repository management, deployment, and final ZIP assembly. |
| Cheah Hui Yin | Statistical Modeling & GLM Lead | GLM engine development, distribution family and link function selection, coefficient estimation, statistical inference, model fit evaluation, and GLM diagnostic visualisations. |
| Fam Yvonne | Outlier Analytics, Graphics & Compilation Lead | Univariate and multivariate outlier detection, interactive visualisations, publication graphics, climatological interpretation of anomalies, and final LaTeX report compilation. |

## Report structure

The group report is organised into the following sections:

- **Section 1 – Data & Hypothesis Testing / ANOVA:** Farahani binti Harto.
- **Section 2 – General Linear Models (GLM):** Cheah Hui Yin.
- **Section 3 – Outlier Detection & Climatological Context:** Fam Yvonne.
- **Section 4 – Peer Review Evaluation & Marking Matrix:** All members, compiled by Fam Yvonne.

## Project links

- [Live Shiny dashboard](https://farahaniharto.shinyapps.io/bangkokclimateapp2/)
- [GitHub repository](https://github.com/farahaniharto/Bangkok_Climate_Project_2)

## Acknowledgements

Climate data were accessed through NASA Giovanni and NASA GES DISC. This project was completed as part of STS3409 – Computational Statistics at Universiti Putra Malaysia.
