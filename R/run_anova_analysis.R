# 1. Load required packages
required_packages <- c("dplyr", "ggplot2", "afex", "readr")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace,
          logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Please install these packages first: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(dplyr)
library(ggplot2)
library(afex)
library(readr)

# 2. Load data and analysis functions
source("R/data_preparation.R")
source("R/anova_module.R")

# 3. Create output directories
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
dir.create("plots", showWarnings = FALSE, recursive = TRUE)

# ============================================================
# A. SEASONAL TEMPERATURE ANALYSIS
# ============================================================

# A1. Descriptive statistics
season_summary <- summarise_climate_groups(
  climate_ga2,
  response = "Temp_C",
  group = "Season"
)

print(season_summary)

write_csv(
  season_summary,
  "outputs/season_temperature_summary.csv"
)

# A2. Exploratory one-way ANOVA
daily_anova <- run_oneway_anova(
  climate_ga2,
  response = "Temp_C",
  group = "Season"
)

print(daily_anova$anova_table)
print(daily_anova$bartlett)

# A3. Prepare annual seasonal means
annual_season_temp <- prepare_annual_season_data(
  climate_ga2
)

# A4. Repeated-measures ANOVA
season_rm <- run_season_rm_anova(
  annual_season_temp
)

print(summary(season_rm))

# A5. Pairwise paired t-tests
season_posthoc <- run_season_posthoc(
  annual_season_temp
)

print(season_posthoc)

# A6. Seasonal temperature plot
p_season <- plot_season_temperature(
  climate_ga2
)

ggsave(
  "plots/season_temperature_boxplot.png",
  p_season,
  width = 9,
  height = 6,
  dpi = 300
)

# ============================================================
# B. DECADE TEMPERATURE ANALYSIS
# ============================================================

# B1. Calculate annual means and decade groups
decade_data <- prepare_decade_data(
  climate_ga2
)

# B2. Descriptive statistics
decade_summary <- summarise_decade_temperature(
  decade_data
)

print(decade_summary)

write_csv(
  decade_summary,
  "outputs/decade_temperature_summary.csv"
)

# B3. Welch's ANOVA
decade_anova <- run_decade_welch_anova(
  decade_data
)

print(decade_anova)

# B4. Pairwise comparisons
decade_posthoc <- run_decade_posthoc(
  decade_data
)

print(decade_posthoc)

# B5. Decade temperature plot
p_decade <- plot_decade_temperature(
  decade_data
)

ggsave(
  "plots/decade_temperature.png",
  p_decade,
  width = 9,
  height = 6,
  dpi = 300
)

# ============================================================
# C. LONG-TERM TEMPERATURE TREND
# ============================================================

trend_results <- analyse_temperature_trend(
  climate_ga2
)

print(summary(trend_results$model))
print(trend_results$correlation)

p_trend <- plot_annual_temperature_trend(
  trend_results$data
)

ggsave(
  "plots/annual_temperature_trend.png",
  p_trend,
  width = 9,
  height = 6,
  dpi = 300
)

# ============================================================
# D. SAVE ANALYSIS RESULTS
# ============================================================

anova_results <- list(
  season_summary = season_summary,
  daily_anova = daily_anova,
  annual_season_data = annual_season_temp,
  season_rm_anova = season_rm,
  season_posthoc = season_posthoc,
  decade_data = decade_data,
  decade_summary = decade_summary,
  decade_anova = decade_anova,
  decade_posthoc = decade_posthoc,
  trend_results = trend_results
)

saveRDS(
  anova_results,
  "outputs/anova_results.rds"
)

# Save readable statistical output
capture.output(
  {
    cat("GA2 ANOVA ANALYSIS RESULTS\n\n")
    
    cat("\n1. SEASON DESCRIPTIVE STATISTICS\n")
    print(season_summary)
    
    cat("\n2. DAILY ONE-WAY ANOVA\n")
    print(daily_anova$anova_table)
    
    cat("\n3. BARTLETT TEST\n")
    print(daily_anova$bartlett)
    
    cat("\n4. REPEATED-MEASURES ANOVA\n")
    print(summary(season_rm))
    
    cat("\n5. SEASON PAIRWISE COMPARISONS\n")
    print(season_posthoc)
    
    cat("\n6. DECADE DESCRIPTIVE STATISTICS\n")
    print(decade_summary)
    
    cat("\n7. DECADE WELCH ANOVA\n")
    print(decade_anova)
    
    cat("\n8. DECADE PAIRWISE COMPARISONS\n")
    print(decade_posthoc)
    
    cat("\n9. ANNUAL TEMPERATURE TREND\n")
    print(summary(trend_results$model))
    print(trend_results$correlation)
  },
  file = "outputs/anova_analysis_report.txt"
)

cat("\nANOVA ANALYSIS COMPLETED.\n")
cat("Results saved in outputs/.\n")
cat("Plots saved in plots/.\n")
