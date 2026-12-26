suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})


# ------------------------------------------------------------
# 1. LOAD AND PREPARE DATA
# ------------------------------------------------------------

source("R/data_preparation.R")

climate_data <- load_ga2_data() %>%
  arrange(Date)

cat("Dataset loaded successfully.\n")
cat("Daily observations:", nrow(climate_data), "\n")


# ------------------------------------------------------------
# 2. CREATE OUTPUT DIRECTORIES
# ------------------------------------------------------------

dir.create(
  "outputs",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "plots",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 3. DAILY SEASONAL MODEL
# Model: Temp_C ~ Season
# ------------------------------------------------------------

daily_model <- lm(
  Temp_C ~ Season,
  data = climate_data
)

daily_residuals <- residuals(daily_model)

daily_ljung_30 <- Box.test(
  daily_residuals,
  lag = 30,
  type = "Ljung-Box",
  fitdf = 2
)

daily_ljung_60 <- Box.test(
  daily_residuals,
  lag = 60,
  type = "Ljung-Box",
  fitdf = 2
)


# ------------------------------------------------------------
# 4. DAILY RESIDUAL ACF
# ------------------------------------------------------------

png(
  "plots/daily_residual_acf.png",
  width = 1200,
  height = 800,
  res = 120
)

acf(
  daily_residuals,
  lag.max = 60,
  main = "ACF of Daily Seasonal Model Residuals"
)

dev.off()


# ------------------------------------------------------------
# 5. PREPARE ANNUAL TEMPERATURE DATA
# ------------------------------------------------------------

annual_data <- climate_data %>%
  group_by(Year) %>%
  summarise(
    mean_temp = mean(Temp_C, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Year)


# ------------------------------------------------------------
# 6. ANNUAL TEMPERATURE TREND MODEL
# Model: Annual mean temperature ~ Year
# ------------------------------------------------------------

annual_model <- lm(
  mean_temp ~ Year,
  data = annual_data
)

annual_residuals <- residuals(annual_model)

annual_durbin_watson <- sum(
  diff(annual_residuals)^2
) / sum(annual_residuals^2)

annual_ljung_10 <- Box.test(
  annual_residuals,
  lag = 10,
  type = "Ljung-Box",
  fitdf = 1
)

annual_ljung_15 <- Box.test(
  annual_residuals,
  lag = 15,
  type = "Ljung-Box",
  fitdf = 1
)


# ------------------------------------------------------------
# 7. ANNUAL TREND RESIDUAL ACF
# ------------------------------------------------------------

png(
  "plots/annual_residual_acf.png",
  width = 1200,
  height = 800,
  res = 120
)

acf(
  annual_residuals,
  lag.max = 15,
  main = "ACF of Annual Temperature Trend Residuals"
)

dev.off()


# ------------------------------------------------------------
# 8. ANNUAL TREND RESIDUAL DIAGNOSTIC PLOTS
# ------------------------------------------------------------

annual_diagnostic_data <- data.frame(
  Year = annual_data$Year,
  Fitted = fitted(annual_model),
  Residuals = annual_residuals
)

p_residual_fitted <- ggplot(
  annual_diagnostic_data,
  aes(x = Fitted, y = Residuals)
) +
  geom_point() +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Annual Trend: Residuals vs Fitted",
    x = "Fitted Annual Mean Temperature (°C)",
    y = "Residuals"
  ) +
  theme_minimal()

p_residual_time <- ggplot(
  annual_diagnostic_data,
  aes(x = Year, y = Residuals)
) +
  geom_point() +
  geom_line(alpha = 0.5) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Annual Trend: Residuals over Time",
    x = "Year",
    y = "Residuals"
  ) +
  theme_minimal()

ggsave(
  "plots/annual_residuals_vs_fitted.png",
  p_residual_fitted,
  width = 9,
  height = 6,
  dpi = 120
)

ggsave(
  "plots/annual_residuals_over_time.png",
  p_residual_time,
  width = 9,
  height = 6,
  dpi = 120
)


# ------------------------------------------------------------
# 9. PREPARE ANNUAL SEASONAL DATA
# ------------------------------------------------------------

annual_season_data <- climate_data %>%
  group_by(Year, Season) %>%
  summarise(
    mean_temp = mean(Temp_C, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Season, Year)


# ------------------------------------------------------------
# 10. SEASONAL AUTOCORRELATION BEFORE DETRENDING
# ------------------------------------------------------------

seasonal_raw_tests <- annual_season_data %>%
  group_by(Season) %>%
  group_modify(~ {
    
    test <- Box.test(
      .x$mean_temp - mean(.x$mean_temp),
      lag = 10,
      type = "Ljung-Box"
    )
    
    data.frame(
      statistic = unname(test$statistic),
      p_value = test$p.value
    )
  }) %>%
  ungroup()


# ------------------------------------------------------------
# 11. SEASONAL LINEAR TREND AND DETRENDED RESIDUALS
# ------------------------------------------------------------

seasonal_models <- annual_season_data %>%
  group_by(Season) %>%
  group_split()

seasonal_results <- lapply(
  seasonal_models,
  function(season_data) {
    
    season_name <- as.character(
      unique(season_data$Season)
    )
    
    model <- lm(
      mean_temp ~ Year,
      data = season_data
    )
    
    residual_values <- residuals(model)
    
    test <- Box.test(
      residual_values,
      lag = 10,
      type = "Ljung-Box",
      fitdf = 1
    )
    
    data.frame(
      Season = season_name,
      slope = unname(coef(model)["Year"]),
      Ljung_Box_statistic = unname(test$statistic),
      p_value = test$p.value
    )
  }
)

seasonal_trend_tests <- bind_rows(
  seasonal_results
) %>%
  mutate(
    Season = factor(
      Season,
      levels = levels(climate_data$Season)
    )
  ) %>%
  arrange(Season)


# ------------------------------------------------------------
# 12. DETRENDED SEASONAL ACF PLOTS
# ------------------------------------------------------------

for (season_data in seasonal_models) {
  
  season_name <- as.character(
    unique(season_data$Season)
  )
  
  model <- lm(
    mean_temp ~ Year,
    data = season_data
  )
  
  residual_values <- residuals(model)
  
  filename <- paste0(
    "plots/detrended_acf_",
    gsub(" ", "_", season_name),
    ".png"
  )
  
  png(
    filename,
    width = 1200,
    height = 800,
    res = 120
  )
  
  acf(
    residual_values,
    lag.max = 15,
    main = paste(
      "Detrended Residual ACF -",
      season_name
    )
  )
  
  dev.off()
}


# ------------------------------------------------------------
# 13. SAVE DIAGNOSTIC TABLES
# ------------------------------------------------------------

write.csv(
  seasonal_raw_tests,
  "outputs/annual_seasonal_raw_acf_tests.csv",
  row.names = FALSE
)

write.csv(
  seasonal_trend_tests,
  "outputs/detrended_seasonal_diagnostics.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# 14. DISPLAY RESULTS
# ------------------------------------------------------------

cat("\n============================================\n")
cat("GA2 TEMPORAL DEPENDENCE DIAGNOSTICS\n")
cat("============================================\n")


cat("\n1. DAILY SEASONAL MODEL\n")
print(summary(daily_model))

cat("\nDaily Ljung-Box Test: Lag 30\n")
print(daily_ljung_30)

cat("\nDaily Ljung-Box Test: Lag 60\n")
print(daily_ljung_60)


cat("\n2. ANNUAL TEMPERATURE TREND MODEL\n")
print(summary(annual_model))

cat("\nDurbin-Watson Statistic\n")
print(annual_durbin_watson)

cat("\nAnnual Ljung-Box Test: Lag 10\n")
print(annual_ljung_10)

cat("\nAnnual Ljung-Box Test: Lag 15\n")
print(annual_ljung_15)


cat("\n3. ANNUAL SEASONAL AUTOCORRELATION\n")
print(seasonal_raw_tests)


cat("\n4. DETRENDED SEASONAL AUTOCORRELATION\n")
print(seasonal_trend_tests)


# ------------------------------------------------------------
# 15. SAVE ALL RESULTS
# ------------------------------------------------------------

diagnostic_results <- list(
  daily_model = daily_model,
  daily_ljung_30 = daily_ljung_30,
  daily_ljung_60 = daily_ljung_60,
  annual_data = annual_data,
  annual_model = annual_model,
  durbin_watson = annual_durbin_watson,
  annual_ljung_10 = annual_ljung_10,
  annual_ljung_15 = annual_ljung_15,
  annual_season_data = annual_season_data,
  seasonal_raw_tests = seasonal_raw_tests,
  seasonal_trend_tests = seasonal_trend_tests
)

saveRDS(
  diagnostic_results,
  "outputs/temporal_diagnostics_results.rds"
)


# ------------------------------------------------------------
# 16. GENERATE TEXT REPORT
# ------------------------------------------------------------

diagnostic_report <- capture.output({
  
  cat("GA2 TEMPORAL DEPENDENCE DIAGNOSTICS\n")
  cat("Bangkok Climate Dataset (1960-2014)\n\n")
  
  cat("1. DAILY SEASONAL MODEL\n")
  print(summary(daily_model))
  
  cat("\nDaily Ljung-Box Test: Lag 30\n")
  print(daily_ljung_30)
  
  cat("\nDaily Ljung-Box Test: Lag 60\n")
  print(daily_ljung_60)
  
  cat("\n\n2. ANNUAL TEMPERATURE TREND MODEL\n")
  print(summary(annual_model))
  
  cat("\nDurbin-Watson Statistic\n")
  print(annual_durbin_watson)
  
  cat("\nAnnual Ljung-Box Test: Lag 10\n")
  print(annual_ljung_10)
  
  cat("\nAnnual Ljung-Box Test: Lag 15\n")
  print(annual_ljung_15)
  
  cat("\n\n3. ANNUAL SEASONAL AUTOCORRELATION\n")
  print(seasonal_raw_tests)
  
  cat("\n\n4. DETRENDED SEASONAL AUTOCORRELATION\n")
  print(seasonal_trend_tests)
  
  cat("\n\nEND OF REPORT\n")
})

writeLines(
  diagnostic_report,
  "outputs/temporal_diagnostics_report.txt"
)


# ------------------------------------------------------------
# 17. COMPLETION MESSAGE
# ------------------------------------------------------------

cat("\n============================================\n")
cat("TEMPORAL DIAGNOSTICS COMPLETED SUCCESSFULLY\n")
cat("============================================\n")

cat("Reports and tables saved in outputs/.\n")
cat("Diagnostic plots saved in plots/.\n")
