suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})


# ------------------------------------------------------------
# 1. DESCRIPTIVE SUMMARY BY CLIMATE GROUP
# ------------------------------------------------------------

summarise_climate_groups <- function(
    data,
    response = "Temp_C",
    group = "Season"
) {
  
  data %>%
    group_by(.data[[group]]) %>%
    summarise(
      n = sum(!is.na(.data[[response]])),
      mean = mean(.data[[response]], na.rm = TRUE),
      sd = stats::sd(.data[[response]], na.rm = TRUE),
      median = median(.data[[response]], na.rm = TRUE),
      minimum = min(.data[[response]], na.rm = TRUE),
      maximum = max(.data[[response]], na.rm = TRUE),
      .groups = "drop"
    )
}


# ------------------------------------------------------------
# 2. EXPLORATORY ONE-WAY ANOVA
# ------------------------------------------------------------

run_oneway_anova <- function(
    data,
    response,
    group = "Season"
) {
  
  formula <- stats::as.formula(
    paste(response, "~", group)
  )
  
  fit <- stats::aov(formula, data = data)
  
  residuals_model <- stats::residuals(fit)
  
  shapiro_result <- NULL
  
  if (length(residuals_model) >= 3 &&
      length(residuals_model) <= 5000) {
    shapiro_result <- stats::shapiro.test(residuals_model)
  }
  
  bartlett_result <- stats::bartlett.test(
    formula,
    data = data
  )
  
  tukey_result <- stats::TukeyHSD(fit)
  
  list(
    data = data,
    fit = fit,
    anova_table = summary(fit),
    group_summary = summarise_climate_groups(
      data, response, group
    ),
    shapiro = shapiro_result,
    bartlett = bartlett_result,
    tukey = tukey_result
  )
}


# ------------------------------------------------------------
# 3. PREPARE ANNUAL SEASONAL DATA
# ------------------------------------------------------------

prepare_annual_season_data <- function(data) {
  
  data %>%
    group_by(Year, Season) %>%
    summarise(
      mean_temp = mean(Temp_C, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(Year, Season)
}


# ------------------------------------------------------------
# 4. REPEATED-MEASURES ANOVA
# ------------------------------------------------------------

run_season_rm_anova <- function(annual_data) {
  
  if (!requireNamespace("afex", quietly = TRUE)) {
    stop("Please install the afex package first.")
  }
  
  afex::aov_ez(
    id = "Year",
    dv = "mean_temp",
    within = "Season",
    data = annual_data,
    type = 3,
    anova_table = list(
      correction = "GG",
      es = "pes"
    )
  )
}


# ------------------------------------------------------------
# 5. SEASONAL POST-HOC TEST
# Paired t-tests with Holm adjustment
# ------------------------------------------------------------

run_season_posthoc <- function(annual_data) {
  
  annual_data <- annual_data %>%
    arrange(Year, Season)
  
  stats::pairwise.t.test(
    x = annual_data$mean_temp,
    g = annual_data$Season,
    paired = TRUE,
    p.adjust.method = "holm"
  )
}


# ------------------------------------------------------------
# 6. PREPARE DECADE DATA
# ------------------------------------------------------------

prepare_decade_data <- function(data) {
  
  data %>%
    group_by(Year) %>%
    summarise(
      mean_temp = mean(Temp_C, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      Decade = paste0((Year %/% 10) * 10, "s"),
      Decade = factor(
        Decade,
        levels = paste0(seq(1960, 2010, 10), "s")
      )
    ) %>%
    arrange(Year)
}


# ------------------------------------------------------------
# 7. DECADE DESCRIPTIVE SUMMARY
# ------------------------------------------------------------

summarise_decade_temperature <- function(decade_data) {
  
  decade_data %>%
    rename(annual_mean = mean_temp) %>%
    group_by(Decade) %>%
    summarise(
      n = sum(!is.na(annual_mean)),
      mean_temp = mean(annual_mean, na.rm = TRUE),
      sd_temp = stats::sd(annual_mean, na.rm = TRUE),
      median_temp = stats::median(
        annual_mean, na.rm = TRUE
      ),
      .groups = "drop"
    )
}


# ------------------------------------------------------------
# 8. WELCH'S ONE-WAY ANOVA
# ------------------------------------------------------------

run_decade_welch_anova <- function(decade_data) {
  
  stats::oneway.test(
    mean_temp ~ Decade,
    data = decade_data,
    var.equal = FALSE
  )
}


# ------------------------------------------------------------
# 9. DECADE POST-HOC TEST
# ------------------------------------------------------------

run_decade_posthoc <- function(decade_data) {
  
  stats::pairwise.t.test(
    x = decade_data$mean_temp,
    g = decade_data$Decade,
    pool.sd = FALSE,
    p.adjust.method = "holm"
  )
}


# ------------------------------------------------------------
# 10. ANNUAL TEMPERATURE TREND
# ------------------------------------------------------------

analyse_temperature_trend <- function(data) {
  
  annual_data <- data %>%
    group_by(Year) %>%
    summarise(
      mean_temp = mean(Temp_C, na.rm = TRUE),
      .groups = "drop"
    )
  
  trend_model <- stats::lm(
    mean_temp ~ Year,
    data = annual_data
  )
  
  correlation_result <- stats::cor.test(
    annual_data$Year,
    annual_data$mean_temp,
    method = "pearson"
  )
  
  list(
    data = annual_data,
    model = trend_model,
    correlation = correlation_result
  )
}


# ------------------------------------------------------------
# 11. PLOT: TEMPERATURE BY SEASON
# Outlier points hidden for cleaner presentation
# Original observations remain unchanged
# ------------------------------------------------------------

ga2_anova_plot_theme <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Inter") +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "#DCEBFA"),
      plot.title = ggplot2::element_text(
        colour = "#F1F6FF", face = "bold", size = base_size + 2
      ),
      plot.subtitle = ggplot2::element_text(colour = "#A8B7D0"),
      axis.title = ggplot2::element_text(colour = "#AFC6E0", face = "bold"),
      axis.text = ggplot2::element_text(colour = "#A8B7D0"),
      axis.ticks = ggplot2::element_line(colour = "#526780"),
      panel.grid.major = ggplot2::element_line(colour = "#31435C", linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.key = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.text = ggplot2::element_text(colour = "#C5D5EA"),
      legend.title = ggplot2::element_text(colour = "#45D9F5", face = "bold"),
      plot.margin = ggplot2::margin(12, 14, 12, 14)
    )
}

plot_season_temperature <- function(data) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = Season, y = Temp_C, fill = Season)
  ) +
    ggplot2::geom_boxplot(
      alpha = 0.88, outlier.shape = NA, width = 0.65,
      colour = "#DCEBFA", linewidth = 0.45
    ) +
    ggplot2::scale_fill_manual(values = c(
      "Southwest Wet" = "#FF9278",
      "Northeast Dry" = "#45D9F5",
      "Hot" = "#A18BFF"
    )) +
    ggplot2::labs(
      title = "Daily Temperature Distribution by Season",
      x = "Season", y = "Temperature (°C)"
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ga2_anova_plot_theme() +
    ggplot2::theme(legend.position = "none")
}

# ------------------------------------------------------------
# 12. PLOT: DECADE TEMPERATURE
# Point-range plot showing mean +/- 1 SD
# ------------------------------------------------------------

plot_decade_temperature <- function(data) {
  if (!"sd_temp" %in% names(data)) {
    data <- summarise_decade_temperature(data)
  }
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = Decade, y = mean_temp)
  ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = mean_temp - sd_temp, ymax = mean_temp + sd_temp),
      width = 0.15, linewidth = 0.8, colour = "#45D9F5"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(group = 1), colour = "#A18BFF",
      linewidth = 0.75, alpha = 0.8
    ) +
    ggplot2::geom_point(size = 3.5, colour = "#FF9278") +
    ggplot2::labs(
      title = "Mean Annual Temperature by Decade",
      subtitle = "Points represent means; error bars represent +/- 1 SD",
      x = "Decade", y = "Mean Temperature (°C)"
    ) +
    ggplot2::scale_y_continuous(limits = c(27.5, 29.5), breaks = seq(27.5, 29.5, 0.25)) +
    ga2_anova_plot_theme()
}

# ------------------------------------------------------------
# 13. PLOT: ANNUAL TEMPERATURE TREND
# ------------------------------------------------------------

plot_annual_temperature_trend <- function(trend_data) {
  ggplot2::ggplot(
    trend_data,
    ggplot2::aes(x = Year, y = mean_temp)
  ) +
    ggplot2::geom_point(alpha = 0.65, colour = "#45D9F5", size = 1.5) +
    ggplot2::geom_smooth(
      method = "lm", se = TRUE,
      colour = "#FF9278", fill = "#A18BFF", alpha = 0.16
    ) +
    ggplot2::labs(
      title = "Annual Mean Temperature Trend (1960-2014)",
      x = "Year", y = "Mean Temperature (°C)"
    ) +
    ga2_anova_plot_theme()
}