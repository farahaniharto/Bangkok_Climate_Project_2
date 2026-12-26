ga2_aurora_plot_theme <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Inter") +
    ggplot2::theme(
      text = ggplot2::element_text(colour = "#DCEBFA"),
      plot.title = ggplot2::element_text(
        colour = "#F1F6FF", face = "bold", size = base_size + 2,
        margin = ggplot2::margin(b = 10)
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
      strip.background = ggplot2::element_rect(fill = "#172740", colour = "#31435C"),
      strip.text = ggplot2::element_text(colour = "#45D9F5", face = "bold"),
      plot.margin = ggplot2::margin(12, 14, 12, 14)
    )
}

ga2_aurora_plotly_layout <- function(widget) {
  widget %>%
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(family = "Inter", color = "#DCEBFA", size = 12),
      xaxis = list(
        color = "#AFC6E0",
        automargin = TRUE,
        title = list(standoff = 18),
        gridcolor = "rgba(132,164,205,0.13)",
        zerolinecolor = "rgba(132,164,205,0.22)"
      ),
      yaxis = list(
        color = "#AFC6E0",
        automargin = TRUE,
        title = list(standoff = 18),
        gridcolor = "rgba(132,164,205,0.13)",
        zerolinecolor = "rgba(132,164,205,0.22)"
      ),
      legend = list(
        font = list(color = "#C5D5EA"),
        bgcolor = "rgba(0,0,0,0)"
      ),
      margin = list(l = 82, r = 48, t = 82, b = 96, autoexpand = TRUE)
    )
}

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(viridis)
  library(DT)
})

# ------------------------------------------------------------
# 1. Prepare climate data
# ------------------------------------------------------------

prep_outlier_data <- function(df) {
  
  required <- c(
    "Date", "Temp_C", "Rain_mm_day",
    "Wind_ms", "Humidity_g_kg", "Season"
  )
  
  missing_cols <- setdiff(required, names(df))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  df %>%
    mutate(
      Date = as.Date(Date),
      Year = as.integer(format(Date, "%Y")),
      Month = as.integer(format(Date, "%m")),
      Time_Index = as.numeric(
        Date - min(Date, na.rm = TRUE)
      ) / 365.25
    ) %>%
    arrange(Date)
}

# ------------------------------------------------------------
# 2. Calculate Cook's distance
# ------------------------------------------------------------

compute_cooks <- function(
    df,
    glm_family = c("gaussian", "gamma_rain")
) {
  
  glm_family <- match.arg(glm_family)
  
  cooks_d <- rep(NA_real_, nrow(df))
  cooks_flag <- rep(FALSE, nrow(df))
  cutoff <- NA_real_
  
  if (glm_family == "gaussian") {
    
    model_data <- df %>%
      dplyr::select(
        Temp_C, Time_Index,
        Humidity_g_kg, Wind_ms, Season
      ) %>%
      filter(complete.cases(.))
    
    if (nrow(model_data) > 10) {
      
      fit <- glm(
        Temp_C ~ Time_Index + Humidity_g_kg +
          Wind_ms + Season,
        data = model_data,
        family = gaussian(link = "identity")
      )
      
      idx <- as.integer(rownames(model_data))
      
      if (anyNA(idx)) {
        idx <- which(complete.cases(
          df[, c(
            "Temp_C", "Time_Index",
            "Humidity_g_kg", "Wind_ms", "Season"
          )]
        ))
      }
      
      n <- stats::nobs(fit)
      p <- length(stats::coef(fit))
      
      cutoff <- 4 / max(n - p, 1)
      
      cooks_d[idx] <- as.numeric(
        stats::cooks.distance(fit)
      )
      
      cooks_flag[idx] <- cooks_d[idx] > cutoff
    }
    
  } else {
    
    valid <- complete.cases(
      df[, c(
        "Rain_mm_day", "Time_Index",
        "Humidity_g_kg", "Wind_ms", "Season"
      )]
    ) & df$Rain_mm_day > 0
    
    idx <- which(valid)
    
    if (length(idx) > 10) {
      
      model_data <- df[idx, , drop = FALSE]
      
      fit <- glm(
        Rain_mm_day ~ Time_Index +
          Humidity_g_kg + Wind_ms + Season,
        data = model_data,
        family = Gamma(link = "log")
      )
      
      n <- stats::nobs(fit)
      p <- length(stats::coef(fit))
      
      cutoff <- 4 / max(n - p, 1)
      
      cooks_d[idx] <- as.numeric(
        stats::cooks.distance(fit)
      )
      
      cooks_flag[idx] <- cooks_d[idx] > cutoff
    }
  }
  
  list(
    Cooks_D = cooks_d,
    Cooks_Cutoff = cutoff,
    Cooks_Flag = cooks_flag
  )
}

# ------------------------------------------------------------
# 3. Detect univariate and multivariate outliers
# ------------------------------------------------------------

detect_climate_outliers <- function(
    df,
    cooks_res,
    vars = c(
      "Temp_C", "Rain_mm_day",
      "Wind_ms", "Humidity_g_kg"
    ),
    z_thresh = 3,
    iqr_mult = 1.5,
    md_alpha = 0.001
) {
  
  out <- df
  
  # Z-score and IQR detection
  for (v in vars) {
    
    x <- out[[v]]
    
    mu <- mean(x, na.rm = TRUE)
    sd_x <- stats::sd(x, na.rm = TRUE)
    
    q1 <- stats::quantile(
      x, 0.25, na.rm = TRUE, names = FALSE
    )
    
    q3 <- stats::quantile(
      x, 0.75, na.rm = TRUE, names = FALSE
    )
    
    iqr_val <- q3 - q1
    
    if (is.na(sd_x) || sd_x == 0) {
      z_val <- rep(NA_real_, length(x))
    } else {
      z_val <- (x - mu) / sd_x
    }
    
    out[[paste0(v, "_z")]] <- z_val
    
    out[[paste0(v, "_z_flag")]] <-
      abs(z_val) > z_thresh
    
    out[[paste0(v, "_iqr_flag")]] <-
      (x < q1 - iqr_mult * iqr_val) |
      (x > q3 + iqr_mult * iqr_val)
  }
  
  # Mahalanobis distance
  X_mat <- as.matrix(out[, vars, drop = FALSE])
  
  complete_idx <- which(
    complete.cases(X_mat) &
      apply(X_mat, 1, function(x) all(is.finite(x)))
  )
  
  md <- rep(NA_real_, nrow(out))
  
  if (length(complete_idx) > length(vars) + 1) {
    
    X_complete <- X_mat[complete_idx, , drop = FALSE]
    
    center_vec <- colMeans(X_complete)
    cov_mat <- stats::cov(X_complete)
    
    # Use generalized inverse if covariance matrix is singular.
    cov_inverse <- tryCatch(
      solve(cov_mat),
      error = function(e) MASS::ginv(cov_mat)
    )
    
    md[complete_idx] <- stats::mahalanobis(
      X_complete,
      center = center_vec,
      cov = cov_inverse,
      inverted = TRUE
    )
  }
  
  md_cutoff <- stats::qchisq(
    1 - md_alpha,
    df = length(vars)
  )
  
  out$Mahalanobis_D2 <- md
  out$MD_Cutoff <- md_cutoff
  out$MD_Flag <- md > md_cutoff
  
  out$MD_Status <- factor(
    out$MD_Flag,
    levels = c(FALSE, TRUE),
    labels = c("Normal", "Mahalanobis Outlier")
  )
  
  # Attach Cook's distance results
  out$Cooks_D <- cooks_res$Cooks_D
  out$Cooks_Cutoff <- cooks_res$Cooks_Cutoff
  out$Cooks_Flag <- cooks_res$Cooks_Flag
  
  # Total number of flags
  z_cols <- paste0(vars, "_z_flag")
  iqr_cols <- paste0(vars, "_iqr_flag")
  
  out$Flag_Count <-
    rowSums(
      out[, c(z_cols, iqr_cols), drop = FALSE],
      na.rm = TRUE
    ) +
    as.integer(out$MD_Flag %in% TRUE) +
    as.integer(out$Cooks_Flag %in% TRUE)
  
  out
}

# ------------------------------------------------------------
# 4. Historical event windows
# ------------------------------------------------------------
# These windows are retained from the original member code.
# Verify historical references before using them as evidence
# in the scientific report.

bangkok_event_windows <- function() {
  
  data.frame(
    Event = c(
      "1983 Flood / ENSO",
      "1995 Flood",
      "1997-98 El Nino",
      "2011 Chao Phraya Flood"
    ),
    
    Start = as.Date(c(
      "1983-09-01",
      "1995-08-01",
      "1997-06-01",
      "2011-07-01"
    )),
    
    End = as.Date(c(
      "1983-11-30",
      "1995-11-30",
      "1998-05-31",
      "2011-12-31"
    ))
  )
}

# ------------------------------------------------------------
# 5. Interactive time-series plot
# ------------------------------------------------------------

plot_outlier_series <- function(
    df,
    y_var = "Temp_C",
    show_events = TRUE
) {
  
  events <- bangkok_event_windows()
  
  y_min <- min(df[[y_var]], na.rm = TRUE)
  y_max <- max(df[[y_var]], na.rm = TRUE)
  
  flagged <- df %>%
    filter(
      (MD_Flag %in% TRUE) |
        (Cooks_Flag %in% TRUE)
    )
  
  p <- ggplot(
    df,
    aes(
      x = Date,
      y = .data[[y_var]]
    )
  )
  
  if (isTRUE(show_events)) {
    
    p <- p +
      geom_rect(
        data = events,
        aes(
          xmin = Start,
          xmax = End,
          ymin = y_min,
          ymax = y_max
        ),
        inherit.aes = FALSE,
        fill = "#A18BFF",
        alpha = 0.10
      )
  }
  
  p <- p +
    geom_line(
      color = "#7890AC",
      linewidth = 0.35
    )
  
  if (nrow(flagged) > 0) {
    
    p <- p +
      geom_point(
        data = flagged,
        aes(
          color = Mahalanobis_D2,
          text = paste0(
            "Date: ", Date,
            "<br>", y_var, ": ",
            round(.data[[y_var]], 2),
            "<br>Mahalanobis D2: ",
            round(Mahalanobis_D2, 2),
            "<br>Cook's D: ",
            round(Cooks_D, 5),
            "<br>Season: ", Season
          )
        ),
        size = 1.6,
        alpha = 0.85
      )
  }
  
  p <- p +
    scale_color_gradient(
      low = "#45D9F5",
      high = "#FF9278",
      name = "Mahalanobis D2"
    ) +
    labs(
      title = paste(
        "Bangkok Daily",
        y_var,
        "with Detected Anomalies"
      ),
      x = "Date",
      y = y_var
    ) +
    ga2_aurora_plot_theme(base_size = 11) +
    theme(
      panel.grid.minor = element_blank()
    )
  
  ga2_aurora_plotly_layout(
    plotly::ggplotly(p, tooltip = "text")
  ) %>%
    plotly::layout(dragmode = "select")
}

# ------------------------------------------------------------
# 6. Interactive multivariate scatter plot
# ------------------------------------------------------------

plot_mahalanobis_scatter <- function(
    df,
    x_var = "Temp_C",
    y_var = "Humidity_g_kg",
    source_id = "md_brush"
) {
  
  p <- ggplot(
    df,
    aes(
      x = .data[[x_var]],
      y = .data[[y_var]]
    )
  ) +
    geom_point(
      aes(
        color = MD_Status,
        key = as.character(Date),
        text = paste0(
          "Date: ", Date,
          "<br>", x_var, ": ",
          round(.data[[x_var]], 2),
          "<br>", y_var, ": ",
          round(.data[[y_var]], 2),
          "<br>Mahalanobis D2: ",
          round(Mahalanobis_D2, 2)
        )
      ),
      size = 1.5,
      alpha = 0.75
    ) +
    scale_color_manual(
      values = c(
        "Normal" = "#45D9F5",
        "Mahalanobis Outlier" = "#FF9278"
      ),
      name = "Status"
    ) +
    labs(
      title = paste(
        "Multivariate Outlier Space:",
        x_var, "vs.", y_var
      ),
      x = x_var,
      y = y_var
    ) +
    ga2_aurora_plot_theme(base_size = 11) +
    theme(
      panel.grid.minor = element_blank()
    )
  
  ga2_aurora_plotly_layout(
    plotly::ggplotly(p, source = source_id, tooltip = "text")
  ) %>%
    plotly::layout(dragmode = "lasso")
}

# ------------------------------------------------------------
# 7. Outlier Shiny Module UI
# ------------------------------------------------------------

tab3_outliers_ui <- function(id = "tab3") {
  
  ns <- NS(id)
  
  fluidPage(
    
    titlePanel("Outlier Detection & Anomaly Analytics"),
    
    sidebarLayout(
      
      sidebarPanel(
        
        selectInput(
          ns("y_var"),
          "Series Variable:",
          choices = c(
            "Temp_C",
            "Rain_mm_day",
            "Wind_ms",
            "Humidity_g_kg"
          ),
          selected = "Temp_C"
        ),
        
        selectInput(
          ns("glm_family"),
          "Cook's Distance Model:",
          choices = c(
            "Gaussian (Temperature)" = "gaussian",
            "Gamma (Positive Rainfall)" = "gamma_rain"
          )
        ),
        
        sliderInput(
          ns("z_thresh"),
          "Z-score Threshold:",
          min = 2,
          max = 5,
          value = 3,
          step = 0.5
        ),
        
        numericInput(
          ns("md_alpha"),
          "Mahalanobis Chi-square Alpha:",
          value = 0.001,
          min = 0.0001,
          max = 0.05,
          step = 0.0005
        ),
        
        checkboxInput(
          ns("show_events"),
          "Overlay Historical Event Windows",
          value = TRUE
        )
      ),
      
      mainPanel(
        
        uiOutput(ns("kpi_strip")),
        
        br(),
        
        plotlyOutput(
          ns("series_plot"),
          height = "360px"
        ),
        
        br(),
        
        plotlyOutput(
          ns("md_plot"),
          height = "360px"
        ),
        
        br(),
        
        h4("Brushed / Flagged Anomaly Table"),
        
        DTOutput(ns("anomaly_table"))
      )
    )
  )
}

# ------------------------------------------------------------
# 8. Outlier Shiny Module Server
# ------------------------------------------------------------

tab3_outliers_server <- function(
    id = "tab3",
    climate_df
) {
  
  moduleServer(id, function(input, output, session) {
    
    prepared_data <- reactive({
      
      req(climate_df)
      
      prep_outlier_data(climate_df)
    })
    
    cooks_res <- reactive({
      
      compute_cooks(
        prepared_data(),
        glm_family = input$glm_family
      )
    })
    
    scored_df <- reactive({
      
      detect_climate_outliers(
        df = prepared_data(),
        cooks_res = cooks_res(),
        z_thresh = input$z_thresh,
        md_alpha = input$md_alpha
      )
    })
    
    output$kpi_strip <- renderUI({
      
      df <- scored_df()
      
      z_col <- paste0(input$y_var, "_z_flag")
      iqr_col <- paste0(input$y_var, "_iqr_flag")
      
      fluidRow(
        
        column(
          3,
          wellPanel(
            strong("Total Rows"),
            h4(format(nrow(df), big.mark = ","))
          )
        ),
        
        column(
          3,
          wellPanel(
            strong("Mahalanobis Outliers"),
            h4(sum(df$MD_Flag, na.rm = TRUE))
          )
        ),
        
        column(
          3,
          wellPanel(
            strong("Cook's Distance"),
            h4(sum(df$Cooks_Flag, na.rm = TRUE))
          )
        ),
        
        column(
          3,
          wellPanel(
            strong(paste(input$y_var, "Z / IQR")),
            h4(
              paste(
                sum(df[[z_col]], na.rm = TRUE),
                "/",
                sum(df[[iqr_col]], na.rm = TRUE)
              )
            )
          )
        )
      )
    })
    
    output$series_plot <- renderPlotly({
      
      plot_outlier_series(
        scored_df(),
        y_var = input$y_var,
        show_events = input$show_events
      )
    })
    
    output$md_plot <- renderPlotly({
      
      x_default <- if (
        input$y_var == "Humidity_g_kg"
      ) {
        "Temp_C"
      } else {
        "Humidity_g_kg"
      }
      
      plot_mahalanobis_scatter(
        scored_df(),
        x_var = x_default,
        y_var = input$y_var,
        source_id = session$ns("md_brush")
      )
    })
    
    output$anomaly_table <- renderDT({
      
      df <- scored_df()
      
      sel <- tryCatch(
        plotly::event_data(
          "plotly_selected",
          source = session$ns("md_brush")
        ),
        error = function(e) NULL
      )
      
      if (
        !is.null(sel) &&
        "key" %in% names(sel) &&
        length(sel$key) > 0
      ) {
        
        df <- df %>%
          filter(
            as.character(Date) %in% sel$key
          )
        
      } else {
        
        df <- df %>%
          filter(
            (MD_Flag %in% TRUE) |
              (Cooks_Flag %in% TRUE)
          )
      }
      
      tbl <- df %>%
        arrange(desc(Mahalanobis_D2)) %>%
        dplyr::select(
          Date,
          Season,
          Temp_C,
          Rain_mm_day,
          Wind_ms,
          Humidity_g_kg,
          Mahalanobis_D2,
          Cooks_D,
          Flag_Count
        ) %>%
        mutate(
          across(
            where(is.numeric),
            ~ round(.x, 4)
          )
        )
      
      datatable(
        tbl,
        options = list(
          pageLength = 10,
          scrollX = TRUE
        ),
        rownames = FALSE
      )
    })
    
  })
}
