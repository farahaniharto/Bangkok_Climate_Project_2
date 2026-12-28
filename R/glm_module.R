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
        gridcolor = "rgba(132,164,205,0.13)",
        zerolinecolor = "rgba(132,164,205,0.22)"
      ),
      yaxis = list(
        color = "#AFC6E0",
        gridcolor = "rgba(132,164,205,0.13)",
        zerolinecolor = "rgba(132,164,205,0.22)"
      ),
      legend = list(
        font = list(color = "#C5D5EA"),
        bgcolor = "rgba(0,0,0,0)"
      ),
      margin = list(l = 65, r = 30, t = 65, b = 60)
    )
}

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(broom)
  library(MASS)
})

# ------------------------------------------------------------
# 1. Prepare GLM data
# ------------------------------------------------------------

prep_glm_data <- function(df) {
  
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
      Time_Index = as.numeric(
        Date - min(Date, na.rm = TRUE)
      ) / 365.25,
      Heavy_Rain = {
        wet_days <- Rain_mm_day[
          !is.na(Rain_mm_day) & Rain_mm_day > 0
        ]
        
        if (length(wet_days) == 0) {
          rep(0L, n())
        } else {
          as.integer(
            Rain_mm_day > quantile(
              wet_days,
              0.95,
              na.rm = TRUE
            )
          )
        }
      }
    )
}

# ------------------------------------------------------------
# 2. Fit GLM model
# ------------------------------------------------------------

fit_climate_glm <- function(
    data,
    response,
    predictors,
    family_choice,
    link_choice = NULL
) {
  
  if (length(predictors) == 0) {
    stop("Please select at least one predictor.")
  }
  
  if (response %in% predictors) {
    stop("Response variable cannot also be a predictor.")
  }
  
  required <- unique(c(response, predictors))
  missing_cols <- setdiff(required, names(data))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  model_data <- data
  
  # Gamma models only use strictly positive responses.
  if (family_choice == "Gamma") {
    model_data <- model_data %>%
      filter(
        !is.na(.data[[response]]),
        .data[[response]] > 0
      )
  }
  
  model_data <- model_data %>%
    dplyr::select(dplyr::all_of(required)) %>%
    filter(complete.cases(.))
  
  if (nrow(model_data) <= length(predictors) + 1) {
    stop("Insufficient complete observations for this model.")
  }
  
  y <- model_data[[response]]
  
  if (!is.numeric(y)) {
    stop("Response variable must be numeric.")
  }
  
  if (family_choice == "Gamma" && any(y <= 0)) {
    stop("Gamma GLM requires strictly positive responses.")
  }
  
  if (family_choice %in% c("Poisson", "NegBin")) {
    if (any(y < 0) || any(y != floor(y))) {
      stop(
        "Poisson and Negative Binomial GLMs require ",
        "non-negative integer responses."
      )
    }
  }
  
  if (family_choice == "Binomial") {
    if (!all(y %in% c(0, 1))) {
      stop("Binomial GLM requires a binary 0/1 response.")
    }
    
    if (length(unique(y)) < 2) {
      stop("Binary response must contain both 0 and 1.")
    }
  }
  
  if (is.null(link_choice)) {
    link_choice <- switch(
      family_choice,
      Gaussian = "identity",
      Gamma = "log",
      Poisson = "log",
      NegBin = "log",
      Binomial = "logit"
    )
  }
  
  model_formula <- reformulate(
    predictors,
    response = response
  )
  
  model <- switch(
    family_choice,
    
    Gaussian = glm(
      model_formula,
      data = model_data,
      family = gaussian(link = link_choice)
    ),
    
    Gamma = glm(
      model_formula,
      data = model_data,
      family = Gamma(link = link_choice)
    ),
    
    Poisson = glm(
      model_formula,
      data = model_data,
      family = poisson(link = link_choice)
    ),
    
    NegBin = MASS::glm.nb(
      model_formula,
      data = model_data
    ),
    
    Binomial = glm(
      model_formula,
      data = model_data,
      family = binomial(link = link_choice)
    )
  )
  
  list(
    model = model,
    data_used = model_data,
    formula = deparse(model_formula),
    family = family_choice,
    link = link_choice
  )
}

# ------------------------------------------------------------
# 3. Extract coefficient estimates
# ------------------------------------------------------------

extract_glm_coeffs <- function(model) {
  
  broom::tidy(model, conf.int = FALSE) %>%
    mutate(
      conf.low = estimate - 1.96 * std.error,
      conf.high = estimate + 1.96 * std.error
    ) %>%
    rename(
      Term = term,
      Estimate = estimate,
      SE = std.error,
      `Test Statistic` = statistic,
      `p-value` = p.value,
      `95% CI Low` = conf.low,
      `95% CI High` = conf.high
    )
}

# ------------------------------------------------------------
# 4. Extract model fit metrics
# ------------------------------------------------------------

extract_glm_metrics <- function(model) {
  
  null_dev <- model$null.deviance
  residual_dev <- model$deviance
  
  data.frame(
    Metric = c(
      "Observations (n)",
      "AIC",
      "BIC",
      "Null Deviance",
      "Residual Deviance",
      "Deviance Explained"
    ),
    
    Value = c(
      stats::nobs(model),
      round(AIC(model), 2),
      round(BIC(model), 2),
      round(null_dev, 2),
      round(residual_dev, 2),
      round(1 - residual_dev / null_dev, 2)
    )
  )
}

# ------------------------------------------------------------
# 5. GLM diagnostic plots
# ------------------------------------------------------------

plot_glm_diagnostics <- function(model) {

  fitted_values <- as.numeric(stats::fitted(model))
  dev_residuals <- as.numeric(stats::residuals(model, type = "deviance"))
  leverage <- as.numeric(stats::hatvalues(model))

  dispersion <- tryCatch(
    summary(model)$dispersion,
    error = function(e) 1
  )

  if (is.null(dispersion) || length(dispersion) != 1 ||
      !is.finite(dispersion) || dispersion <= 0) {
    dispersion <- 1
  }

  n <- min(length(fitted_values), length(dev_residuals), length(leverage))
  if (n < 3) stop("Not enough observations for GLM diagnostic plots.")

  diag_df <- data.frame(
    fitted = fitted_values[seq_len(n)],
    residual = dev_residuals[seq_len(n)],
    leverage = leverage[seq_len(n)]
  )

  diag_df$std_residual <- diag_df$residual /
    sqrt(dispersion * pmax(1 - diag_df$leverage, .Machine$double.eps))

  diag_df <- diag_df[
    is.finite(diag_df$fitted) &
      is.finite(diag_df$residual) &
      is.finite(diag_df$std_residual),
    ,
    drop = FALSE
  ]

  if (nrow(diag_df) < 3) {
    stop("Not enough valid observations for GLM diagnostic plots.")
  }

  # Reduce browser rendering load while retaining a reproducible sample.
  if (nrow(diag_df) > 2500) {
    set.seed(42)
    diag_df <- diag_df[
      sort(sample(seq_len(nrow(diag_df)), 2500)),
      ,
      drop = FALSE
    ]
  }

  # Shared Aurora styling for all Plotly diagnostics.
  aurora_layout <- list(
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    font = list(family = "Inter", color = "#DCEBFA"),
    xaxis = list(color = "#AFC6E0",
                 gridcolor = "rgba(132,164,205,.13)"),
    yaxis = list(color = "#AFC6E0",
                 gridcolor = "rgba(132,164,205,.13)"),
    margin = list(l = 65, r = 25, t = 55, b = 55)
  )

  # Plot 1: Residuals vs Fitted.
  p1 <- plotly::plot_ly(
    x = diag_df$fitted,
    y = diag_df$residual,
    type = "scatter",
    mode = "markers",
    marker = list(color = "#45D9F5", size = 5, opacity = 0.58),
    name = "Deviance residuals",
    hovertemplate = "Fitted: %{x:.3f}<br>Residual: %{y:.3f}<extra></extra>"
  ) %>%
    plotly::add_lines(
      x = range(diag_df$fitted, na.rm = TRUE),
      y = c(0, 0),
      inherit = FALSE,
      line = list(color = "#DC143C", dash = "dash", width = 1.5),
      name = "Zero reference",
      hoverinfo = "skip"
    ) %>%
    plotly::layout(
      title = list(text = "Residuals vs Fitted",
                   font = list(color = "#F1F6FF")),
      xaxis = c(list(title = "Fitted Values"), aurora_layout$xaxis),
      yaxis = c(list(title = "Deviance Residuals"), aurora_layout$yaxis),
      paper_bgcolor = aurora_layout$paper_bgcolor,
      plot_bgcolor = aurora_layout$plot_bgcolor,
      font = aurora_layout$font,
      margin = aurora_layout$margin
    )

  # Plot 2: Normal Q-Q.
  qq_y <- sort(diag_df$std_residual)
  qq_x <- stats::qnorm(stats::ppoints(length(qq_y)))
  q_theory <- stats::qnorm(c(0.25, 0.75))
  q_sample <- as.numeric(stats::quantile(
    qq_y, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE
  ))
  qq_slope <- diff(q_sample) / diff(q_theory)
  qq_intercept <- q_sample[1] - qq_slope * q_theory[1]
  qq_line_x <- range(qq_x, finite = TRUE)
  qq_line_y <- qq_intercept + qq_slope * qq_line_x

  p2 <- plotly::plot_ly(
    x = qq_x,
    y = qq_y,
    type = "scatter",
    mode = "markers",
    marker = list(color = "#45D9F5", size = 5, opacity = 0.58),
    name = "Residual quantiles",
    hovertemplate = "Theoretical: %{x:.3f}<br>Observed: %{y:.3f}<extra></extra>"
  ) %>%
    plotly::add_lines(
      x = qq_line_x,
      y = qq_line_y,
      inherit = FALSE,
      line = list(color = "#DC143C", width = 2),
      name = "Reference line",
      hoverinfo = "skip"
    ) %>%
    plotly::layout(
      title = list(text = "Normal Q-Q Plot",
                   font = list(color = "#F1F6FF")),
      xaxis = c(list(title = "Theoretical Quantiles"), aurora_layout$xaxis),
      yaxis = c(list(title = "Standardized Deviance Residuals"), aurora_layout$yaxis),
      paper_bgcolor = aurora_layout$paper_bgcolor,
      plot_bgcolor = aurora_layout$plot_bgcolor,
      font = aurora_layout$font,
      margin = aurora_layout$margin
    )

  # Plot 3: Scale-Location with LOESS; use LOWESS only if LOESS cannot fit.
  diag_df$scale_location <- sqrt(abs(diag_df$std_residual))

  smooth_data <- tryCatch({
    loess_fit <- stats::loess(
      scale_location ~ fitted,
      data = diag_df,
      span = 0.75,
      degree = 1,
      control = stats::loess.control(surface = "direct")
    )

    x_grid <- seq(
      min(diag_df$fitted, na.rm = TRUE),
      max(diag_df$fitted, na.rm = TRUE),
      length.out = 200
    )

    y_grid <- as.numeric(stats::predict(
      loess_fit,
      newdata = data.frame(fitted = x_grid)
    ))

    out <- data.frame(fitted = x_grid, scale_location = y_grid)
    out[is.finite(out$fitted) & is.finite(out$scale_location), , drop = FALSE]
  }, error = function(e) {
    lowess_fit <- stats::lowess(
      diag_df$fitted,
      diag_df$scale_location,
      f = 0.75,
      iter = 3
    )
    data.frame(
      fitted = lowess_fit$x,
      scale_location = lowess_fit$y
    )
  })

  p3 <- plotly::plot_ly(
    x = diag_df$fitted,
    y = diag_df$scale_location,
    type = "scatter",
    mode = "markers",
    marker = list(color = "#45D9F5", size = 5, opacity = 0.55),
    name = "Observations",
    hovertemplate = "Fitted: %{x:.3f}<br>sqrt(|Std. residual|): %{y:.3f}<extra></extra>"
  ) %>%
    plotly::add_lines(
      x = smooth_data$fitted,
      y = smooth_data$scale_location,
      inherit = FALSE,
      line = list(color = "#DC143C", width = 3),
      name = "LOESS smooth",
      hoverinfo = "skip",
      connectgaps = FALSE
    ) %>%
    plotly::layout(
      title = list(text = "Scale-Location",
                   font = list(color = "#F1F6FF")),
      xaxis = c(list(title = "Fitted Values"), aurora_layout$xaxis),
      yaxis = c(list(title = "sqrt(|Standardized Residuals|)"), aurora_layout$yaxis),
      paper_bgcolor = aurora_layout$paper_bgcolor,
      plot_bgcolor = aurora_layout$plot_bgcolor,
      font = aurora_layout$font,
      margin = aurora_layout$margin
    )

  list(
    resid_fitted = p1,
    qq_plot = p2,
    scale_location = p3
  )
}

# ------------------------------------------------------------
# 6. GLM Shiny Module UI
# ------------------------------------------------------------

tab2_glm_ui <- function(id = "tab2") {
  
  ns <- NS(id)
  
  fluidPage(
    
    tags$style(HTML("
      .ga2-glass-table {
        background: linear-gradient(145deg, rgba(17,29,49,.88), rgba(12,22,40,.78));
        border: 1px solid rgba(69,217,245,.22);
        border-radius: 18px;
        padding: 14px 16px;
        margin: 12px 0 22px 0;
        box-shadow: 0 14px 36px rgba(0,0,0,.22), inset 0 1px 0 rgba(255,255,255,.045);
        overflow-x: auto;
        backdrop-filter: blur(14px);
        -webkit-backdrop-filter: blur(14px);
      }
      .ga2-glass-table table {
        width: 100%;
        margin: 0;
        color: #EAF2FF;
        background: transparent !important;
        border-collapse: collapse;
      }
      .ga2-glass-table table thead th {
        color: #45D9F5 !important;
        background: rgba(69,217,245,.07) !important;
        border: 0 !important;
        border-bottom: 1px solid rgba(69,217,245,.32) !important;
        padding: 12px 14px !important;
      }
      .ga2-glass-table table tbody td {
        color: #EAF2FF !important;
        background: transparent !important;
        border: 0 !important;
        border-bottom: 1px solid rgba(255,255,255,.09) !important;
        padding: 11px 14px !important;
      }
      .ga2-glass-table table tbody tr:hover td {
        background: rgba(69,217,245,.055) !important;
      }
      .ga2-glass-table table tbody tr:last-child td {
        border-bottom: 0 !important;
      }
      .ga2-glass-table--metrics {
        display: inline-block;
        width: auto;
        min-width: 300px;
        max-width: 100%;
        vertical-align: top;
      }
      .ga2-glass-table--metrics table {
        width: auto;
        min-width: 270px;
      }
      .ga2-glass-table--metrics table th,
      .ga2-glass-table--metrics table td {
        white-space: nowrap;
      }
    ")),
    
    titlePanel("Generalized Linear Models (GLM)"),
    
    sidebarLayout(
      
      sidebarPanel(
        
        selectInput(
          ns("glm_resp"),
          "Response Variable (Y):",
          choices = c(
            "Temp_C",
            "Rain_mm_day",
            "Wind_ms",
            "Humidity_g_kg",
            "Heavy_Rain"
          ),
          selected = "Temp_C"
        ),
        
        checkboxGroupInput(
          ns("glm_preds"),
          "Predictors (X):",
          choices = c(
            "Time_Index",
            "Season",
            "Humidity_g_kg",
            "Wind_ms",
            "Temp_C"
          ),
          selected = c("Time_Index", "Season")
        ),
        
        selectInput(
          ns("glm_family"),
          "Distribution Family:",
          choices = c(
            "Gaussian",
            "Gamma",
            "Poisson",
            "NegBin",
            "Binomial"
          ),
          selected = "Gaussian"
        ),
        
        textOutput(ns("glm_link_display")),
        
        actionButton(
          ns("run_glm"),
          "Fit GLM",
          class = "btn-primary",
          width = "100%"
        ),
        
        br(),
        br(),
        
        helpText(
          "Gamma: positive rainfall observations only.",
          "Binomial: use Heavy_Rain as the response."
        )
      ),
      
      mainPanel(
        
        verbatimTextOutput(ns("glm_formula_out")),
        
        fluidRow(
          column(
            4,
            wellPanel(
              h5("Observations"),
              h3(textOutput(ns("glm_kpi_n")))
            )
          ),
          column(
            4,
            wellPanel(
              h5("AIC"),
              h3(textOutput(ns("glm_kpi_aic")))
            )
          ),
          column(
            4,
            wellPanel(
              h5("Deviance Explained"),
              h3(textOutput(ns("glm_kpi_r2")))
            )
          )
        ),
        
        tabsetPanel(
          
          tabPanel(
            "Model Summary",
            br(),
            h4("Coefficient Estimates"),
            div(class = "ga2-glass-table", tableOutput(ns("glm_coef_table"))),
            br(),
            h4("Goodness-of-Fit Metrics"),
            div(class = "ga2-glass-table ga2-glass-table--metrics", tableOutput(ns("glm_metrics_table")))
          ),
          
          tabPanel(
            "Diagnostic Plots",
            br(),
            fluidRow(
              column(
                6,
                plotlyOutput(
                  ns("glm_p_resid"),
                  height = "320px"
                )
              ),
              column(
                6,
                plotlyOutput(
                  ns("glm_p_qq"),
                  height = "320px"
                )
              )
            ),
            plotlyOutput(
              ns("glm_p_scale"),
              height = "320px"
            )
          )
        )
      )
    )
  )
}

# ------------------------------------------------------------
# 7. GLM Shiny Module Server
# ------------------------------------------------------------

tab2_glm_server <- function(id = "tab2", climate_df) {
  
  moduleServer(id, function(input, output, session) {
    
    prepared_data <- reactive({
      req(climate_df)
      
      prep_glm_data(climate_df)
    })
    
    selected_link <- reactive({
      
      switch(
        input$glm_family,
        Gaussian = "identity",
        Gamma = "log",
        Poisson = "log",
        NegBin = "log",
        Binomial = "logit"
      )
    })
    
    output$glm_link_display <- renderText({
      paste("Link Function:", selected_link())
    })
    
    glm_result <- eventReactive(
      input$run_glm,
      {
        
        validate(
          need(
            length(input$glm_preds) > 0,
            "Please select at least one predictor."
          ),
          need(
            !(input$glm_resp %in% input$glm_preds),
            "Response cannot also be a predictor."
          )
        )
        
        tryCatch(
          fit_climate_glm(
            data = prepared_data(),
            response = input$glm_resp,
            predictors = input$glm_preds,
            family_choice = input$glm_family,
            link_choice = selected_link()
          ),
          
          error = function(e) {
            list(error = e$message)
          }
        )
      },
      ignoreNULL = FALSE
    )
    
    output$glm_formula_out <- renderText({
      
      res <- glm_result()
      
      if (!is.null(res$error)) {
        return(paste("Model fitting error:", res$error))
      }
      
      paste(
        "Formula:", res$formula,
        "| Family:", res$family,
        "| Link:", res$link,
        "| Observations:", nrow(res$data_used)
      )
    })
    
    output$glm_kpi_n <- renderText({
      res <- glm_result()
      if (!is.null(res$error)) return("—")
      format(stats::nobs(res$model), big.mark = ",")
    })
    
    output$glm_kpi_aic <- renderText({
      res <- glm_result()
      if (!is.null(res$error)) return("—")
      round(AIC(res$model), 2)
    })
    
    output$glm_kpi_r2 <- renderText({
      res <- glm_result()
      if (!is.null(res$error)) return("—")
      
      m <- res$model
      sprintf("%.2f", 1 - m$deviance / m$null.deviance)
    })
    
    output$glm_coef_table <- renderTable({
      
      res <- glm_result()
      
      if (!is.null(res$error)) {
        return(data.frame(Error = as.character(res$error)))
      }
      
      # Build a plain data.frame and format columns explicitly. This avoids
      # tidyselect/across issues with column names containing spaces or hyphens.
      tryCatch({
        tab <- as.data.frame(
          extract_glm_coeffs(res$model),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        
        numeric_cols <- c(
          "Estimate", "SE", "Test Statistic",
          "95% CI Low", "95% CI High"
        )
        
        for (nm in numeric_cols) {
          if (nm %in% names(tab)) {
            tab[[nm]] <- sprintf("%.2f", as.numeric(tab[[nm]]))
          }
        }
        
        if ("p-value" %in% names(tab)) {
          p <- as.numeric(tab[["p-value"]])
          tab[["p-value"]] <- ifelse(
            is.na(p),
            NA_character_,
            ifelse(
              p < 0.001,
              "<0.001",
              formatC(p, format = "g", digits = 3)
            )
          )
        }
        
        tab
      }, error = function(e) {
        data.frame(Error = paste("Coefficient table:", conditionMessage(e)))
      })
    })
    
    output$glm_metrics_table <- renderTable({
      
      res <- glm_result()
      req(is.null(res$error))
      
      extract_glm_metrics(res$model)
    })
    
    diag_plots <- reactive({
      
      res <- glm_result()
      req(is.null(res$error))
      
      plot_glm_diagnostics(res$model)
    })
    
    output$glm_p_resid <- renderPlotly({
      diag_plots()$resid_fitted
    })
    
    output$glm_p_qq <- renderPlotly({
      diag_plots()$qq_plot
    })
    
    output$glm_p_scale <- renderPlotly({
      diag_plots()$scale_location
    })

    # Keep diagnostic widgets alive inside the nested tabset.
    outputOptions(output, "glm_p_resid", suspendWhenHidden = FALSE)
    outputOptions(output, "glm_p_qq", suspendWhenHidden = FALSE)
    outputOptions(output, "glm_p_scale", suspendWhenHidden = FALSE)
    
  })
}
