
# ------------------------------------------------------------
# 1. REQUIRED PACKAGES
# ------------------------------------------------------------

required_packages <- c(
  "shiny",
  "dplyr",
  "ggplot2",
  "readr",
  "lubridate",
  "afex",
  "plotly",
  "broom",
  "MASS",
  "viridis",
  "DT",
  "tidyr"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Please install missing packages: ",
    paste(missing_packages, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 2. LOAD PACKAGES
# ------------------------------------------------------------

suppressPackageStartupMessages({
  
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(lubridate)
  library(afex)
  library(plotly)
  library(broom)
  library(viridis)
  library(DT)
  library(tidyr)
  
})

# ============================================================
# GA1 MATCHING GLOBAL PLOT THEME
# Transparent plot canvas keeps the Aurora background visible.
# ============================================================

ggplot2::theme_set(
  ggplot2::theme_minimal(
    base_family = "Inter",
    base_size = 11
  ) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      panel.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      legend.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      legend.key = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      panel.grid.major = ggplot2::element_line(
        colour = "#5B8BC033",
        linewidth = 0.35
      ),
      panel.grid.minor = ggplot2::element_line(
        colour = "#5B8BC01A",
        linewidth = 0.2
      ),
      text = ggplot2::element_text(
        colour = "#F1F6FF",
        family = "Inter"
      ),
      axis.text = ggplot2::element_text(colour = "#A8B7D0"),
      axis.title = ggplot2::element_text(colour = "#F1F6FF"),
      plot.title = ggplot2::element_text(
        colour = "#F1F6FF",
        face = "bold",
        family = "Space Grotesk"
      ),
      legend.text = ggplot2::element_text(colour = "#A8B7D0"),
      legend.title = ggplot2::element_text(
        colour = "#45D9F5",
        face = "bold"
      )
    )
)


# ------------------------------------------------------------
# 3. FIND PROJECT ROOT
# ------------------------------------------------------------

find_ga2_project_root <- function(start = getwd()) {
  
  current <- normalizePath(
    start,
    winslash = "/",
    mustWork = FALSE
  )
  
  for (i in 0:8) {
    
    data_file <- file.path(
      current,
      "data",
      "climate_cleaned.csv"
    )
    
    # Support layouts
    module_candidates <- file.path(current, "R")
    
    valid_module_dir <- module_candidates[
      file.exists(file.path(module_candidates, "data_preparation.R"))
    ]
    
    if (file.exists(data_file) && length(valid_module_dir) > 0) {
      attr(current, "module_dir") <- valid_module_dir[1]
      return(current)
    }
    
    parent <- dirname(current)
    
    if (identical(parent, current)) {
      break
    }
    
    current <- parent
  }
  
  stop(
    "Cannot locate the project files. Expected ",
    "'data/climate_cleaned.csv' and ",
    "'R/data_preparation.R'. ",
    "Current working directory: ",
    getwd()
  )
}


project_root <- find_ga2_project_root()
module_dir <- attr(project_root, "module_dir")


# ------------------------------------------------------------
# 4. SOURCE MODULE FILES
# ------------------------------------------------------------

source(file.path(module_dir, "data_preparation.R"))
source(file.path(module_dir, "anova_module.R"))
source(file.path(module_dir, "glm_module.R"))
source(file.path(module_dir, "outlier_module.R"))


# ------------------------------------------------------------
# 5. LOAD DATA
# ------------------------------------------------------------

data_path <- file.path(
  project_root,
  "data",
  "climate_cleaned.csv"
)

climate_data <- load_ga2_data(
  path = data_path
)

validation_results <- validate_ga2_data(
  climate_data
)

message("GA2 DATASET LOADED SUCCESSFULLY")
message("Observations: ", nrow(climate_data))
message(
  "Date range: ",
  min(climate_data$Date),
  " to ",
  max(climate_data$Date)
)


# ------------------------------------------------------------
# 6. GLOBAL SETTINGS
# ------------------------------------------------------------

options(
  scipen = 999,
  shiny.maxRequestSize = 50 * 1024^2
)

# Keep the GA1-matching Aurora theme defined above.
# Do not call theme_set() again here: a second theme would override
# the cyan/purple typography and grid styling used by the dashboard.


# ============================================================
# 7. CUSTOM CSS
# ============================================================


custom_css <- "
      :root {
        --bg: #080E1B;
        --bg-soft: #0D1728;
        --panel: #111D31EB;
        --panel-solid: #111D31;
        --panel-hover: #172740;
        --text: #F1F6FF;
        --muted: #A8B7D0;
        --muted-2: #778AA8;
        --border: #84A4CD30;
        --cyan: #45D9F5;
        --blue: #568BFF;
        --purple: #A18BFF;
        --coral: #FF9278;
        --green: #43D9A3;
        --gold: #FFD166;
        --shadow: 0 14px 38px #0000003D;
        --grid: #5B8BC013;
      }

      body.light-mode {
        --bg: #EDF3FA;
        --bg-soft: #E4ECF6;
        --panel: #FFFFFFF5;
        --panel-solid: #FFFFFF;
        --panel-hover: #F1F6FC;
        --text: #14243B;
        --muted: #526780;
        --muted-2: #71839A;
        --border: #2E4D7329;
        --shadow: 0 12px 32px #223B5B17;
        --grid: #37649613;
      }

      html, body {
        min-height: 100%;
        background: var(--bg) !important;
        color: var(--text) !important;
        font-family: 'Inter', sans-serif;
        transition: background .3s ease, color .3s ease;
      }

      body {
        background-image:
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: 42px 42px;
        background-attachment: fixed;
      }

      .container-fluid {
        padding-left: 24px;
        padding-right: 24px;
      }

      /* Ambient aurora */
      .ambient {
        position: fixed;
        z-index: 0;
        pointer-events: none;
        width: 420px;
        height: 420px;
        border-radius: 50%;
        filter: blur(100px);
        opacity: .13;
        animation: aurora 16s ease-in-out infinite alternate;
      }

      .ambient.one {
        background: #168FCA;
        top: -170px;
        left: 20%;
      }

      .ambient.two {
        background: #7954D9;
        top: 38%;
        right: -220px;
        animation-delay: -7s;
      }

      .ambient.three {
        background: #16BFA5;
        bottom: -250px;
        left: 8%;
        animation-delay: -11s;
      }

      @keyframes aurora {
        0% { transform: translate3d(0,0,0) scale(.85); }
        50% { transform: translate3d(65px,35px,0) scale(1.12); }
        100% { transform: translate3d(-35px,75px,0) scale(.95); }
      }

      @keyframes riseIn {
        from { opacity: 0; transform: translateY(18px); }
        to { opacity: 1; transform: translateY(0); }
      }

      @keyframes glowPulse {
        0%, 100% { box-shadow: 0 0 12px #45D9F514; }
        50% { box-shadow: 0 0 25px #45D9F538; }
      }

      @keyframes scan {
        0% { transform: translateX(-130%); }
        100% { transform: translateX(230%); }
      }

      @keyframes countPop {
        from { opacity: .25; transform: translateY(7px); }
        to { opacity: 1; transform: translateY(0); }
      }

      .app-shell {
        position: relative;
        z-index: 1;
      }

      /* Header */
      .topbar {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 16px;
        padding: 18px 4px 20px;
        border-bottom: 1px solid var(--border);
        margin-bottom: 22px;
        animation: riseIn .55s ease both;
      }

      .brand-lockup {
        display: flex;
        align-items: center;
        gap: 13px;
      }

      .brand-mark {
        width: 43px;
        height: 43px;
        border-radius: 13px;
        display: flex;
        align-items: center;
        justify-content: center;
        color: #071421;
        font-size: 21px;
        font-weight: 900;
        background: linear-gradient(135deg, var(--cyan), var(--purple));
        box-shadow: 0 0 24px #45D9F540;
      }

      .brand-name {
        font-family: 'Space Grotesk', sans-serif;
        color: var(--text) !important;
        font-size: 17px;
        font-weight: 700;
        letter-spacing: .3px;
      }

      .brand-sub {
        color: var(--muted) !important;
        font-size: 10px;
        letter-spacing: 1.7px;
        margin-top: 3px;
      }

      .system-status {
        display: inline-flex;
        align-items: center;
        gap: 7px;
        color: var(--green);
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 1.2px;
        padding: 8px 11px;
        border: 1px solid #43D9A347;
        background: #43D9A312;
        border-radius: 30px;
      }

      .status-dot {
        width: 7px;
        height: 7px;
        background: var(--green);
        border-radius: 50%;
        box-shadow: 0 0 10px var(--green);
        animation: glowPulse 2s infinite;
      }

      .theme-switch {
        border: 1px solid var(--border) !important;
        border-radius: 10px !important;
        color: var(--text) !important;
        background: var(--panel) !important;
        padding: 9px 14px !important;
        font-weight: 700 !important;
        transition: all .2s ease !important;
      }

      .theme-switch:hover {
        border-color: var(--cyan) !important;
        box-shadow: 0 0 18px #45D9F526;
        transform: translateY(-2px);
      }

      /* Hero */
      .hero {
        position: relative;
        overflow: hidden;
        border: 1px solid #45D9F540;
        border-radius: 20px;
        padding: 28px 30px;
        margin-bottom: 20px;
        background:
          radial-gradient(circle at 82% 15%, #A18BFF38, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F52B, transparent 34%),
          linear-gradient(115deg, #101D34 0%, #122B45 55%, #172344 100%);
        box-shadow: var(--shadow), 0 0 32px #45D9F50F;
        animation: riseIn .65s ease both;
      }

      body.light-mode .hero {
        background:
          radial-gradient(circle at 82% 15%, #A18BFF3B, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F540, transparent 34%),
          linear-gradient(115deg, #173A5A 0%, #155A78 55%, #343A70 100%);
      }

      .hero:after {
        content: '';
        position: absolute;
        top: 0;
        left: -50%;
        width: 35%;
        height: 100%;
        background: linear-gradient(90deg, transparent, #FFFFFF0E, transparent);
        transform: skewX(-20deg);
        animation: scan 8s ease-in-out infinite;
        pointer-events: none;
      }

      .hero-kicker {
        color: var(--cyan) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 2.4px;
        margin-bottom: 12px;
      }

      .hero-title {
        font-family: 'Space Grotesk', sans-serif;
        font-size: clamp(29px, 4vw, 43px);
        line-height: 1.12;
        font-weight: 700;
        color: #FFFFFF !important;
        margin: 0 0 10px;
      }

      .hero-copy {
        color: #C5D5EA !important;
        font-size: 13px;
        line-height: 1.7;
        max-width: 680px;
      }

      .hero-meta {
        margin-top: 17px;
        color: #AFC6E0 !important;
        font-size: 10px;
        font-weight: 700;
        letter-spacing: 1.1px;
      }

      .hero-orbit {
        width: 145px;
        height: 145px;
        border: 1px solid #45D9F54C;
        border-radius: 50%;
        position: absolute;
        right: 8%;
        top: 14px;
        box-shadow: 0 0 0 17px #45D9F509,
                    0 0 0 36px #A18BFF09;
        animation: orbitPulse 5s ease-in-out infinite;
      }

      .hero-orbit:before {
        content: '';
        position: absolute;
        width: 9px;
        height: 9px;
        background: var(--cyan);
        border-radius: 50%;
        top: 15px;
        left: 28px;
        box-shadow: 0 0 15px var(--cyan);
      }

      @keyframes orbitPulse {
        0%, 100% { transform: scale(.96); opacity: .65; }
        50% { transform: scale(1.04); opacity: 1; }
      }

      /* KPI cards */
      .kpi-card {
        position: relative;
        overflow: hidden;
        min-height: 128px;
        padding: 17px 18px;
        margin-bottom: 17px;
        border-radius: 15px;
        border: 1px solid var(--border);
        background: var(--panel);
        box-shadow: var(--shadow);
        transition: transform .25s ease, border-color .25s ease, box-shadow .25s ease;
        animation: riseIn .7s ease both;
      }

      .kpi-card:hover {
        transform: translateY(-5px);
        border-color: var(--kpi-color);
        box-shadow: 0 12px 30px #00000033, 0 0 20px color-mix(in srgb, var(--kpi-color) 20%, transparent);
      }

      .kpi-card:before {
        content: '';
        position: absolute;
        height: 2px;
        left: 0;
        top: 0;
        width: 100%;
        background: linear-gradient(90deg, transparent, var(--kpi-color), transparent);
      }

      .kpi-icon {
        color: var(--kpi-color);
        font-size: 18px;
        margin-bottom: 11px;
      }

      .kpi-label {
        color: var(--muted) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 1.35px;
        text-transform: uppercase;
      }

      .kpi-value {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 25px;
        font-weight: 700;
        margin-top: 5px;
      }

      .kpi-note {
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 600;
        letter-spacing: .25px;
        margin-top: 5px;
      }

      .kpi-cyan { --kpi-color: #45D9F5; }
      .kpi-purple { --kpi-color: #A18BFF; }
      .kpi-coral { --kpi-color: #FF9278; }
      .kpi-green { --kpi-color: #43D9A3; }

      .count-up {
        display: inline-block;
        animation: countPop .45s ease both;
      }

      /* Main panels */
      /* Transparent plot canvases: preserve the Aurora Neon Glow panels */
.shiny-plot-output,
.plotly,
.plot-container,
.html-widget,
.html-widget-output {
  background: transparent !important;
}
.shiny-plot-output img {
  background: transparent !important;
}

.content-panel {
        background: var(--panel);
        border: 1px solid var(--border);
        border-radius: 16px;
        padding: 21px;
        margin-bottom: 18px;
        box-shadow: var(--shadow);
        animation: riseIn .45s ease both;
      }

      .section-kicker {
        color: var(--cyan) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 2px;
        text-transform: uppercase;
        margin-bottom: 7px;
      }

      .section-title {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 19px;
        font-weight: 700;
        margin: 0 0 7px;
      }

      .section-copy {
        color: var(--muted) !important;
        font-size: 12px;
        line-height: 1.65;
        margin-bottom: 16px;
      }

      .metric-tile {
        border: 1px solid var(--border);
        border-radius: 13px;
        padding: 17px;
        background: var(--panel-solid);
        min-height: 118px;
        transition: all .2s ease;
      }

      .metric-tile:hover {
        transform: translateY(-3px);
        border-color: var(--cyan);
      }

      .metric-tile .tile-icon {
        font-size: 19px;
        margin-bottom: 10px;
      }

      .metric-tile .tile-name {
        color: var(--muted) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: .9px;
      }

      .metric-tile .tile-desc {
        color: var(--text) !important;
        font-size: 12px;
        margin-top: 5px;
      }

      .info-banner {
        background: #45D9F512;
        border: 1px solid #45D9F533;
        border-left: 3px solid var(--cyan);
        border-radius: 10px;
        padding: 13px 15px;
        color: var(--text) !important;
        font-size: 12px;
        line-height: 1.6;
        margin-bottom: 17px;
      }

      /* Vertical navigation */
      .navlist {
        background: transparent !important;
      }

      .navlist > li {
        margin-bottom: 5px;
      }

      .navlist > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 10px !important;
        padding: 12px 13px !important;
        font-size: 12px;
        font-weight: 700;
        transition: all .2s ease;
      }

      .navlist > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-color: var(--border) !important;
        transform: translateX(3px);
      }

      .navlist > li.active > a,
      .navlist > li.active > a:hover {
        color: var(--cyan) !important;
        background: #45D9F51A !important;
        border: 1px solid #45D9F540 !important;
        box-shadow: inset 3px 0 0 var(--cyan), 0 0 18px #45D9F50F;
      }

      /* Light-mode fix for Shiny navlistPanel sidebar.
         navlistPanel renders Bootstrap nav-pills; these selectors
         target the actual sidebar links even when .navlist is absent. */
      body.light-mode .nav-pills > li > a,
      body.light-mode ul#main_tabs > li > a {
        color: #526780 !important;
        background: transparent !important;
      }

      body.light-mode .nav-pills > li > a:hover,
      body.light-mode ul#main_tabs > li > a:hover {
        color: #14243B !important;
        background: #DCEAF7 !important;
        border-color: #2E4D7329 !important;
      }

      body.light-mode .nav-pills > li.active > a,
      body.light-mode .nav-pills > li.active > a:hover,
      body.light-mode ul#main_tabs > li.active > a,
      body.light-mode ul#main_tabs > li.active > a:hover {
        color: #12324A !important;
        background: #45D9F538 !important;
        border: 1px solid #2391AF4C !important;
        box-shadow: inset 3px 0 0 #159DB8;
      }

      /* Nested tabs */
      .nav-tabs {
        border-bottom: 1px solid var(--border) !important;
        gap: 5px;
        margin-bottom: 16px;
      }

      .nav-tabs > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 8px 8px 0 0 !important;
        font-size: 11px;
        font-weight: 700;
        padding: 10px 13px;
      }

      .nav-tabs > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover {
        background: transparent !important;
        color: var(--cyan) !important;
        border: 1px solid transparent !important;
        border-bottom: 2px solid var(--cyan) !important;
      }

      /* Controls */
      label {
        color: var(--muted) !important;
        font-size: 11px;
        font-weight: 700;
      }

      .form-control,
      .selectize-input {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
        border-radius: 9px !important;
        box-shadow: none !important;
      }

      .selectize-dropdown {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      .selectize-dropdown .option {
        color: var(--text) !important;
      }

      .selectize-dropdown .active {
        background: #45D9F526 !important;
      }

      /* Let the MLE selectize menu extend beyond the glass panel. */
      .mle-controls-panel {
        overflow: visible !important;
        position: relative !important;
        z-index: 100 !important;
      }
      .mle-controls-panel .selectize-dropdown,
      .mle-controls-panel .selectize-dropdown-content {
        z-index: 10000 !important;
      }
      .mle-controls-panel .selectize-control {
        position: relative !important;
        z-index: 10001 !important;
      }

      .btn-default {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      /* Tables */
      .dataTables_wrapper {
        color: var(--muted) !important;
        font-size: 12px;
      }

      table.dataTable {
        border-collapse: collapse !important;
        color: var(--text) !important;
      }

      table.dataTable thead th {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-bottom: 1px solid var(--border) !important;
      }

      table.dataTable tbody tr,
      table.dataTable tbody td {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border-color: var(--border) !important;
      }

      table.dataTable tbody tr:hover td {
        background: var(--panel-hover) !important;
      }

      .dataTables_info,
      .dataTables_paginate {
        color: var(--muted) !important;
      }

      /* Plot containers */
      .plotly,
      .plot-container {
        border-radius: 10px;
      }

      /* Footer */
      .app-footer {
        text-align: center;
        padding: 23px 10px 30px;
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 700;
        letter-spacing: 1.5px;
      }

      /* Responsive */
      @media (max-width: 900px) {
        .container-fluid {
          padding-left: 12px;
          padding-right: 12px;
        }

        .hero-orbit {
          opacity: .25;
          right: -35px;
        }

        .topbar {
          flex-wrap: wrap;
        }

        .navlist > li > a {
          padding: 9px !important;
        }
      }

      @media (prefers-reduced-motion: reduce) {
        *, *:before, *:after {
          animation-duration: .01ms !important;
          animation-iteration-count: 1 !important;
          transition-duration: .01ms !important;
        }
      }
      /* ======================================================
         PREMIUM AURORA / GLASS FINISH
         ====================================================== */
      body {
        background-color: var(--bg) !important;
        background-image:
          radial-gradient(ellipse at 12% 8%, #45D9F51F, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF24, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43D9A312, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: auto, auto, auto, 42px 42px, 42px 42px !important;
      }

      body.light-mode {
        background-image:
          radial-gradient(ellipse at 12% 8%, #45A0DC21, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF1F, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43BEA314, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
      }

      .ambient {
        opacity: .23;
        filter: blur(115px);
      }
      .ambient.one { background: #24BFEA; }
      .ambient.two { background: #906BFF; opacity: .20; }
      .ambient.three { background: #27D6B0; opacity: .15; }
      body.light-mode .ambient { opacity: .10; }

      .topbar {
        border-bottom: 1px solid #7DA5DC38;
        box-shadow: 0 12px 35px -30px #45D9F5A6;
      }
      .brand-mark {
        background: linear-gradient(135deg, #45D9F5 0%, #7A8CFF 52%, #C18BFF 100%) !important;
        box-shadow: 0 0 24px #45D9F547, 0 0 42px #A18BFF29 !important;
      }

      .hero {
        border: 1px solid #68CDF561 !important;
        background:
          radial-gradient(ellipse at 82% 10%, #AD84FF59, transparent 30%),
          radial-gradient(ellipse at 12% 110%, #28D0D645, transparent 42%),
          linear-gradient(118deg, #10233B 0%, #153D59 48%, #302D5B 100%) !important;
        box-shadow: 0 20px 55px #00000033, 0 0 32px #45D9F51A, inset 0 1px 0 #FFFFFF21 !important;
      }

/* GA2 component aliases: use the exact GA1 visual tokens and effects. */
.ga2-topbar { display:flex; align-items:center; justify-content:space-between; gap:16px; padding:18px 4px 20px; border-bottom:1px solid var(--border); margin-bottom:22px; animation:riseIn .55s ease both; }
.ga2-brand { display:flex; align-items:center; gap:13px; }
.ga2-brand-mark { width:43px; height:43px; border-radius:13px; display:flex; align-items:center; justify-content:center; color:#071421; font-size:21px; font-weight:900; background:linear-gradient(135deg,var(--cyan),var(--purple)); box-shadow:0 0 24px #45D9F540; }
.ga2-brand-name { font-family:'Space Grotesk',sans-serif; color:var(--text)!important; font-size:17px; font-weight:700; letter-spacing:.3px; }
.ga2-brand-sub { color:var(--muted)!important; font-size:10px; letter-spacing:1.7px; margin-top:3px; }
.hero-banner { position:relative; overflow:hidden; border:1px solid #68CDF561!important; border-radius:20px; padding:28px 30px; margin:8px 0 20px; background:radial-gradient(ellipse at 82% 10%,#AD84FF59,transparent 30%),radial-gradient(ellipse at 12% 110%,#28D0D645,transparent 42%),linear-gradient(118deg,#10233B 0%,#153D59 48%,#302D5B 100%)!important; box-shadow:0 20px 55px #00000033,0 0 32px #45D9F51A,inset 0 1px 0 #FFFFFF21!important; animation:riseIn .65s ease both; }
.hero-banner h2 { color:#fff!important; font-family:'Space Grotesk',sans-serif; font-size:clamp(29px,4vw,43px); line-height:1.12; font-weight:700; margin:0 0 10px; }
.hero-banner p { color:#C5D5EA!important; font-size:13px; line-height:1.7; max-width:760px; }
.navbar.navbar-default { background:var(--panel-solid)!important; border:1px solid var(--border)!important; box-shadow:var(--shadow)!important; }
.navbar-default .navbar-brand { color:var(--text)!important; font-family:'Space Grotesk',sans-serif; font-weight:700; }
.navbar-default .navbar-nav>li>a { color:var(--muted)!important; }
.navbar-default .navbar-nav>li>a:hover { color:var(--cyan)!important; background:var(--panel-hover)!important; }
.navbar-default .navbar-nav>.active>a,
.navbar-default .navbar-nav>.active>a:hover { color:var(--cyan)!important; background:#45D9F51A!important; border-color:#45D9F540!important; }
.well { background:var(--panel)!important; color:var(--text)!important; border:1px solid var(--border)!important; border-radius:16px!important; box-shadow:var(--shadow)!important; }
h1,h2,h3,h4,h5 { color:var(--text)!important; }
label,.control-label,p,li { color:var(--muted); }
.form-control,.selectize-input { background:var(--panel-solid)!important; color:var(--text)!important; border:1px solid var(--border)!important; border-radius:9px!important; box-shadow:none!important; }
.btn-primary { color:#071421!important; font-weight:800!important; border:0!important; border-radius:10px!important; background:linear-gradient(110deg,#45D9F5,#68B9F8)!important; }
.dataTables_wrapper { color:var(--muted)!important; }
table.dataTable thead th { background:var(--panel-hover)!important; color:var(--cyan)!important; border-bottom:1px solid var(--border)!important; }
table.dataTable tbody tr,table.dataTable tbody td { background:var(--panel-solid)!important; color:var(--text)!important; border-color:var(--border)!important; }
.shiny-plot-output,.shiny-plot-output img,.plotly,.plot-container,.html-widget,.html-widget-output,.svg-container,.main-svg { background:transparent!important; }
.shiny-plot-output { border-radius:12px; }
.plotly .main-svg { background:transparent!important; }\n      .plotly .main-svg .bg { fill:transparent!important; }\n      .plotly .bglayer rect { fill:transparent!important; }
"


# ============================================================
# 8. MAIN USER INTERFACE
# IMPORTANT:
# Every direct navbarPage child is a tabPanel().
# ============================================================

# ============================================================
# 8. MAIN USER INTERFACE — GA1 AURORA DESIGN / GA2 CONTENT
# ============================================================

ui <- fluidPage(
  tags$head(
    tags$title("Bangkok Climate Intelligence | STS3409 GA2"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=Space+Grotesk:wght@500;600;700&display=swap", rel = "stylesheet"),
    tags$style(HTML("
      :root {
        --bg: #080E1B;
        --bg-soft: #0D1728;
        --panel: #111D31EB;
        --panel-solid: #111D31;
        --panel-hover: #172740;
        --text: #F1F6FF;
        --muted: #A8B7D0;
        --muted-2: #778AA8;
        --border: #84A4CD30;
        --cyan: #45D9F5;
        --blue: #568BFF;
        --purple: #A18BFF;
        --coral: #FF9278;
        --green: #43D9A3;
        --gold: #FFD166;
        --shadow: 0 14px 38px #0000003D;
        --grid: #5B8BC013;
      }

      body.light-mode {
        --bg: #EDF3FA;
        --bg-soft: #E4ECF6;
        --panel: #FFFFFFF5;
        --panel-solid: #FFFFFF;
        --panel-hover: #F1F6FC;
        --text: #14243B;
        --muted: #526780;
        --muted-2: #71839A;
        --border: #2E4D7329;
        --shadow: 0 12px 32px #223B5B17;
        --grid: #37649613;
      }

      html, body {
        min-height: 100%;
        background: var(--bg) !important;
        color: var(--text) !important;
        font-family: 'Inter', sans-serif;
        transition: background .3s ease, color .3s ease;
      }

      body {
        background-image:
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: 42px 42px;
        background-attachment: fixed;
      }

      .container-fluid {
        padding-left: 24px;
        padding-right: 24px;
      }

      /* Ambient aurora */
      .ambient {
        position: fixed;
        z-index: 0;
        pointer-events: none;
        width: 420px;
        height: 420px;
        border-radius: 50%;
        filter: blur(100px);
        opacity: .13;
        animation: aurora 16s ease-in-out infinite alternate;
      }

      .ambient.one {
        background: #168FCA;
        top: -170px;
        left: 20%;
      }

      .ambient.two {
        background: #7954D9;
        top: 38%;
        right: -220px;
        animation-delay: -7s;
      }

      .ambient.three {
        background: #16BFA5;
        bottom: -250px;
        left: 8%;
        animation-delay: -11s;
      }

      @keyframes aurora {
        0% { transform: translate3d(0,0,0) scale(.85); }
        50% { transform: translate3d(65px,35px,0) scale(1.12); }
        100% { transform: translate3d(-35px,75px,0) scale(.95); }
      }

      @keyframes riseIn {
        from { opacity: 0; transform: translateY(18px); }
        to { opacity: 1; transform: translateY(0); }
      }

      @keyframes glowPulse {
        0%, 100% { box-shadow: 0 0 12px #45D9F514; }
        50% { box-shadow: 0 0 25px #45D9F538; }
      }

      @keyframes scan {
        0% { transform: translateX(-130%); }
        100% { transform: translateX(230%); }
      }

      @keyframes countPop {
        from { opacity: .25; transform: translateY(7px); }
        to { opacity: 1; transform: translateY(0); }
      }

      .app-shell {
        position: relative;
        z-index: 1;
      }

      /* Header */
      .topbar {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 16px;
        padding: 18px 4px 20px;
        border-bottom: 1px solid var(--border);
        margin-bottom: 22px;
        animation: riseIn .55s ease both;
      }

      .brand-lockup {
        display: flex;
        align-items: center;
        gap: 13px;
      }

      .brand-mark {
        width: 43px;
        height: 43px;
        border-radius: 13px;
        display: flex;
        align-items: center;
        justify-content: center;
        color: #071421;
        font-size: 21px;
        font-weight: 900;
        background: linear-gradient(135deg, var(--cyan), var(--purple));
        box-shadow: 0 0 24px #45D9F540;
      }

      .brand-name {
        font-family: 'Space Grotesk', sans-serif;
        color: var(--text) !important;
        font-size: 17px;
        font-weight: 700;
        letter-spacing: .3px;
      }

      .brand-sub {
        color: var(--muted) !important;
        font-size: 10px;
        letter-spacing: 1.7px;
        margin-top: 3px;
      }

      .system-status {
        display: inline-flex;
        align-items: center;
        gap: 7px;
        color: var(--green);
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 1.2px;
        padding: 8px 11px;
        border: 1px solid #43D9A347;
        background: #43D9A312;
        border-radius: 30px;
      }

      .status-dot {
        width: 7px;
        height: 7px;
        background: var(--green);
        border-radius: 50%;
        box-shadow: 0 0 10px var(--green);
        animation: glowPulse 2s infinite;
      }

      .theme-switch {
        border: 1px solid var(--border) !important;
        border-radius: 10px !important;
        color: var(--text) !important;
        background: var(--panel) !important;
        padding: 9px 14px !important;
        font-weight: 700 !important;
        transition: all .2s ease !important;
      }

      .theme-switch:hover {
        border-color: var(--cyan) !important;
        box-shadow: 0 0 18px #45D9F526;
        transform: translateY(-2px);
      }

      /* Hero */
      .hero {
        position: relative;
        overflow: hidden;
        border: 1px solid #45D9F540;
        border-radius: 20px;
        padding: 28px 30px;
        margin-bottom: 20px;
        background:
          radial-gradient(circle at 82% 15%, #A18BFF38, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F52B, transparent 34%),
          linear-gradient(115deg, #101D34 0%, #122B45 55%, #172344 100%);
        box-shadow: var(--shadow), 0 0 32px #45D9F50F;
        animation: riseIn .65s ease both;
      }

      body.light-mode .hero {
        background:
          radial-gradient(circle at 82% 15%, #A18BFF3B, transparent 27%),
          radial-gradient(circle at 72% 110%, #45D9F540, transparent 34%),
          linear-gradient(115deg, #173A5A 0%, #155A78 55%, #343A70 100%);
      }

      .hero:after {
        content: '';
        position: absolute;
        top: 0;
        left: -50%;
        width: 35%;
        height: 100%;
        background: linear-gradient(90deg, transparent, #FFFFFF0E, transparent);
        transform: skewX(-20deg);
        animation: scan 8s ease-in-out infinite;
        pointer-events: none;
      }

      .hero-kicker {
        color: var(--cyan) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: 2.4px;
        margin-bottom: 12px;
      }

      .hero-title {
        font-family: 'Space Grotesk', sans-serif;
        font-size: clamp(29px, 4vw, 43px);
        line-height: 1.12;
        font-weight: 700;
        color: #FFFFFF !important;
        margin: 0 0 10px;
      }

      .hero-copy {
        color: #C5D5EA !important;
        font-size: 13px;
        line-height: 1.7;
        max-width: 680px;
      }

      .hero-meta {
        margin-top: 17px;
        color: #AFC6E0 !important;
        font-size: 10px;
        font-weight: 700;
        letter-spacing: 1.1px;
      }

      .hero-orbit {
        width: 145px;
        height: 145px;
        border: 1px solid #45D9F54C;
        border-radius: 50%;
        position: absolute;
        right: 8%;
        top: 14px;
        box-shadow: 0 0 0 17px #45D9F509,
                    0 0 0 36px #A18BFF09;
        animation: orbitPulse 5s ease-in-out infinite;
      }

      .hero-orbit:before {
        content: '';
        position: absolute;
        width: 9px;
        height: 9px;
        background: var(--cyan);
        border-radius: 50%;
        top: 15px;
        left: 28px;
        box-shadow: 0 0 15px var(--cyan);
      }

      @keyframes orbitPulse {
        0%, 100% { transform: scale(.96); opacity: .65; }
        50% { transform: scale(1.04); opacity: 1; }
      }

      /* KPI cards */
      .kpi-card {
        position: relative;
        overflow: hidden;
        min-height: 128px;
        padding: 17px 18px;
        margin-bottom: 17px;
        border-radius: 15px;
        border: 1px solid var(--border);
        background: var(--panel);
        box-shadow: var(--shadow);
        transition: transform .25s ease, border-color .25s ease, box-shadow .25s ease;
        animation: riseIn .7s ease both;
      }

      .kpi-card:hover {
        transform: translateY(-5px);
        border-color: var(--kpi-color);
        box-shadow: 0 12px 30px #00000033, 0 0 20px color-mix(in srgb, var(--kpi-color) 20%, transparent);
      }

      .kpi-card:before {
        content: '';
        position: absolute;
        height: 2px;
        left: 0;
        top: 0;
        width: 100%;
        background: linear-gradient(90deg, transparent, var(--kpi-color), transparent);
      }

      .kpi-icon {
        color: var(--kpi-color);
        font-size: 18px;
        margin-bottom: 11px;
      }

      .kpi-label {
        color: var(--muted) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 1.35px;
        text-transform: uppercase;
      }

      .kpi-value {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 25px;
        font-weight: 700;
        margin-top: 5px;
      }

      .kpi-note {
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 600;
        letter-spacing: .25px;
        margin-top: 5px;
      }

      .kpi-cyan { --kpi-color: #45D9F5; }
      .kpi-purple { --kpi-color: #A18BFF; }
      .kpi-coral { --kpi-color: #FF9278; }
      .kpi-green { --kpi-color: #43D9A3; }

      .count-up {
        display: inline-block;
        animation: countPop .45s ease both;
      }

      /* Main panels */
      /* Transparent plot canvases: preserve the Aurora Neon Glow panels */
.shiny-plot-output,
.plotly,
.plot-container,
.html-widget,
.html-widget-output {
  background: transparent !important;
}
.shiny-plot-output img {
  background: transparent !important;
}

.content-panel {
        background: var(--panel);
        border: 1px solid var(--border);
        border-radius: 16px;
        padding: 21px;
        margin-bottom: 18px;
        box-shadow: var(--shadow);
        animation: riseIn .45s ease both;
      }

      .section-kicker {
        color: var(--cyan) !important;
        font-size: 9px;
        font-weight: 800;
        letter-spacing: 2px;
        text-transform: uppercase;
        margin-bottom: 7px;
      }

      .section-title {
        color: var(--text) !important;
        font-family: 'Space Grotesk', sans-serif;
        font-size: 19px;
        font-weight: 700;
        margin: 0 0 7px;
      }

      .section-copy {
        color: var(--muted) !important;
        font-size: 12px;
        line-height: 1.65;
        margin-bottom: 16px;
      }

      .metric-tile {
        border: 1px solid var(--border);
        border-radius: 13px;
        padding: 17px;
        background: var(--panel-solid);
        min-height: 118px;
        transition: all .2s ease;
      }

      .metric-tile:hover {
        transform: translateY(-3px);
        border-color: var(--cyan);
      }

      .metric-tile .tile-icon {
        font-size: 19px;
        margin-bottom: 10px;
      }

      .metric-tile .tile-name {
        color: var(--muted) !important;
        font-size: 10px;
        font-weight: 800;
        letter-spacing: .9px;
      }

      .metric-tile .tile-desc {
        color: var(--text) !important;
        font-size: 12px;
        margin-top: 5px;
      }

      .info-banner {
        background: #45D9F512;
        border: 1px solid #45D9F533;
        border-left: 3px solid var(--cyan);
        border-radius: 10px;
        padding: 13px 15px;
        color: var(--text) !important;
        font-size: 12px;
        line-height: 1.6;
        margin-bottom: 17px;
      }

      /* Vertical navigation */
      .navlist {
        background: transparent !important;
      }

      .navlist > li {
        margin-bottom: 5px;
      }

      .navlist > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 10px !important;
        padding: 12px 13px !important;
        font-size: 12px;
        font-weight: 700;
        transition: all .2s ease;
      }

      .navlist > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-color: var(--border) !important;
        transform: translateX(3px);
      }

      .navlist > li.active > a,
      .navlist > li.active > a:hover {
        color: var(--cyan) !important;
        background: #45D9F51A !important;
        border: 1px solid #45D9F540 !important;
        box-shadow: inset 3px 0 0 var(--cyan), 0 0 18px #45D9F50F;
      }

      /* Light-mode fix for Shiny navlistPanel sidebar.
         navlistPanel renders Bootstrap nav-pills; these selectors
         target the actual sidebar links even when .navlist is absent. */
      body.light-mode .nav-pills > li > a,
      body.light-mode ul#main_tabs > li > a {
        color: #526780 !important;
        background: transparent !important;
      }

      body.light-mode .nav-pills > li > a:hover,
      body.light-mode ul#main_tabs > li > a:hover {
        color: #14243B !important;
        background: #DCEAF7 !important;
        border-color: #2E4D7329 !important;
      }

      body.light-mode .nav-pills > li.active > a,
      body.light-mode .nav-pills > li.active > a:hover,
      body.light-mode ul#main_tabs > li.active > a,
      body.light-mode ul#main_tabs > li.active > a:hover {
        color: #12324A !important;
        background: #45D9F538 !important;
        border: 1px solid #2391AF4C !important;
        box-shadow: inset 3px 0 0 #159DB8;
      }

      /* Nested tabs */
      .nav-tabs {
        border-bottom: 1px solid var(--border) !important;
        gap: 5px;
        margin-bottom: 16px;
      }

      .nav-tabs > li > a {
        color: var(--muted) !important;
        border: 1px solid transparent !important;
        border-radius: 8px 8px 0 0 !important;
        font-size: 11px;
        font-weight: 700;
        padding: 10px 13px;
      }

      .nav-tabs > li > a:hover {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover {
        background: transparent !important;
        color: var(--cyan) !important;
        border: 1px solid transparent !important;
        border-bottom: 2px solid var(--cyan) !important;
      }

      /* Controls */
      label {
        color: var(--muted) !important;
        font-size: 11px;
        font-weight: 700;
      }

      .form-control,
      .selectize-input {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
        border-radius: 9px !important;
        box-shadow: none !important;
      }

      .selectize-dropdown {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      .selectize-dropdown .option {
        color: var(--text) !important;
      }

      .selectize-dropdown .active {
        background: #45D9F526 !important;
      }

      /* Let the MLE selectize menu extend beyond the glass panel. */
      .mle-controls-panel {
        overflow: visible !important;
        position: relative !important;
        z-index: 100 !important;
      }
      .mle-controls-panel .selectize-dropdown,
      .mle-controls-panel .selectize-dropdown-content {
        z-index: 10000 !important;
      }
      .mle-controls-panel .selectize-control {
        position: relative !important;
        z-index: 10001 !important;
      }

      .btn-default {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border: 1px solid var(--border) !important;
      }

      /* Tables */
      .dataTables_wrapper {
        color: var(--muted) !important;
        font-size: 12px;
      }

      table.dataTable {
        border-collapse: collapse !important;
        color: var(--text) !important;
      }

      table.dataTable thead th {
        background: var(--panel-hover) !important;
        color: var(--cyan) !important;
        border-bottom: 1px solid var(--border) !important;
      }

      table.dataTable tbody tr,
      table.dataTable tbody td {
        background: var(--panel-solid) !important;
        color: var(--text) !important;
        border-color: var(--border) !important;
      }

      table.dataTable tbody tr:hover td {
        background: var(--panel-hover) !important;
      }

      .dataTables_info,
      .dataTables_paginate {
        color: var(--muted) !important;
      }

      /* Plot containers */
      .plotly,
      .plot-container {
        border-radius: 10px;
      }

      /* Footer */
      .app-footer {
        text-align: center;
        padding: 23px 10px 30px;
        color: var(--muted-2) !important;
        font-size: 9px;
        font-weight: 700;
        letter-spacing: 1.5px;
      }

      /* Responsive */
      @media (max-width: 900px) {
        .container-fluid {
          padding-left: 12px;
          padding-right: 12px;
        }

        .hero-orbit {
          opacity: .25;
          right: -35px;
        }

        .topbar {
          flex-wrap: wrap;
        }

        .navlist > li > a {
          padding: 9px !important;
        }
      }

      @media (prefers-reduced-motion: reduce) {
        *, *:before, *:after {
          animation-duration: .01ms !important;
          animation-iteration-count: 1 !important;
          transition-duration: .01ms !important;
        }
      }
      /* ======================================================
         PREMIUM AURORA / GLASS FINISH
         ====================================================== */
      body {
        background-color: var(--bg) !important;
        background-image:
          radial-gradient(ellipse at 12% 8%, #45D9F51F, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF24, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43D9A312, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
        background-size: auto, auto, auto, 42px 42px, 42px 42px !important;
      }

      body.light-mode {
        background-image:
          radial-gradient(ellipse at 12% 8%, #45A0DC21, transparent 34%),
          radial-gradient(ellipse at 88% 18%, #A18BFF1F, transparent 32%),
          radial-gradient(ellipse at 52% 92%, #43BEA314, transparent 38%),
          linear-gradient(var(--grid) 1px, transparent 1px),
          linear-gradient(90deg, var(--grid) 1px, transparent 1px) !important;
      }

      .ambient {
        opacity: .23;
        filter: blur(115px);
      }
      .ambient.one { background: #24BFEA; }
      .ambient.two { background: #906BFF; opacity: .20; }
      .ambient.three { background: #27D6B0; opacity: .15; }
      body.light-mode .ambient { opacity: .10; }

      .topbar {
        border-bottom: 1px solid #7DA5DC38;
        box-shadow: 0 12px 35px -30px #45D9F5A6;
      }
      .brand-mark {
        background: linear-gradient(135deg, #45D9F5 0%, #7A8CFF 52%, #C18BFF 100%) !important;
        box-shadow: 0 0 24px #45D9F547, 0 0 42px #A18BFF29 !important;
      }

      .hero {
        border: 1px solid #68CDF561 !important;
        background:
          radial-gradient(ellipse at 82% 10%, #AD84FF59, transparent 30%),
          radial-gradient(ellipse at 12% 110%, #28D0D645, transparent 42%),
          linear-gradient(118deg, #10233B 0%, #153D59 48%, #302D5B 100%) !important;
        box-shadow: 0 20px 55px #00000033, 0 0 32px #45D9F51A, inset 0 1px 0 #FFFFFF21 !important;
      }
      body.light-mode .hero {
        background:
          radial-gradient(ellipse at 82% 10%, #AD84FF4C, transparent 30%),
          radial-gradient(ellipse at 12% 110%, #28D0D640, transparent 42%),
          linear-gradient(118deg, #173A5A 0%, #155A78 48%, #403B78 100%) !important;
      }

      /* Climate cards: warm / rain / wind / humidity */
      .kpi-card {
        border: 1px solid #94B1DC3D !important;
        background: linear-gradient(145deg, #1B2B43F5, #0E182AED) !important;
        box-shadow: 0 16px 38px #00000030, inset 0 1px 0 #FFFFFF12 !important;
        backdrop-filter: blur(18px);
        -webkit-backdrop-filter: blur(18px);
      }
      .kpi-card.kpi-purple {
        --kpi-color: #FF9B72;
        background: radial-gradient(ellipse at 100% 0%, #FF916830, transparent 48%), linear-gradient(145deg, #2D2736F7, #141B2BF5) !important;
      }
      .kpi-card.kpi-coral {
        --kpi-color: #54DDF5;
        background: radial-gradient(ellipse at 100% 0%, #45D9F530, transparent 48%), linear-gradient(145deg, #193042F7, #111C2EF5) !important;
      }
      .kpi-card.kpi-cyan {
        --kpi-color: #5BE0B6;
        background: radial-gradient(ellipse at 100% 0%, #43D9A32B, transparent 48%), linear-gradient(145deg, #183136F7, #111D2DF5) !important;
      }
      .kpi-card.kpi-green {
        --kpi-color: #B39AFF;
        background: radial-gradient(ellipse at 100% 0%, #A18BFF33, transparent 48%), linear-gradient(145deg, #282542F7, #131B2FF5) !important;
      }
      .kpi-icon {
        filter: drop-shadow(0 0 9px var(--kpi-color));
        font-size: 20px !important;
      }
      .kpi-value { text-shadow: 0 0 20px #B4D2FF1F; }
      .kpi-card:hover {
        transform: translateY(-6px) scale(1.012);
        border-color: var(--kpi-color) !important;
        box-shadow: 0 20px 42px #00000040, 0 0 26px color-mix(in srgb, var(--kpi-color) 24%, transparent) !important;
      }
      .kpi-card:after {
        content: '';
        position: absolute;
        width: 120px;
        height: 120px;
        right: -55px;
        bottom: -72px;
        border-radius: 50%;
        background: var(--kpi-color);
        opacity: .10;
        filter: blur(34px);
        pointer-events: none;
      }
      body.light-mode .kpi-card {
        background: linear-gradient(145deg, #FFFFFFF7, #EFF5FDF0) !important;
        box-shadow: 0 14px 34px #253D5F1A, inset 0 1px 0 #FFFFFFE6 !important;
      }
      body.light-mode .kpi-card.kpi-purple { background: radial-gradient(ellipse at 100% 0%, #FF916821, transparent 48%), linear-gradient(145deg,#fff,#f7f2f0) !important; }
      body.light-mode .kpi-card.kpi-coral { background: radial-gradient(ellipse at 100% 0%, #45D9F524, transparent 48%), linear-gradient(145deg,#fff,#f0f8fc) !important; }
      body.light-mode .kpi-card.kpi-cyan { background: radial-gradient(ellipse at 100% 0%, #43D9A321, transparent 48%), linear-gradient(145deg,#fff,#f0f8f5) !important; }
      body.light-mode .kpi-card.kpi-green { background: radial-gradient(ellipse at 100% 0%, #A18BFF24, transparent 48%), linear-gradient(145deg,#fff,#f5f2fc) !important; }

      .content-panel, .metric-tile {
        background: linear-gradient(145deg, #16243AF0, #0D1728EB) !important;
        border: 1px solid #87A9D738 !important;
        box-shadow: 0 16px 40px #00000029, inset 0 1px 0 #FFFFFF0E !important;
        backdrop-filter: blur(16px);
        -webkit-backdrop-filter: blur(16px);
      }
      .content-panel:hover { border-color: #45D9F54C !important; }
      .metric-tile {
        background: radial-gradient(ellipse at 100% 0%, #45D9F517, transparent 55%), #152338E0 !important;
      }
      body.light-mode .content-panel,
      body.light-mode .metric-tile {
        background: linear-gradient(145deg, #FFFFFFF7, #F2F7FDF0) !important;
        box-shadow: 0 14px 34px #253D5F14, inset 0 1px 0 #FFFFFFF2 !important;
      }

      .navlist > li.active > a,
      .navlist > li.active > a:hover {
        background: linear-gradient(100deg, #45D9F530, #A18BFF24) !important;
        box-shadow: inset 3px 0 0 var(--cyan), 0 0 22px #45D9F517 !important;
      }
      .theme-switch { box-shadow: 0 5px 20px #45D9F512 !important; }
      .info-banner {
        background: linear-gradient(100deg, #45D9F51A, #A18BFF14) !important;
        box-shadow: inset 0 1px 0 #FFFFFF0F;
      }

      @media (max-width: 900px) {
        .kpi-card { min-height: 118px; }
      }
      /* ======================================================
         AURORA GLASS — HIGH-CONTRAST VISUAL PASS
         Stronger gradients, lighting and depth (dark + light)
         ====================================================== */
      html, body {
        background-color: #080D19 !important;
        background-image:
          radial-gradient(ellipse 65% 48% at 8% 0%, #00CFFF38, transparent 70%),
          radial-gradient(ellipse 55% 50% at 100% 12%, #995BFF40, transparent 68%),
          radial-gradient(ellipse 60% 45% at 55% 100%, #00BEA021, transparent 70%),
          linear-gradient(135deg, #080D19 0%, #11182B 48%, #0A1020 100%) !important;
        background-attachment: fixed !important;
      }
      body.light-mode, body.light-mode html {
        background-color: #EAF0FA !important;
        background-image:
          radial-gradient(ellipse 60% 45% at 5% 0%, #00AEDC2E, transparent 70%),
          radial-gradient(ellipse 55% 45% at 100% 8%, #9970FF2E, transparent 70%),
          linear-gradient(135deg, #F4F7FC 0%, #E8EEF8 55%, #F4F0FA 100%) !important;
      }
      .app-shell { isolation: isolate; }
      .ambient.one { opacity:.34 !important; filter:blur(125px) !important; }
      .ambient.two { opacity:.31 !important; filter:blur(135px) !important; }
      .ambient.three { opacity:.23 !important; filter:blur(140px) !important; }

      .topbar {
        background: linear-gradient(100deg, #0F1C31B8, #1C1A3A7A) !important;
        border: 1px solid #7FB4EB33 !important;
        border-radius: 18px !important;
        padding: 16px 18px 18px !important;
        box-shadow: 0 12px 40px #0000002E, inset 0 1px 0 #FFFFFF1A !important;
        backdrop-filter: blur(22px) saturate(145%);
      }
      body.light-mode .topbar {
        background: linear-gradient(110deg,#FFFFFFD1,#EDE7FFB2) !important;
        border-color: #5E7EB133 !important;
        box-shadow: 0 12px 34px #344C781A, inset 0 1px 0 #fff !important;
      }

      .hero {
        position:relative !important;
        border:1px solid #72DCFF94 !important;
        background:
          radial-gradient(ellipse at 88% 0%,#BE6FFF80,transparent 34%),
          radial-gradient(ellipse at 5% 100%,#00E0E061,transparent 42%),
          linear-gradient(118deg,#10253F 0%,#124D68 42%,#393064 100%) !important;
        box-shadow: 0 22px 65px #0000004C, 0 0 30px #37D2FF2E, 0 0 75px #995BFF1F, inset 0 1px 0 #FFFFFF3D !important;
      }
      .hero:before {
        content:''; position:absolute; inset:0; pointer-events:none; border-radius:inherit;
        background:linear-gradient(115deg,transparent 20%,#FFFFFF1A 48%,transparent 68%);
        opacity:.65;
      }
      body.light-mode .hero {
        background:
          radial-gradient(ellipse at 88% 0%,#BE91FF6B,transparent 34%),
          radial-gradient(ellipse at 5% 100%,#00CDDC4C,transparent 42%),
          linear-gradient(118deg,#17496A 0%,#16738B 44%,#51447F 100%) !important;
        box-shadow:0 20px 48px #37528233,0 0 30px #32BEDC1F,inset 0 1px 0 #FFFFFF59 !important;
      }

      .kpi-card {
        min-height:142px !important;
        border-radius:19px !important;
        position:relative !important;
        overflow:hidden !important;
        border:1px solid #AEC9F447 !important;
        backdrop-filter:blur(24px) saturate(155%) !important;
        -webkit-backdrop-filter:blur(24px) saturate(155%) !important;
        box-shadow:0 18px 42px #00000045,inset 0 1px 0 #FFFFFF2B,inset 0 -1px 0 #FFFFFF09 !important;
        transition:transform .28s ease,box-shadow .28s ease,border-color .28s ease !important;
      }
      .kpi-card:before {
        height:3px !important;
        background:linear-gradient(90deg,transparent,var(--kpi-color),#fff,var(--kpi-color),transparent) !important;
        filter:drop-shadow(0 0 7px var(--kpi-color));
      }
      .kpi-card:after {
        width:190px !important; height:150px !important;
        right:-52px !important; bottom:-88px !important;
        opacity:.28 !important; filter:blur(43px) !important;
      }
      .kpi-card.kpi-purple {
        --kpi-color:#FF9B78;
        background:radial-gradient(ellipse at 95% 0%,#FF7D5B57,transparent 52%),linear-gradient(145deg,#3E2A36FA,#161C2FF7) !important;
      }
      .kpi-card.kpi-coral {
        --kpi-color:#54DDF5;
        background:radial-gradient(ellipse at 95% 0%,#28CDFF57,transparent 52%),linear-gradient(145deg,#193A4EFA,#111D31F7) !important;
      }
      .kpi-card.kpi-cyan {
        --kpi-color:#55E0B6;
        background:radial-gradient(ellipse at 95% 0%,#24E1B14F,transparent 52%),linear-gradient(145deg,#183D3CFA,#101F30F7) !important;
      }
      .kpi-card.kpi-green {
        --kpi-color:#B49AFF;
        background:radial-gradient(ellipse at 95% 0%,#A677FF5C,transparent 52%),linear-gradient(145deg,#312B4FFA,#141C33F7) !important;
      }
      .kpi-icon { font-size:24px !important; filter:drop-shadow(0 0 8px var(--kpi-color)) drop-shadow(0 0 18px var(--kpi-color)) !important; }
      .kpi-label { letter-spacing:1.5px !important; }
      .kpi-value { font-size:29px !important; text-shadow:0 0 22px color-mix(in srgb,var(--kpi-color) 34%,transparent) !important; }
      .kpi-note { color:var(--muted) !important; font-size:10px !important; letter-spacing:.25px; }
      .kpi-card:hover {
        transform:translateY(-7px) scale(1.018) !important;
        border-color:var(--kpi-color) !important;
        box-shadow:0 24px 50px #00000057,0 0 25px color-mix(in srgb,var(--kpi-color) 32%,transparent),inset 0 1px 0 #FFFFFF3D !important;
      }
      body.light-mode .kpi-card {
        border-color:#6A84B33D !important;
        box-shadow:0 17px 38px #2C426C21,inset 0 1px 0 #FFFFFFFA !important;
      }
      body.light-mode .kpi-card.kpi-purple { background:radial-gradient(ellipse at 100% 0%,#FF8B6940,transparent 55%),linear-gradient(145deg,#fff,#fff1ec) !important; }
      body.light-mode .kpi-card.kpi-coral { background:radial-gradient(ellipse at 100% 0%,#45D9F540,transparent 55%),linear-gradient(145deg,#fff,#eafaff) !important; }
      body.light-mode .kpi-card.kpi-cyan { background:radial-gradient(ellipse at 100% 0%,#43D9A33D,transparent 55%),linear-gradient(145deg,#fff,#eafff7) !important; }
      body.light-mode .kpi-card.kpi-green { background:radial-gradient(ellipse at 100% 0%,#A18BFF42,transparent 55%),linear-gradient(145deg,#fff,#f2edff) !important; }

      .content-panel,.metric-tile {
        border-radius:19px !important;
        border:1px solid #9BB9E53D !important;
        background:linear-gradient(140deg,#1D2B44E0,#0D1527E6) !important;
        box-shadow:0 18px 48px #0000003B,inset 0 1px 0 #FFFFFF1F !important;
        backdrop-filter:blur(22px) saturate(140%) !important;
      }
      .content-panel:hover { border-color:#5BD6FF66 !important; box-shadow:0 20px 52px #00000040,0 0 24px #45D9F512,inset 0 1px 0 #FFFFFF24 !important; }
      .metric-tile { background:radial-gradient(ellipse at 100% 0%,#7573FF29,transparent 58%),linear-gradient(145deg,#21314CEB,#101B2FEB) !important; }
      body.light-mode .content-panel,body.light-mode .metric-tile {
        background:linear-gradient(140deg,#FFFFFFEB,#EDF3FDE8) !important;
        border-color:#6581B138 !important;
        box-shadow:0 17px 42px #2F456F1C,inset 0 1px 0 #fff !important;
      }
      .navlist > li.active > a,.navlist > li.active > a:hover {
        background:linear-gradient(100deg,#45D9F53D,#A18BFF3B,#FF92781F) !important;
        border-color:#6CCBFF57 !important;
        box-shadow:inset 3px 0 0 #58DFF5,0 0 25px #59B2FF26 !important;
      }
      .theme-switch { border-radius:12px !important; box-shadow:0 8px 26px #45D9F521,inset 0 1px 0 #FFFFFF26 !important; }
      .info-banner { border-radius:13px !important; background:linear-gradient(100deg,#45D9F521,#A18BFF1F,#FF927812) !important; }
      body.light-mode .info-banner { background:linear-gradient(100deg,#45BEE11F,#A18BFF1A) !important; }

      /* Plotly chart surfaces retain theme contrast while adding depth */
      .plotly, .plot-container { filter:drop-shadow(0 8px 20px #0000001A); }
      @media (max-width:900px) { .kpi-card { min-height:132px !important; } }

      /* NEON AMBIENT LIGHTING + FLOATING GLASS CHARTS */
      html, body {
        background-image:
          radial-gradient(ellipse 58% 48% at 2% 8%, #DB41FF33, transparent 72%),
          radial-gradient(ellipse 52% 48% at 98% 18%, #674CFF38, transparent 70%),
          radial-gradient(ellipse 54% 42% at 62% 100%, #24BCE11F, transparent 72%),
          linear-gradient(135deg,#070812 0%,#0B1020 48%,#100B1D 100%) !important;
        background-attachment:fixed !important;
      }
      body.light-mode {
        background-image:
          radial-gradient(ellipse 58% 48% at 2% 8%, #DB41FF1A, transparent 72%),
          radial-gradient(ellipse 52% 48% at 98% 18%, #674CFF1C, transparent 70%),
          radial-gradient(ellipse 54% 42% at 62% 100%, #24BCE117, transparent 72%),
          linear-gradient(135deg,#F7F5FC 0%,#EDF1FA 48%,#F7F1FA 100%) !important;
      }
      .ambient.one { background:#D946EF !important; opacity:.34 !important; filter:blur(145px) !important; }
      .ambient.two { background:#7657FF !important; opacity:.31 !important; filter:blur(150px) !important; }
      .ambient.three { background:#39CFF0 !important; opacity:.22 !important; filter:blur(150px) !important; }
      body.light-mode .ambient { opacity:.10 !important; }
      .content-panel {
        position:relative !important; overflow:hidden !important;
        background:linear-gradient(145deg,#181930E8,#0B0F1FF0) !important;
        border:1px solid #B097FF38 !important;
        box-shadow:0 22px 55px #00000057,0 0 28px #7E4BFF14,inset 0 1px 0 #FFFFFF1F !important;
      }
      .content-panel:before {
        content:''; position:absolute; inset:0; pointer-events:none; border-radius:inherit;
        background:linear-gradient(120deg,#E152FF0E,transparent 34%,#53B2FF0B 78%,transparent);
      }
      body.light-mode .content-panel {
        background:linear-gradient(145deg,#FFFFFFF0,#F1F1FCED) !important;
        box-shadow:0 18px 42px #3C396E1F,inset 0 1px 0 #FFFFFFFA !important;
      }
      .plotly,.plot-container {
        filter:drop-shadow(0 0 9px #875BFF24) drop-shadow(0 12px 20px #0000002E) !important;
      }
      .plotly .main-svg { overflow:visible !important; }
      .modebar { background:#0F0F226B !important; border-radius:9px !important; }
      body.light-mode .modebar { background:#FFFFFF8C !important; }
      .hero {
        background:radial-gradient(ellipse at 4% 5%,#E248FF59,transparent 35%),
          radial-gradient(ellipse at 95% 100%,#4AC2FF42,transparent 42%),
          linear-gradient(118deg,#17152F 0%,#183A59 48%,#30214E 100%) !important;
        box-shadow:0 25px 70px #00000057,0 0 38px #CB46FF1F,
          0 0 55px #40B8FF1A,inset 0 1px 0 #FFFFFF33 !important;
      }
      body.light-mode .hero { background:linear-gradient(115deg,#51416E 0%,#28617C 52%,#63518A 100%) !important; }

      /* Final override: dropdowns must not be clipped by glass-panel overflow. */
      .content-panel.mle-controls-panel {
        overflow: visible !important;
        position: relative !important;
        z-index: 200 !important;
      }
      .content-panel.mle-controls-panel .selectize-control {
        position: relative !important;
        z-index: 10001 !important;
      }
      .content-panel.mle-controls-panel .selectize-dropdown,
      .content-panel.mle-controls-panel .selectize-dropdown-content {
        z-index: 10002 !important;
      }



      /* =====================================================
         GA2 GLASS FLOATING PANELS - FINAL POLISH
         ===================================================== */
      .ga2-glass-panel,
      .ga2-plot-panel,
      .ga2-table-panel,
      .ga2-output-panel {
        background: linear-gradient(145deg, rgba(17,29,49,.91), rgba(10,20,38,.86)) !important;
        border: 1px solid rgba(112,160,210,.25) !important;
        border-radius: 17px !important;
        box-shadow: 0 16px 38px rgba(0,0,0,.24),
                    inset 0 1px 0 rgba(255,255,255,.045),
                    0 0 22px rgba(69,217,245,.045) !important;
        backdrop-filter: blur(18px);
        -webkit-backdrop-filter: blur(18px);
        padding: 17px 19px !important;
        margin: 12px 0 20px !important;
        overflow: hidden;
      }
      .ga2-plot-panel .shiny-plot-output,
      .ga2-plot-panel .plotly,
      .ga2-plot-panel .html-widget,
      .ga2-plot-panel .html-widget-output {
        background: transparent !important;
      }
      .ga2-table-panel .dataTables_wrapper,
      .ga2-table-panel table.dataTable {
        background: transparent !important;
        color: #EAF2FF !important;
      }
      .ga2-table-panel .dataTables_wrapper .dataTables_length,
      .ga2-table-panel .dataTables_wrapper .dataTables_filter,
      .ga2-table-panel .dataTables_wrapper .dataTables_info,
      .ga2-table-panel .dataTables_wrapper .dataTables_paginate {
        color: #A8B7D0 !important;
      }
      .ga2-table-panel table.dataTable thead th {
        background: rgba(69,217,245,.09) !important;
        color: #45D9F5 !important;
        border-bottom: 1px solid rgba(69,217,245,.25) !important;
      }
      .ga2-table-panel table.dataTable tbody td {
        background: rgba(13,23,40,.42) !important;
        color: #EAF2FF !important;
        border-top: 1px solid rgba(132,164,205,.12) !important;
      }
      .ga2-table-panel table.dataTable tbody tr:hover td {
        background: rgba(69,217,245,.075) !important;
      }
      .ga2-output-panel pre,
      .ga2-output-panel .shiny-text-output {
        background: rgba(5,12,25,.55) !important;
        color: #DCEBFF !important;
        border: 0 !important;
        white-space: pre-wrap;
        overflow-x: auto;
        font-family: 'Consolas', monospace;
        font-size: 12px;
        line-height: 1.65;
      }
      .ga2-plot-panel h4,
      .ga2-table-panel h4 {
        color: #F1F6FF !important;
        margin-top: 0 !important;
      }
      .ga2-glass-panel .form-group label {
        color: #B8C8E0 !important;
      }
      .ga2-glass-panel .help-block {
        color: #91A5C2 !important;
      }
      .ga2-glass-panel .checkbox label {
        color: #D7E4F7 !important;
      }
      .ga2-glass-panel .irs-line,
      .ga2-glass-panel .irs-bar {
        border-radius: 10px !important;
      }
      .ga2-glass-panel .form-control {
        background: rgba(10,22,40,.88) !important;
        border: 1px solid rgba(132,164,205,.22) !important;
        color: #EAF2FF !important;
        border-radius: 10px !important;
      }
      .ga2-glass-panel .btn {
        border-radius: 9px !important;
      }
    ")),
    tags$style(HTML("
      .ga2-kpi-grid { margin-top:6px; margin-bottom:24px; }
      .ga2-kpi-grid .kpi-card { min-height:150px; }
      .ga2-kpi-grid .kpi-value { font-size:27px; }
      .ga2-section-panel { margin-bottom:22px; }
      .shiny-text-output { color:var(--text,#F1F6FF)!important; }
      pre {
        color:var(--text,#F1F6FF)!important;
        background:rgba(8,14,27,.58)!important;
        border:1px solid rgba(132,164,205,.20)!important;
        border-radius:12px!important; padding:16px!important;
        white-space:pre-wrap;
      }
      .shiny-plot-output,.shiny-plot-output img,.plotly,.plot-container,
      .html-widget,.html-widget-output,.svg-container,.main-svg {
        background:transparent!important;
      }
      .plotly .main-svg { background:transparent!important; }\n      .plotly .main-svg .bg { fill:transparent!important; }\n      .plotly .bglayer rect { fill:transparent!important; }
      .navlist-panel > .nav > li > a { display:flex; gap:9px; align-items:center; }
      .tab-content { min-width:0; }
      @media(max-width:900px) { .ga2-kpi-grid .kpi-card { min-height:125px; } }

      /* =====================================================
         GA2 FLOATING GLASS PANELS — GA1 VISUAL LANGUAGE
         ===================================================== */

      /* Replace Bootstrap's flat white wellPanel surfaces */
      .well,
      .panel,
      .panel-default,
      .panel-body,
      .tab-content > .tab-pane > .well {
        background: linear-gradient(145deg,
          rgba(20,31,57,.90), rgba(12,20,39,.84)) !important;
        color: var(--text,#F1F6FF) !important;
        border: 1px solid rgba(132,164,205,.22) !important;
        border-radius: 17px !important;
        box-shadow:
          0 18px 42px rgba(0,0,0,.25),
          inset 0 1px 0 rgba(255,255,255,.045),
          0 0 24px rgba(69,217,245,.035) !important;
      }

      .well {
        padding: 20px !important;
        backdrop-filter: blur(14px);
        -webkit-backdrop-filter: blur(14px);
        transition: border-color .25s ease, transform .25s ease,
                    box-shadow .25s ease;
      }
      .well:hover {
        border-color: rgba(69,217,245,.42) !important;
        box-shadow:
          0 20px 46px rgba(0,0,0,.30),
          0 0 24px rgba(69,217,245,.09),
          inset 0 1px 0 rgba(255,255,255,.06) !important;
      }

      /* Inputs and controls: retain dark floating control surfaces */
      .form-control,
      .selectize-input,
      .selectize-input input,
      .selectize-dropdown,
      .selectize-dropdown-content {
        background: rgba(13,24,45,.96) !important;
        color: #EAF4FF !important;
        border-color: rgba(132,164,205,.25) !important;
      }
      .control-label, label, .well h4, .well h5 {
        color: #B8C9E0 !important;
      }
      .checkbox, .radio { color: #C8D8EC !important; }

      /* Plot windows: transparent plot canvas inside a glass frame */
      .shiny-plot-output,
      .shiny-plot-output.html-widget,
      .html-widget-output,
      .plotly.html-widget {
        box-sizing: border-box !important;
        background: linear-gradient(145deg,
          rgba(18,29,53,.90), rgba(10,18,36,.88)) !important;
        border: 1px solid rgba(132,164,205,.22) !important;
        border-radius: 17px !important;
        padding: 12px !important;
        margin: 10px 0 18px !important;
        box-shadow:
          0 16px 38px rgba(0,0,0,.24),
          inset 0 1px 0 rgba(255,255,255,.04),
          0 0 22px rgba(69,217,245,.035) !important;
        overflow: hidden !important;
      }
      .shiny-plot-output:hover,
      .html-widget-output:hover {
        border-color: rgba(69,217,245,.38) !important;
        box-shadow:
          0 18px 42px rgba(0,0,0,.28),
          0 0 24px rgba(69,217,245,.075) !important;
      }

      /* Keep the actual Plotly/ggplot canvas clear, not white */
      .plotly, .plot-container, .svg-container,
      .plotly .main-svg, .plotly .bglayer,
      .plotly .bglayer rect, .plotly .main-svg .bg,
      .shiny-plot-output img {
        background: transparent !important;
      }
      .plotly .main-svg text {
        fill: #C8D8EC !important;
      }
      .plotly .main-svg .gtitle,
      .plotly .main-svg .xtitle,
      .plotly .main-svg .ytitle {
        fill: #F1F6FF !important;
      }

      /* Statistics outputs become readable floating result cards */
      pre, .shiny-text-output, .shiny-output-error {
        color: #DCEBFA !important;
      }
      pre {
        background: rgba(8,14,27,.72) !important;
        border: 1px solid rgba(132,164,205,.22) !important;
        border-radius: 13px !important;
        box-shadow: inset 0 1px 0 rgba(255,255,255,.035) !important;
      }

      /* Data tables sit in the same glass visual system */
      .dataTables_wrapper,
      .dataTables_wrapper .dataTables_length,
      .dataTables_wrapper .dataTables_filter,
      .dataTables_wrapper .dataTables_info,
      .dataTables_wrapper .dataTables_paginate {
        color: #B8C9E0 !important;
      }
      table.dataTable tbody tr,
      table.dataTable tbody td {
        background: rgba(15,26,48,.88) !important;
      }

      @media(max-width:900px) {
        .well { padding: 15px !important; }
        .shiny-plot-output, .html-widget-output {
          padding: 7px !important;
          margin-bottom: 14px !important;
        }
      }

      /* =====================================================
         V4 NAVIGATION + TRUE LIGHT MODE FINISH
         ===================================================== */

      /* Sidebar: match GA1's icon-led navigation */
      #main_navigation .nav,
      #main_navigation .nav-pills {
        display: flex !important;
        flex-direction: column !important;
        gap: 7px !important;
        padding: 8px 7px 14px 0 !important;
        background: transparent !important;
      }
      #main_navigation .nav > li,
      #main_navigation .nav-pills > li {
        float: none !important;
        width: 100% !important;
        margin: 0 !important;
      }
      #main_navigation .nav > li > a,
      #main_navigation .nav-pills > li > a {
        display: flex !important;
        align-items: center !important;
        gap: 11px !important;
        min-height: 44px !important;
        padding: 11px 14px !important;
        color: #B9C9E1 !important;
        background: rgba(15,27,49,.30) !important;
        border: 1px solid transparent !important;
        border-radius: 11px !important;
        font-size: 13px !important;
        font-weight: 650 !important;
        letter-spacing: .1px !important;
        transition: all .22s ease !important;
      }
      #main_navigation .nav > li > a:hover,
      #main_navigation .nav-pills > li > a:hover {
        color: #EAFBFF !important;
        background: linear-gradient(100deg,rgba(69,217,245,.14),rgba(161,139,255,.10)) !important;
        border-color: rgba(69,217,245,.25) !important;
        transform: translateX(3px);
      }
      #main_navigation .nav > li.active > a,
      #main_navigation .nav > li.active > a:hover,
      #main_navigation .nav-pills > li.active > a,
      #main_navigation .nav-pills > li.active > a:hover {
        color: #F5FCFF !important;
        background: linear-gradient(105deg,rgba(69,217,245,.25),rgba(91,117,190,.18)) !important;
        border: 1px solid rgba(69,217,245,.40) !important;
        box-shadow: inset 3px 0 0 #45D9F5, 0 7px 22px rgba(0,0,0,.18), 0 0 20px rgba(69,217,245,.10) !important;
      }
      #main_navigation .nav > li > a .fa,
      #main_navigation .nav-pills > li > a .fa {
        width: 18px !important;
        text-align: center !important;
        font-size: 15px !important;
      }

      /* Light mode must change every surface, not only the page background. */
      body.light-mode {
        --text: #18283F !important;
        --muted: #536780 !important;
        --panel: rgba(255,255,255,.78) !important;
        --border: rgba(75,105,145,.20) !important;
        color: #18283F !important;
        background-color: #EDF3FB !important;
        background-image:
          radial-gradient(ellipse 58% 42% at 4% 0%, rgba(70,190,220,.20), transparent 72%),
          radial-gradient(ellipse 52% 45% at 100% 8%, rgba(163,135,225,.18), transparent 72%),
          linear-gradient(135deg,#F5F8FD 0%,#E9F0F8 52%,#F5F1FA 100%) !important;
        background-attachment: fixed !important;
      }
      body.light-mode .app-shell,
      body.light-mode .tab-content,
      body.light-mode .tab-pane {
        color: #18283F !important;
      }
      body.light-mode .content-panel,
      body.light-mode .metric-tile,
      body.light-mode .well,
      body.light-mode .panel,
      body.light-mode .panel-default,
      body.light-mode .ga2-glass-table,
      body.light-mode .ga2-output-panel,
      body.light-mode .ga2-table-panel,
      body.light-mode .shiny-plot-output,
      body.light-mode .html-widget-output,
      body.light-mode .plotly.html-widget {
        background: linear-gradient(145deg,rgba(255,255,255,.94),rgba(239,245,253,.91)) !important;
        color: #18283F !important;
        border-color: rgba(83,112,153,.23) !important;
        box-shadow: 0 14px 34px rgba(48,72,110,.12), inset 0 1px 0 rgba(255,255,255,.95) !important;
      }
      body.light-mode .well:hover,
      body.light-mode .shiny-plot-output:hover,
      body.light-mode .html-widget-output:hover {
        border-color: rgba(30,157,190,.48) !important;
        box-shadow: 0 18px 40px rgba(48,72,110,.16), 0 0 20px rgba(69,190,220,.10) !important;
      }
      body.light-mode h1,
      body.light-mode h2,
      body.light-mode h3,
      body.light-mode h4,
      body.light-mode h5,
      body.light-mode p,
      body.light-mode label,
      body.light-mode .control-label,
      body.light-mode .section-title,
      body.light-mode .section-copy,
      body.light-mode .tile-desc,
      body.light-mode .shiny-text-output {
        color: #1B2D45 !important;
      }
      body.light-mode .section-kicker,
      body.light-mode .tile-name {
        color: #167D9A !important;
      }
      body.light-mode pre {
        color: #243850 !important;
        background: rgba(255,255,255,.82) !important;
        border-color: rgba(83,112,153,.22) !important;
      }
      body.light-mode .form-control,
      body.light-mode .selectize-input,
      body.light-mode .selectize-input input,
      body.light-mode .selectize-dropdown,
      body.light-mode .selectize-dropdown-content {
        color: #1B2D45 !important;
        background: rgba(255,255,255,.96) !important;
        border-color: rgba(83,112,153,.28) !important;
      }
      body.light-mode .checkbox,
      body.light-mode .radio {
        color: #344B66 !important;
      }
      body.light-mode #main_navigation .nav > li > a,
      body.light-mode #main_navigation .nav-pills > li > a {
        color: #526780 !important;
        background: rgba(255,255,255,.48) !important;
        border-color: rgba(83,112,153,.10) !important;
      }
      body.light-mode #main_navigation .nav > li > a:hover,
      body.light-mode #main_navigation .nav-pills > li > a:hover {
        color: #16334D !important;
        background: linear-gradient(100deg,rgba(69,190,220,.18),rgba(161,139,255,.12)) !important;
        border-color: rgba(30,157,190,.25) !important;
      }
      body.light-mode #main_navigation .nav > li.active > a,
      body.light-mode #main_navigation .nav-pills > li.active > a {
        color: #12324A !important;
        background: linear-gradient(100deg,rgba(69,217,245,.28),rgba(161,139,255,.16)) !important;
        border-color: rgba(30,157,190,.35) !important;
        box-shadow: inset 3px 0 0 #159DB8, 0 7px 18px rgba(45,83,120,.10) !important;
      }
      body.light-mode table.dataTable,
      body.light-mode table.dataTable thead th,
      body.light-mode table.dataTable tbody td,
      body.light-mode table.dataTable tbody tr {
        color: #243850 !important;
        background: transparent !important;
        border-color: rgba(83,112,153,.16) !important;
      }
      body.light-mode table.dataTable thead th {
        color: #167D9A !important;
        background: rgba(69,190,220,.10) !important;
      }
      body.light-mode .dataTables_wrapper,
      body.light-mode .dataTables_wrapper .dataTables_info,
      body.light-mode .dataTables_wrapper .dataTables_filter,
      body.light-mode .dataTables_wrapper .dataTables_length,
      body.light-mode .dataTables_wrapper .dataTables_paginate {
        color: #536780 !important;
      }
      body.light-mode .plotly .main-svg text {
        fill: #344B66 !important;
      }
      body.light-mode .plotly .main-svg .gtitle,
      body.light-mode .plotly .main-svg .xtitle,
      body.light-mode .plotly .main-svg .ytitle {
        fill: #1B2D45 !important;
      }
      body.light-mode .modebar {
        background: rgba(255,255,255,.78) !important;
      }
      body.light-mode .modebar-btn path {
        fill: #344B66 !important;
      }
      body.light-mode .ambient { opacity: .10 !important; }

      /* Keep both base graphics and htmlwidget plot canvases transparent. */
      .shiny-plot-output,
      .shiny-plot-output img,
      .html-widget,
      .html-widget-output,
      .plotly,
      .plot-container,
      .svg-container,
      .plotly .main-svg,
      .plotly .main-svg .bg,
      .plotly .bglayer rect {
        background: transparent !important;
        fill: transparent !important;
      }
      body.light-mode .hero {
        color: #F5FAFF !important;
        background: linear-gradient(115deg,#285D7C 0%,#397F91 48%,#65558C 100%) !important;
      }
      body.light-mode .hero .hero-title,
      body.light-mode .hero .hero-copy,
      body.light-mode .hero .hero-kicker,
      body.light-mode .hero .hero-meta {
        color: #F5FAFF !important;
      }

      /* Sidebar and KPI cards remain evenly aligned in both themes. */
      .ga2-outlier-kpi {
        display: flex !important;
        align-items: stretch !important;
        gap: 16px !important;
        margin: 0 0 16px !important;
      }
      .ga2-outlier-kpi > [class*='col'] {
        display: flex !important;
        min-width: 0 !important;
      }
      .ga2-outlier-kpi-card {
        width: 100% !important;
        min-height: 112px !important;
        height: 112px !important;
        display: flex !important;
        flex-direction: column !important;
        justify-content: center !important;
        gap: 9px !important;
        padding: 17px 19px !important;
        border-radius: 17px !important;
        border: 1px solid rgba(132,164,205,.24) !important;
        background: linear-gradient(145deg,rgba(20,31,57,.90),rgba(12,20,39,.84)) !important;
        box-shadow: 0 14px 34px rgba(0,0,0,.20),inset 0 1px 0 rgba(255,255,255,.05) !important;
        backdrop-filter: blur(14px);
      }
      .ga2-outlier-kpi-label {
        color: #AFC2DC !important;
        font-size: 12px !important;
        font-weight: 700 !important;
        line-height: 1.3 !important;
        min-height: 30px !important;
      }
      .ga2-outlier-kpi-value {
        color: #F1F6FF !important;
        font-size: 25px !important;
        line-height: 1.1 !important;
        font-weight: 750 !important;
        font-variant-numeric: tabular-nums !important;
      }
      body.light-mode .ga2-outlier-kpi-card {
        background: linear-gradient(145deg,rgba(255,255,255,.96),rgba(239,245,253,.93)) !important;
        border-color: rgba(83,112,153,.22) !important;
        box-shadow: 0 14px 30px rgba(48,72,110,.12),inset 0 1px 0 #fff !important;
      }
      body.light-mode .ga2-outlier-kpi-label { color: #536780 !important; }
      body.light-mode .ga2-outlier-kpi-value { color: #1B2D45 !important; }
      @media(max-width:900px) {
        .ga2-outlier-kpi { flex-wrap: wrap !important; }
        .ga2-outlier-kpi > [class*='col-'] { width: 50% !important; }
      }

      /* FINAL LIGHT-MODE READABILITY OVERRIDES */
      body.light-mode .ga2-table-panel,
      body.light-mode .ga2-output-panel {
        color: #243850 !important;
        background: linear-gradient(145deg, rgba(255,255,255,.97), rgba(239,245,253,.95)) !important;
      }
      body.light-mode .ga2-table-panel .dataTables_wrapper,
      body.light-mode .ga2-table-panel .dataTables_wrapper label,
      body.light-mode .ga2-table-panel .dataTables_wrapper .dataTables_info,
      body.light-mode .ga2-table-panel .dataTables_wrapper .dataTables_filter,
      body.light-mode .ga2-table-panel .dataTables_wrapper .dataTables_length,
      body.light-mode .ga2-table-panel .dataTables_wrapper .dataTables_paginate,
      body.light-mode .ga2-table-panel table.dataTable,
      body.light-mode .ga2-table-panel table.dataTable tbody tr,
      body.light-mode .ga2-table-panel table.dataTable tbody td {
        color: #243850 !important;
      }
      body.light-mode .ga2-table-panel table.dataTable thead th {
        color: #126B83 !important;
        background: rgba(69,190,220,.14) !important;
      }
      body.light-mode .ga2-table-panel table.dataTable tbody tr,
      body.light-mode .ga2-table-panel table.dataTable tbody td {
        background: rgba(255,255,255,.55) !important;
        border-color: rgba(83,112,153,.18) !important;
      }
      body.light-mode .ga2-output-panel pre,
      body.light-mode .ga2-output-panel .shiny-text-output {
        color: #243850 !important;
        background: rgba(255,255,255,.72) !important;
      }
      body.light-mode .ga2-table-panel input,
      body.light-mode .ga2-table-panel select {
        color: #243850 !important;
        background: #FFFFFF !important;
        border: 1px solid rgba(83,112,153,.30) !important;
      }

      /* PREMIUM LIGHT MODE: colourful aurora background and matching glass panels. */
      body.light-mode {
        background-color: #EAF1FB !important;
        background-image:
          radial-gradient(ellipse 68% 48% at 2% 2%, rgba(57,202,226,.34), transparent 70%),
          radial-gradient(ellipse 58% 52% at 98% 8%, rgba(165,119,255,.30), transparent 68%),
          radial-gradient(ellipse 62% 48% at 48% 100%, rgba(255,143,177,.22), transparent 72%),
          radial-gradient(ellipse 45% 38% at 55% 42%, rgba(117,164,255,.16), transparent 75%),
          linear-gradient(132deg,#E8F6FC 0%,#EEF0FF 48%,#F9EFF8 100%) !important;
        background-attachment: fixed !important;
      }
      body.light-mode .ga2-glass-panel,
      body.light-mode .ga2-plot-panel,
      body.light-mode .ga2-table-panel,
      body.light-mode .ga2-output-panel {
        background: linear-gradient(145deg,rgba(255,255,255,.88),rgba(226,239,252,.78)) !important;
        border: 1px solid rgba(90,125,180,.24) !important;
        box-shadow: 0 18px 42px rgba(67,91,145,.15),
                    0 0 26px rgba(93,176,224,.10),
                    inset 0 1px 0 rgba(255,255,255,.96) !important;
        backdrop-filter: blur(20px) saturate(135%);
        -webkit-backdrop-filter: blur(20px) saturate(135%);
      }
      body.light-mode .ga2-plot-panel h4,
      body.light-mode .ga2-table-panel h4 { color: #203B5B !important; }
      body.light-mode .ga2-output-panel pre,
      body.light-mode .ga2-output-panel .shiny-text-output {
        color: #243850 !important;
        background: rgba(255,255,255,.72) !important;
      }
      /* FINAL READABILITY OVERRIDES: Plotly SVG text and axis labels */
      body.light-mode .plotly .main-svg text,
      body.light-mode .plotly .main-svg .xtick text,
      body.light-mode .plotly .main-svg .ytick text,
      body.light-mode .plotly .main-svg .legendtext,
      body.light-mode .plotly .main-svg .gtitle,
      body.light-mode .plotly .main-svg .xtitle,
      body.light-mode .plotly .main-svg .ytitle,
      body.light-mode .plotly .main-svg .annotation-text,
      body.light-mode .plotly .main-svg .infolayer text {
        fill: #20344F !important;
        color: #20344F !important;
        opacity: 1 !important;
      }
      body.light-mode .plotly .main-svg .gtitle,
      body.light-mode .plotly .main-svg .xtitle,
      body.light-mode .plotly .main-svg .ytitle {
        font-weight: 700 !important;
      }
      body.light-mode .plotly .main-svg .gridlayer path {
        stroke: rgba(54,83,120,.20) !important;
      }
      body.light-mode .plotly .main-svg .zerolinelayer path {
        stroke: rgba(54,83,120,.38) !important;
      }
      /* Light-mode tables: prevent inherited white text in ordinary and DT tables. */
      body.light-mode table,
      body.light-mode table th,
      body.light-mode table td,
      body.light-mode .table,
      body.light-mode .table th,
      body.light-mode .table td,
      body.light-mode .dataTables_wrapper,
      body.light-mode .dataTables_wrapper label,
      body.light-mode .dataTables_wrapper .dataTables_info,
      body.light-mode .dataTables_wrapper .dataTables_paginate {
        color: #20344F !important;
        opacity: 1 !important;
      }
      body.light-mode table tbody td,
      body.light-mode .table tbody td {
        background: rgba(255,255,255,.62) !important;
      }
      body.light-mode .ga2-output-panel,
      body.light-mode .ga2-output-panel pre,
      body.light-mode .ga2-output-panel code {
        color: #20344F !important;
      }
      /* Keep plot frames glass-like in light mode, not navy. */
      body.light-mode .shiny-plot-output,
      body.light-mode .html-widget-output,
      body.light-mode .plotly.html-widget,
      body.light-mode .ga2-plot-panel {
        background: linear-gradient(145deg,rgba(255,255,255,.72),rgba(226,239,252,.62)) !important;
        border-color: rgba(92,128,181,.28) !important;
        box-shadow: 0 16px 36px rgba(69,91,145,.13),
                    0 0 24px rgba(79,190,220,.10),
                    inset 0 1px 0 rgba(255,255,255,.92) !important;
      }
      body.light-mode .ambient { opacity: .28 !important; }
    ")),
    tags$script(HTML("
      document.addEventListener('click', function(event) {
        var button = event.target.closest('#theme_toggle');
        if (!button) return;
        var isLight = document.body.classList.toggle('light-mode');
        button.textContent = isLight ? '☾  Switch to Dark' : '☼  Switch to Light';
      });
    "))
  ),
  div(class="ambient one"),
  div(class="ambient two"),
  div(class="ambient three"),
  div(class="app-shell",
      fluidRow(
        column(8, div(class="topbar",
                      div(class="brand-lockup",
                          div(class="brand-mark","B"),
                          div(div(class="brand-name","BANGKOK / CLIMATE INTELLIGENCE"),
                              div(class="brand-sub","COMPUTATIONAL STATISTICS PLATFORM · GA2"))),
                      div(class="system-status",span(class="status-dot"),"SYSTEM ONLINE"))),
        column(4, div(style="text-align:right; padding-top:20px;",
                      actionButton("theme_toggle","☼  Switch to Light",class="theme-switch")))
      ),
      div(class="hero",
          div(class="hero-orbit"),
          div(class="hero-kicker","CLIMATE DATA / STATISTICAL MODELLING"),
          h1(class="hero-title","Bangkok Climate Analytics."),
          p(class="hero-copy",paste(
            "Explore 55 years of daily climate estimates through",
            "hypothesis testing, generalized linear modelling and",
            "multivariate anomaly detection."
          )),
          div(class="hero-meta","BANGKOK, THAILAND  /  1960–2014  /  20,088 DAILY OBSERVATIONS")
      ),
      fluidRow(class="ga2-kpi-grid",
               column(3,div(class="kpi-card kpi-purple",
                            div(class="kpi-icon","🌡️"),div(class="kpi-label","MEAN TEMPERATURE"),
                            div(class="kpi-value",textOutput("mean_temp")),div(class="kpi-note","Daily average · °C"))),
               column(3,div(class="kpi-card kpi-coral",
                            div(class="kpi-icon","🌧️"),div(class="kpi-label","MEAN RAINFALL"),
                            div(class="kpi-value",textOutput("mean_rain")),div(class="kpi-note","Daily precipitation · mm/day"))),
               column(3,div(class="kpi-card kpi-cyan",
                            div(class="kpi-icon","🌬️"),div(class="kpi-label","MEAN WIND SPEED"),
                            div(class="kpi-value",textOutput("mean_wind")),div(class="kpi-note","Daily average · m/s"))),
               column(3,div(class="kpi-card kpi-green",
                            div(class="kpi-icon","💧"),div(class="kpi-label","MEAN SPECIFIC HUMIDITY"),
                            div(class="kpi-value",textOutput("mean_humidity")),div(class="kpi-note","Daily average · g/kg")))
      ),
      navlistPanel(
        id="main_navigation", selected="overview", well=FALSE, fluid=TRUE,
        widths=c(2,10),
        tabPanel(
          
          title = tagList(icon("gauge-high"), "Overview"),
          
          value = "overview",
          
          fluidPage(
            
            div(class = "content-panel",
                div(class = "section-kicker", "DATASET OVERVIEW"),
                h3(class = "section-title", "Bangkok climate dataset."),
                p(class = "section-copy", "A summary of the daily climate estimates and the variables used throughout the GA2 analyses.")
            ),
            
            h3("Dataset Information"),
            
            DTOutput("dataset_info"),
            
            br(),
            
            h3("Missing Value Summary"),
            
            DTOutput("missing_summary"),
            
            br(),
            
            h3("Climate Variables"),
            
            tags$ul(
              tags$li("Temperature (°C)"),
              tags$li("Rainfall (mm/day)"),
              tags$li("Wind Speed (m/s)"),
              tags$li("Specific Humidity (g/kg)")
            ),
            
            br(),
            
            p(
              strong("Data Source: "),
              "NASA Giovanni / GLDAS V2.0"
            ),
            
            p(
              "The dataset contains model-derived climate estimates."
            )
            
          )
          
        ),
        
        
        # ----------------------------------------------------------
        # TAB 2: ANOVA
        # ----------------------------------------------------------
        
        tabPanel(
          
          title = tagList(icon("chart-column"), "ANOVA"),
          
          value = "anova",
          
          fluidPage(
            
            h2("Hypothesis Testing & ANOVA"),
            
            sidebarLayout(
              
              sidebarPanel(
                
                selectInput(
                  "anova_variable",
                  "Response Variable:",
                  choices = c(
                    "Temperature (°C)" = "Temp_C"
                  ),
                  selected = "Temp_C"
                ),
                
                actionButton(
                  "run_anova",
                  "Run ANOVA Analysis",
                  class = "btn-primary"
                ),
                
                br(),
                br(),
                
                helpText(
                  "Compare seasonal and decadal temperature patterns."
                )
                
              ),
              
              mainPanel(
                
                tabsetPanel(
                  
                  tabPanel(
                    
                    "Seasonal Analysis",
                    
                    br(),
                    
                    h4("Seasonal Descriptive Statistics"),
                    
                    div(class = "ga2-table-panel", DTOutput("season_summary")),
                    
                    br(),
                    
                    h4("Exploratory One-Way ANOVA"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("daily_anova")),
                    
                    br(),
                    
                    h4("Bartlett Test"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("bartlett_test")),
                    
                    br(),
                    
                    h4("Repeated-Measures ANOVA"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("repeated_anova")),
                    
                    br(),
                    
                    h4("Seasonal Post-hoc Comparisons"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("season_posthoc")),
                    
                    br(),
                    
                    div(class = "ga2-plot-panel", plotOutput("season_plot", height = "400px"))
                    
                  ),
                  
                  tabPanel(
                    
                    "Decade Analysis",
                    
                    br(),
                    
                    h4("Decadal Temperature Summary"),
                    
                    div(class = "ga2-table-panel", DTOutput("decade_summary")),
                    
                    br(),
                    
                    h4("Welch ANOVA"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("decade_anova")),
                    
                    br(),
                    
                    h4("Decade Post-hoc Comparisons"),
                    
                    div(class = "ga2-output-panel", verbatimTextOutput("decade_posthoc")),
                    
                    br(),
                    
                    div(class = "ga2-plot-panel", plotOutput("decade_plot", height = "400px"))
                    
                  ),
                  
                  tabPanel(
                    
                    "Temperature Trend",
                    
                    br(),
                    
                    h4("Annual Temperature Trend"),
                    
                    div(class = "ga2-table-panel", DTOutput("trend_summary")),
                    
                    br(),
                    
                    div(class = "ga2-plot-panel", plotOutput("trend_plot", height = "400px"))
                    
                  )
                  
                )
                
              )
              
            )
            
          )
          
        ),
        
        
        # ----------------------------------------------------------
        # TAB 3: GLM
        # The module returns fluidPage(), so wrap it in tabPanel().
        # ----------------------------------------------------------
        
        tabPanel(
          
          title = tagList(icon("chart-line"), "GLM"),
          
          value = "glm",
          
          tab2_glm_ui(
            id = "tab2"
          )
          
        ),
        
        
        # ----------------------------------------------------------
        # TAB 4: OUTLIER DETECTION
        # The module returns fluidPage(), so wrap it in tabPanel().
        # ----------------------------------------------------------
        
        tabPanel(
          
          title = tagList(icon("triangle-exclamation"), "Outlier Detection"),
          
          value = "outliers",
          
          tab3_outliers_ui(
            id = "tab3"
          )
          
        )
      ),
      div(class="app-footer","BANGKOK CLIMATE INTELLIGENCE  /  STS3409 COMPUTATIONAL STATISTICS  /  UPM")
  )
)


server <- function(input, output, session) {
  
  
  # ----------------------------------------------------------
  # OVERVIEW
  # ----------------------------------------------------------
  
  output$total_rows <- renderText({
    format(nrow(climate_data), big.mark = ",")
  })
  
  output$mean_temp <- renderText({
    sprintf("%.2f °C", mean(climate_data$Temp_C, na.rm = TRUE))
  })
  
  output$mean_rain <- renderText({
    sprintf("%.2f mm", mean(climate_data$Rain_mm_day, na.rm = TRUE))
  })
  
  output$mean_wind <- renderText({
    sprintf("%.2f m/s", mean(climate_data$Wind_ms, na.rm = TRUE))
  })
  
  output$mean_humidity <- renderText({
    sprintf("%.2f g/kg", mean(climate_data$Humidity_g_kg, na.rm = TRUE))
  })
  
  
  output$dataset_info <- renderDT({
    
    info <- data.frame(
      
      Item = c(
        "Dataset",
        "Observations",
        "Start Date",
        "End Date",
        "Climate Variables",
        "Duplicate Dates"
      ),
      
      Details = c(
        "Bangkok Climate Data",
        format(nrow(climate_data), big.mark = ","),
        as.character(min(climate_data$Date)),
        as.character(max(climate_data$Date)),
        "4",
        as.character(validation_results$duplicate_dates)
      )
      
    )
    
    datatable(
      info,
      options = list(
        dom = "t",
        pageLength = 6
      ),
      rownames = FALSE
    )
    
  })
  
  
  output$missing_summary <- renderDT({
    
    datatable(
      
      data.frame(
        Variable = names(
          validation_results$missing_by_variable
        ),
        
        Missing_Values = as.integer(
          validation_results$missing_by_variable
        )
      ),
      
      options = list(
        dom = "t"
      ),
      
      rownames = FALSE
      
    )
    
  })
  
  
  # ----------------------------------------------------------
  # ANOVA CALCULATIONS
  # ----------------------------------------------------------
  
  anova_results <- eventReactive(
    
    input$run_anova,
    
    {
      
      withProgress(
        
        message = "Running statistical analyses...",
        
        value = 0,
        
        {
          
          incProgress(0.10)
          
          # Daily one-way ANOVA
          
          daily_result <- run_oneway_anova(
            
            data = climate_data,
            
            response = input$anova_variable,
            
            group = "Season"
            
          )
          
          incProgress(0.20)
          
          
          # Annual seasonal data
          
          annual_season_data <- prepare_annual_season_data(
            climate_data
          )
          
          
          # Repeated-measures ANOVA
          
          repeated_result <- run_season_rm_anova(
            annual_season_data
          )
          
          incProgress(0.20)
          
          
          # Seasonal post-hoc
          
          season_posthoc_result <- run_season_posthoc(
            annual_season_data
          )
          
          incProgress(0.15)
          
          
          # Decade analysis
          
          decade_data <- prepare_decade_data(
            climate_data
          )
          
          decade_summary_result <- summarise_decade_temperature(
            decade_data
          )
          
          decade_anova_result <- run_decade_welch_anova(
            decade_data
          )
          
          decade_posthoc_result <- run_decade_posthoc(
            decade_data
          )
          
          incProgress(0.20)
          
          
          # Annual trend
          
          trend_result <- analyse_temperature_trend(
            climate_data
          )
          
          incProgress(0.15)
          
          
          list(
            
            daily = daily_result,
            
            annual_season = annual_season_data,
            
            repeated = repeated_result,
            
            season_posthoc = season_posthoc_result,
            
            decade_data = decade_data,
            
            decade_summary = decade_summary_result,
            
            decade_anova = decade_anova_result,
            
            decade_posthoc = decade_posthoc_result,
            
            trend = trend_result
            
          )
          
        }
        
      )
      
    },
    
    ignoreNULL = FALSE
    
  )
  
  
  # ----------------------------------------------------------
  # SEASONAL OUTPUTS
  # ----------------------------------------------------------
  
  output$season_summary <- renderDT({
    
    result <- anova_results()
    
    datatable(
      result$daily$group_summary,
      options = list(
        pageLength = 5,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
  
  output$daily_anova <- renderPrint({
    
    result <- anova_results()
    
    result$daily$anova_table
    
  })
  
  
  output$bartlett_test <- renderPrint({
    
    result <- anova_results()
    
    result$daily$bartlett
    
  })
  
  
  output$repeated_anova <- renderPrint({
    
    result <- anova_results()
    
    summary(result$repeated)
    
  })
  
  
  output$season_posthoc <- renderPrint({
    
    result <- anova_results()
    
    result$season_posthoc
    
  })
  
  
  output$season_plot <- renderPlot({
    
    anova_results()
    
    p <- plot_season_temperature(climate_data)
    is_light <- (input$theme_toggle %% 2) == 1
    p + ggplot2::theme(
      plot.title = ggplot2::element_text(colour = if (is_light) "#203B5B" else "#F1F6FF", face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      axis.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#F1F6FF"),
      axis.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      legend.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#45D9F5"),
      legend.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA)
    )
    
  }, bg = "transparent")
  
  
  # ----------------------------------------------------------
  # DECADE OUTPUTS
  # ----------------------------------------------------------
  
  output$decade_summary <- renderDT({
    
    result <- anova_results()
    
    datatable(
      result$decade_summary,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
  
  output$decade_anova <- renderPrint({
    
    result <- anova_results()
    
    result$decade_anova
    
  })
  
  
  output$decade_posthoc <- renderPrint({
    
    result <- anova_results()
    
    result$decade_posthoc
    
  })
  
  
  output$decade_plot <- renderPlot({
    
    result <- anova_results()
    
    p <- plot_decade_temperature(result$decade_summary)
    is_light <- (input$theme_toggle %% 2) == 1
    p + ggplot2::theme(
      plot.title = ggplot2::element_text(colour = if (is_light) "#203B5B" else "#F1F6FF", face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      axis.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#F1F6FF"),
      axis.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      legend.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#45D9F5"),
      legend.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA)
    )
    
  }, bg = "transparent")
  
  
  # ----------------------------------------------------------
  # TEMPERATURE TREND
  # ----------------------------------------------------------
  
  output$trend_summary <- renderDT({
    
    result <- anova_results()
    
    trend <- result$trend
    
    model_summary <- summary(
      trend$model
    )
    
    trend_table <- data.frame(
      
      Statistic = c(
        "Annual Temperature Slope (°C/year)",
        "R-squared",
        "Adjusted R-squared",
        "Pearson Correlation",
        "Pearson p-value"
      ),
      
      Value = c(
        
        unname(coef(trend$model)[2]),
        
        model_summary$r.squared,
        
        model_summary$adj.r.squared,
        
        unname(trend$correlation$estimate),
        
        trend$correlation$p.value
        
      )
      
    )
    
    trend_table$Value <- round(
      as.numeric(trend_table$Value),
      6
    )
    
    datatable(
      trend_table,
      options = list(
        dom = "t"
      ),
      rownames = FALSE
    )
    
  })
  
  
  output$trend_plot <- renderPlot({
    
    result <- anova_results()
    
    p <- plot_annual_temperature_trend(result$trend$data)
    is_light <- (input$theme_toggle %% 2) == 1
    p + ggplot2::theme(
      plot.title = ggplot2::element_text(colour = if (is_light) "#203B5B" else "#F1F6FF", face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      axis.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#F1F6FF"),
      axis.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      legend.title = ggplot2::element_text(colour = if (is_light) "#294967" else "#45D9F5"),
      legend.text = ggplot2::element_text(colour = if (is_light) "#526780" else "#A8B7D0"),
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA)
    )
    
  }, bg = "transparent")
  
  
  # ----------------------------------------------------------
  # GLM MODULE SERVER
  # ----------------------------------------------------------
  
  tab2_glm_server(
    
    id = "tab2",
    
    climate_df = climate_data
    
  )
  
  
  # ----------------------------------------------------------
  # OUTLIER MODULE SERVER
  # ----------------------------------------------------------
  
  tab3_outliers_server(
    
    id = "tab3",
    
    climate_df = climate_data
    
  )
  
}


# ============================================================
# 10. RUN SHINY APPLICATION
# ============================================================

shinyApp(
  
  ui = ui,
  
  server = server
  
)
