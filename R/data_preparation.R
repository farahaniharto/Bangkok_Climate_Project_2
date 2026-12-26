
# ============================================================
# STS3409 GA2 - DATA PREPARATION
# Bangkok Climate Dataset (1960-2014)
# ============================================================


# ------------------------------------------------------------
# 1. REQUIRED PACKAGES
# ------------------------------------------------------------

suppressPackageStartupMessages({
  
  library(readr)
  library(dplyr)
  library(lubridate)
  
})


# ------------------------------------------------------------
# 2. FIND PROJECT ROOT
# Searches multiple parent directories
# ------------------------------------------------------------

find_project_root <- function(start = getwd()) {
  
  current <- normalizePath(
    start,
    winslash = "/",
    mustWork = FALSE
  )
  
  candidates <- character()
  
  for (i in 0:6) {
    
    candidates <- c(
      candidates,
      current
    )
    
    current <- dirname(current)
    
  }
  
  candidates <- unique(candidates)
  
  for (path in candidates) {
    
    data_file <- file.path(
      path,
      "data",
      "climate_cleaned.csv"
    )
    
    if (file.exists(data_file)) {
      
      return(path)
      
    }
    
  }
  
  stop(
    paste0(
      "Cannot find data/climate_cleaned.csv. ",
      "Current working directory: ",
      getwd()
    )
  )
  
}


# ------------------------------------------------------------
# 3. LOAD CLIMATE DATA
# ------------------------------------------------------------

load_ga2_data <- function(path = NULL) {
  
  if (is.null(path)) {
    
    root <- find_project_root()
    
    path <- file.path(
      root,
      "data",
      "climate_cleaned.csv"
    )
    
  }
  
  
  if (!file.exists(path)) {
    
    stop(
      "Dataset not found: ",
      path
    )
    
  }
  
  
  dat <- readr::read_csv(
    path,
    show_col_types = FALSE
  )
  
  
  required <- c(
    
    "Date",
    "Temp_C",
    "Rain_mm_day",
    "Wind_ms",
    "Humidity_g_kg"
    
  )
  
  
  missing_cols <- setdiff(
    required,
    names(dat)
  )
  
  
  if (length(missing_cols) > 0) {
    
    stop(
      "Required columns missing: ",
      paste(missing_cols, collapse = ", ")
    )
    
  }
  
  
  dat <- dat %>%
    
    mutate(
      
      Date = as.Date(Date),
      
      Year = lubridate::year(Date),
      
      Month = lubridate::month(Date),
      
      Season = case_when(
        
        Month %in% 5:10 ~ "Southwest Wet",
        
        Month %in% c(11, 12, 1, 2) ~ "Northeast Dry",
        
        Month %in% c(3, 4) ~ "Hot",
        
        TRUE ~ NA_character_
        
      ),
      
      Decade = paste0(
        (Year %/% 10) * 10,
        "s"
      )
      
    ) %>%
    
    mutate(
      
      Season = factor(
        
        Season,
        
        levels = c(
          "Southwest Wet",
          "Northeast Dry",
          "Hot"
        )
        
      ),
      
      Decade = factor(
        
        Decade,
        
        levels = paste0(
          seq(1960, 2010, 10),
          "s"
        )
        
      )
      
    ) %>%
    
    arrange(Date)
  
  
  return(dat)
  
}


# ------------------------------------------------------------
# 4. VALIDATE CLIMATE DATA
# ------------------------------------------------------------

validate_ga2_data <- function(dat) {
  
  climate_vars <- c(
    
    "Temp_C",
    "Rain_mm_day",
    "Wind_ms",
    "Humidity_g_kg"
    
  )
  
  
  missing_by_variable <- vapply(
    
    dat[climate_vars],
    
    function(x) sum(is.na(x)),
    
    integer(1)
    
  )
  
  
  list(
    
    rows = nrow(dat),
    
    date_range = range(
      dat$Date,
      na.rm = TRUE
    ),
    
    duplicate_dates = sum(
      duplicated(dat$Date)
    ),
    
    missing_by_variable = missing_by_variable,
    
    season_counts = table(
      dat$Season,
      useNA = "ifany"
    ),
    
    decade_counts = table(
      dat$Decade,
      useNA = "ifany"
    )
    
  )
  
}


# ------------------------------------------------------------
# 5. LOAD AND VALIDATE DATA
# ------------------------------------------------------------

climate_ga2 <- load_ga2_data()

ga2_validation <- validate_ga2_data(
  climate_ga2
)


cat("\nGA2 DATASET LOADED SUCCESSFULLY\n")

cat(
  "Observations:",
  nrow(climate_ga2),
  "\n"
)

cat(
  "Date range:",
  as.character(min(climate_ga2$Date)),
  "to",
  as.character(max(climate_ga2$Date)),
  "\n"
)

cat(
  "Duplicate dates:",
  ga2_validation$duplicate_dates,
  "\n"
)

cat("\nMissing values:\n")

print(
  ga2_validation$missing_by_variable
)


