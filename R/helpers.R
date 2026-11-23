# R/helpers.R
# Helper functions and formatting utilities for Climate Mortality Intelligence System

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

# Color palette for consistent UI/visualization
app_colors <- list(
  primary = "#2c3e50",
  secondary = "#18bc9c",
  danger = "#e74c3c",
  warning = "#f39c12",
  info = "#3498db",
  light = "#ecf0f1",
  dark = "#2c3e50",
  climate_yes = "#e74c3c",
  climate_no = "#3498db"
)

# Categorize age into required groups
categorize_age <- function(age) {
  case_when(
    age < 5 ~ "Under 5",
    age >= 5 & age <= 14 ~ "5–14",
    age >= 15 & age <= 24 ~ "15–24",
    age >= 25 & age <= 44 ~ "25–44",
    age >= 45 & age <= 64 ~ "45–64",
    age >= 65 ~ "65+",
    TRUE ~ "Unknown"
  )
}

# Format percentage
format_pct <- function(x, digits = 1) {
  paste0(round(x * 100, digits), "%")
}
