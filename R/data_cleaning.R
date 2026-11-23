# R/data_cleaning.R
# Data cleaning and type conversion pipeline

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

clean_climate_data <- function(df) {
  df_clean <- df %>%
    mutate(
      death_date = as.Date(deathdate),
      year = year(death_date),
      month = month(death_date, label = TRUE, abbr = TRUE),
      year_month = format(death_date, "%Y-%m"),
      zone = as.factor(zone),
      gender = as.factor(gender),
      is_climate_sensitive_factor = factor(is_climate_sensitive, levels = c(0, 1), labels = c("Non-Climate-Sensitive", "Climate-Sensitive"))
    )
  
  # Check for any missing values or duplicates
  missing_count <- sum(is.na(df_clean))
  dup_count <- sum(duplicated(df_clean$ID))
  
  message("Data cleaning complete. Missing values: ", missing_count, ", Duplicate IDs: ", dup_count)
  return(df_clean)
}
