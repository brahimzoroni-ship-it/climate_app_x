# R/eda_analysis.R
# Exploratory Data Analysis & Automated Findings Generation

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

generate_eda_summary <- function(df) {
  total_records <- nrow(df)
  climate_records <- sum(df$is_climate_sensitive == 1)
  non_climate_records <- sum(df$is_climate_sensitive == 0)
  climate_prop <- climate_records / total_records
  
  median_age <- median(df$age)
  mean_temp <- mean(df$avg_temperature)
  mean_rain <- mean(df$precipitation)
  
  # Age group with highest climate-sensitive proportion
  age_prop <- df %>%
    group_by(age_group) %>%
    summarise(
      total = n(),
      climate_count = sum(is_climate_sensitive == 1),
      prop = climate_count / total
    ) %>%
    arrange(desc(prop))
  
  highest_age_group <- as.character(age_prop$age_group[1])
  highest_age_prop <- age_prop$prop[1]
  
  # Month with highest climate-sensitive count
  month_counts <- df %>%
    filter(is_climate_sensitive == 1) %>%
    group_by(month) %>%
    summarise(count = n()) %>%
    arrange(desc(count))
  
  highest_month <- as.character(month_counts$month[1])
  
  list(
    total_records = total_records,
    climate_records = climate_records,
    non_climate_records = non_climate_records,
    climate_prop = climate_prop,
    median_age = median_age,
    mean_temp = mean_temp,
    mean_rain = mean_rain,
    age_prop_table = age_prop,
    highest_age_group = highest_age_group,
    highest_age_prop = highest_age_prop,
    highest_month = highest_month
  )
}
