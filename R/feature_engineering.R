# R/feature_engineering.R
# Feature engineering for Climate Mortality Intelligence System

source("R/helpers.R")

engineer_features <- function(df) {
  df_feat <- df %>%
    mutate(
      age_group = factor(
        categorize_age(age),
        levels = c("Under 5", "5–14", "15–24", "25–44", "45–64", "65+")
      ),
      temp_diff_7_30 = tavg_7d - tavg_30d,
      rain_diff_7_30 = rain_sum_7d - (rain_sum_30d / 4),
      heat_stress_index = max_temperature + (hot_days_30d / 30) * 2
    )
  
  message("Feature engineering completed. Added age_group and environmental interaction features.")
  return(df_feat)
}
