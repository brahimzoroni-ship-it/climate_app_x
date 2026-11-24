# Base R Validation & Unit Tests for Climate Mortality Intelligence System

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

source("R/data_loading.R")
source("R/data_cleaning.R")
source("R/feature_engineering.R")
source("R/helpers.R")

cat("Running validation tests...\n")

# 1. Test data loading
raw_df <- load_raw_data("data/raw/climate.csv")
stopifnot(nrow(raw_df) > 0)
stopifnot("is_climate_sensitive" %in% names(raw_df))
cat("[PASS] Data loading test passed.\n")

# 2. Test data cleaning
clean_df <- clean_climate_data(raw_df)
stopifnot("death_date" %in% names(clean_df))
stopifnot("year" %in% names(clean_df))
stopifnot(is.factor(clean_df$zone))
stopifnot(is.factor(clean_df$gender))
stopifnot(is.factor(clean_df$is_climate_sensitive_factor))
cat("[PASS] Data cleaning test passed.\n")

# 3. Test feature engineering
feat_df <- engineer_features(clean_df)
stopifnot("age_group" %in% names(feat_df))
stopifnot("temp_diff_7_30" %in% names(feat_df))
stopifnot("rain_diff_7_30" %in% names(feat_df))
stopifnot("heat_stress_index" %in% names(feat_df))
cat("[PASS] Feature engineering test passed.\n")

# 4. Test helper categorization
stopifnot(categorize_age(3) == "Under 5")
stopifnot(categorize_age(10) == "5–14")
stopifnot(categorize_age(20) == "15–24")
stopifnot(categorize_age(30) == "25–44")
stopifnot(categorize_age(50) == "45–64")
stopifnot(categorize_age(70) == "65+")
cat("[PASS] Helper categorization test passed.\n")

# 5. Test model results existence
res_path <- "models/model_results.rds"
stopifnot(file.exists(res_path))
ml_res <- readRDS(res_path)
stopifnot("models" %in% names(ml_res))
stopifnot("results" %in% names(ml_res))
stopifnot("best_model" %in% names(ml_res))
cat("[PASS] Model results test passed.\n")

cat("ALL TESTS PASSED SUCCESSFULLY!\n")
