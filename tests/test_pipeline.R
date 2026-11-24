# Unit tests for Climate-Sensitive Mortality Intelligence System

suppressPackageStartupMessages({
  library(testthat)
  library(dplyr)
})

source("../R/data_loading.R")
source("../R/data_cleaning.R")
source("../R/feature_engineering.R")
source("../R/helpers.R")

test_that("Data loading functions correctly", {
  expect_true(file.exists("../data/raw/climate.csv"))
  raw_df <- load_raw_data("../data/raw/climate.csv")
  expect_gt(nrow(raw_df), 0)
  expect_true("is_climate_sensitive" %in% names(raw_df))
})

test_that("Data cleaning pipeline works properly", {
  raw_df <- load_raw_data("../data/raw/climate.csv")
  clean_df <- clean_climate_data(raw_df)
  expect_true("death_date" %in% names(clean_df))
  expect_true("year" %in% names(clean_df))
  expect_true(is.factor(clean_df$zone))
  expect_true(is.factor(clean_df$gender))
  expect_true(is.factor(clean_df$is_climate_sensitive_factor))
})

test_that("Feature engineering adds expected features", {
  raw_df <- load_raw_data("../data/raw/climate.csv")
  clean_df <- clean_climate_data(raw_df)
  feat_df <- engineer_features(clean_df)
  expect_true("age_group" %in% names(feat_df))
  expect_true("temp_diff_7_30" %in% names(feat_df))
  expect_true("rain_diff_7_30" %in% names(feat_df))
  expect_true("heat_stress_index" %in% names(feat_df))
})

test_that("Helper categorization functions correctly", {
  expect_equal(categorize_age(3), "Under 5")
  expect_equal(categorize_age(10), "5–14")
  expect_equal(categorize_age(20), "15–24")
  expect_equal(categorize_age(30), "25–44")
  expect_equal(categorize_age(50), "45–64")
  expect_equal(categorize_age(70), "65+")
})

test_that("Trained model results file exists and loads", {
  res_path <- "../models/model_results.rds"
  expect_true(file.exists(res_path))
  ml_res <- readRDS(res_path)
  expect_true("models" %in% names(ml_res))
  expect_true("results" %in% names(ml_res))
  expect_true("best_model" %in% names(ml_res))
})
