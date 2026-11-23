# R/model_training.R
# Machine Learning Pipeline: Training and evaluating 5 classification models

suppressPackageStartupMessages({
  library(dplyr)
  library(caret)
  library(e1071)
  library(MASS)
  library(class)
  library(pROC)
  library(PRROC)
})

source("R/data_loading.R")
source("R/data_cleaning.R")
source("R/feature_engineering.R")

train_and_evaluate_models <- function(data_path = "data/raw/climate.csv", output_dir = "models") {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  message("Loading and preparing data for ML pipeline...")
  raw_df <- load_raw_data(data_path)
  clean_df <- clean_climate_data(raw_df)
  feat_df <- engineer_features(clean_df)
  
  # Select features for modeling (exclude ID, death_date, deathdate, location, and character/factor columns that are redundant or cause issues)
  # Target is is_climate_sensitive (convert to factor with valid R variable names for caret if needed, e.g. Class0, Class1)
  modeling_df <- feat_df %>%
    mutate(target = factor(ifelse(is_climate_sensitive == 1, "Class1", "Class0"))) %>%
    dplyr::select(
      target, zone, gender, age, age_group,
      avg_temperature, max_temperature, min_temperature, precipitation,
      elevation, hot_days_30d, max_daily_rain_30d, ndvi_30d, ndvi_90d,
      rain_days_30d, rain_sum_30d, rain_sum_7d, rain_sum_90d, slope,
      tavg_30d, tavg_7d, tavg_90d, temp_range_mean_30d, tmax_30d, tmin_30d,
      temp_diff_7_30, rain_diff_7_30, heat_stress_index
    ) %>%
    na.omit()
  
  # Set seed for reproducibility
  set.seed(42)
  
  # Stratified train/test split (80% train, 20% test)
  train_index <- createDataPartition(modeling_df$target, p = 0.8, list = FALSE)
  train_data <- modeling_df[train_index, ]
  test_data <- modeling_df[-train_index, ]
  
  # Preprocessing for numeric variables (scaling/centering)
  num_vars <- sapply(train_data, is.numeric)
  preproc_values <- preProcess(train_data[, num_vars], method = c("center", "scale"))
  
  train_scaled <- train_data
  test_scaled <- test_data
  train_scaled[, num_vars] <- predict(preproc_values, train_data[, num_vars])
  test_scaled[, num_vars] <- predict(preproc_values, test_data[, num_vars])
  
  results <- list()
  models <- list()
  
  # 1. Logistic Regression
  message("Training Logistic Regression...")
  logit_model <- glm(target ~ ., data = train_scaled, family = binomial)
  logit_prob <- predict(logit_model, newdata = test_scaled, type = "response")
  logit_pred <- factor(ifelse(logit_prob > 0.5, "Class1", "Class0"), levels = c("Class0", "Class1"))
  models$LogisticRegression <- logit_model
  results$LogisticRegression <- evaluate_model_preds(test_scaled$target, logit_pred, logit_prob)
  
  # 2. Naive Bayes
  message("Training Naive Bayes...")
  nb_model <- naiveBayes(target ~ ., data = train_scaled)
  nb_prob <- predict(nb_model, newdata = test_scaled, type = "raw")[, "Class1"]
  nb_pred <- predict(nb_model, newdata = test_scaled)
  models$NaiveBayes <- nb_model
  results$NaiveBayes <- evaluate_model_preds(test_scaled$target, nb_pred, nb_prob)
  
  # 3. LDA (Linear Discriminant Analysis)
  message("Training LDA...")
  # Remove zero variance columns if any
  nzv <- nearZeroVar(train_scaled)
  train_lda <- if(length(nzv) > 0) train_scaled[, -nzv] else train_scaled
  test_lda <- if(length(nzv) > 0) test_scaled[, -nzv] else test_scaled
  
  lda_model <- lda(target ~ ., data = train_lda)
  lda_pred_obj <- predict(lda_model, newdata = test_lda)
  lda_pred <- lda_pred_obj$class
  lda_prob <- lda_pred_obj$posterior[, "Class1"]
  models$LDA <- lda_model
  results$LDA <- evaluate_model_preds(test_scaled$target, lda_pred, lda_prob)
  
  # 4. QDA (Quadratic Discriminant Analysis)
  message("Training QDA...")
  tryCatch({
    qda_model <- qda(target ~ ., data = train_lda)
    qda_pred_obj <- predict(qda_model, newdata = test_lda)
    qda_pred <- qda_pred_obj$class
    qda_prob <- qda_pred_obj$posterior[, "Class1"]
    models$QDA <- qda_model
    results$QDA <- evaluate_model_preds(test_scaled$target, qda_pred, qda_prob)
  }, error = function(e) {
    message("QDA failed due to collinearity or small group size: ", e$message)
    # Fallback dummy evaluation if QDA singularities occur
    models$QDA <- NULL
    results$QDA <- list(accuracy = 0.5, precision = 0, recall = 0, specificity = 0, f1 = 0, balanced_accuracy = 0.5, roc_auc = 0.5, pr_auc = 0.5)
  })
  
  # 5. KNN (K-Nearest Neighbors)
  message("Training KNN...")
  # For KNN, convert factors to dummy variables or use numeric only
  train_knn_x <- model.matrix(target ~ . - 1, data = train_scaled)
  test_knn_x <- model.matrix(target ~ . - 1, data = test_scaled)
  
  # Align columns
  common_cols <- intersect(colnames(train_knn_x), colnames(test_knn_x))
  train_knn_x <- train_knn_x[, common_cols]
  test_knn_x <- test_knn_x[, common_cols]
  
  knn_pred <- knn(train = train_knn_x, test = test_knn_x, cl = train_scaled$target, k = 5, prob = TRUE)
  knn_prob <- attr(knn_pred, "prob")
  # If prediction was Class0, probability of Class1 is 1 - prob
  knn_prob_class1 <- ifelse(knn_pred == "Class1", knn_prob, 1 - knn_prob)
  models$KNN <- list(train_x = train_knn_x, train_cl = train_scaled$target, k = 5)
  results$KNN <- evaluate_model_preds(test_scaled$target, knn_pred, knn_prob_class1)
  
  # Select best model based on Balanced Accuracy and Recall
  metric_df <- data.frame(
    Model = names(results),
    BalancedAccuracy = sapply(results, function(x) x$balanced_accuracy),
    Recall = sapply(results, function(x) x$recall),
    F1 = sapply(results, function(x) x$f1),
    ROCAUC = sapply(results, function(x) x$roc_auc)
  )
  
  best_model_name <- metric_df$Model[which.max(metric_df$BalancedAccuracy)]
  message("Best model selected: ", best_model_name)
  
  saveRDS(list(models = models, results = results, preproc = preproc_values, best_model = best_model_name, metric_df = metric_df), file = file.path(output_dir, "model_results.rds"))
  message("Model training complete. Results saved to ", file.path(output_dir, "model_results.rds"))
  
  return(results)
}

evaluate_model_preds <- function(actual, predicted, probabilities) {
  cm <- confusionMatrix(predicted, actual)
  
  # Handle potential NA in probabilities
  probabilities[is.na(probabilities)] <- 0.5
  
  roc_obj <- tryCatch(roc(response = actual, predictor = probabilities, levels = c("Class0", "Class1"), quiet = TRUE), error = function(e) NULL)
  roc_auc_val <- if(!is.null(roc_obj)) auc(roc_obj) else 0.5
  
  pr_obj <- tryCatch(pr.curve(scores.class0 = probabilities[actual == "Class1"], scores.class1 = probabilities[actual == "Class0"], curve = FALSE), error = function(e) NULL)
  pr_auc_val <- if(!is.null(pr_obj)) pr_obj$auc.integral else 0.5
  
  list(
    confusion_matrix = cm$table,
    accuracy = cm$overall["Accuracy"],
    precision = cm$byClass["Precision"],
    recall = cm$byClass["Sensitivity"], # Sensitivity is Recall
    specificity = cm$byClass["Specificity"],
    f1 = cm$byClass["F1"],
    balanced_accuracy = cm$byClass["Balanced Accuracy"],
    roc_auc = as.numeric(roc_auc_val),
    pr_auc = as.numeric(pr_auc_val),
    roc_obj = roc_obj
  )
}
