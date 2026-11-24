# R/model_training.R
# Machine Learning Pipeline: Training and evaluating 5 classification models with KNN K-tuning

suppressPackageStartupMessages({
  library(dplyr)
  library(caret)
  library(e1071)
  library(MASS)
  library(class)
  library(pROC)
  library(PRROC)
  library(ranger)
  library(xgboost)
  library(gbm)
})

source("R/data_loading.R")
source("R/data_cleaning.R")
source("R/feature_engineering.R")

train_and_evaluate_models <- function(data_path = "data/raw/climate.csv", output_dir = "models") {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  processed_dir <- "data/processed"
  if (!dir.exists(processed_dir)) {
    dir.create(processed_dir, recursive = TRUE)
  }
  
  message("Loading and preparing data for ML pipeline...")
  raw_df <- load_raw_data(data_path)
  clean_df <- clean_climate_data(raw_df)
  feat_df <- engineer_features(clean_df)
  
  # Save processed master dataset for fast Shiny loading
  saveRDS(feat_df, file.path(processed_dir, "df_master.rds"))
  
  # Select features for modeling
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
    qda_train_df <- train_scaled %>% dplyr::select(target, age, avg_temperature, precipitation, elevation, heat_stress_index)
    qda_test_df <- test_scaled %>% dplyr::select(target, age, avg_temperature, precipitation, elevation, heat_stress_index)
    qda_model <- qda(target ~ ., data = qda_train_df)
    qda_pred_obj <- predict(qda_model, newdata = qda_test_df)
    qda_pred <- qda_pred_obj$class
    qda_prob <- qda_pred_obj$posterior[, "Class1"]
    models$QDA <- qda_model
    results$QDA <- evaluate_model_preds(test_scaled$target, qda_pred, qda_prob)
  }, error = function(e) {
    message("QDA training failed: ", e$message)
    models$QDA <- NULL
    results$QDA <- list(confusion_matrix = matrix(0, 2, 2, dimnames = list(c("Class0", "Class1"), c("Class0", "Class1"))), accuracy = 0.5, precision = 0, recall = 0, specificity = 0, f1 = 0, balanced_accuracy = 0.5, roc_auc = 0.5, pr_auc = 0.5, roc_obj = NULL)
  })
  
  # 5. KNN Optimization (K = 1 to 30 with Stratified CV)
  message("Tuning KNN across K = 1 to 30 using Stratified Cross-Validation...")
  k_values <- 1:30
  cv_folds <- createFolds(train_data$target, k = 5, list = TRUE, returnTrain = FALSE)
  
  knn_tuning_results <- data.frame()
  
  for (k in k_values) {
    fold_metrics <- list()
    for (i in seq_along(cv_folds)) {
      val_idx <- cv_folds[[i]]
      fold_train <- train_data[-val_idx, ]
      fold_val <- train_data[val_idx, ]
      
      # Standardize numerical variables using fold_train only (no data leakage)
      num_v <- sapply(fold_train, is.numeric)
      preproc_fold <- preProcess(fold_train[, num_v], method = c("center", "scale"))
      fold_train_s <- fold_train
      fold_val_s <- fold_val
      fold_train_s[, num_v] <- predict(preproc_fold, fold_train[, num_v])
      fold_val_s[, num_v] <- predict(preproc_fold, fold_val[, num_v])
      
      train_x_m <- model.matrix(target ~ . - 1, data = fold_train_s)
      val_x_m <- model.matrix(target ~ . - 1, data = fold_val_s)
      common_c <- intersect(colnames(train_x_m), colnames(val_x_m))
      train_x_m <- train_x_m[, common_c]
      val_x_m <- val_x_m[, common_c]
      
      pred_k <- knn(train = train_x_m, test = val_x_m, cl = fold_train_s$target, k = k, prob = TRUE)
      prob_k <- attr(pred_k, "prob")
      prob_c1 <- ifelse(pred_k == "Class1", prob_k, 1 - prob_k)
      
      ev_fold <- evaluate_model_preds(fold_val_s$target, pred_k, prob_c1)
      fold_metrics[[i]] <- c(
        accuracy = ev_fold$accuracy,
        precision = ev_fold$precision,
        recall = ev_fold$recall,
        f1 = ev_fold$f1,
        balanced_accuracy = ev_fold$balanced_accuracy,
        pr_auc = ev_fold$pr_auc,
        roc_auc = ev_fold$roc_auc
      )
    }
    mean_m <- colMeans(do.call(rbind, fold_metrics), na.rm = TRUE)
    knn_tuning_results <- rbind(knn_tuning_results, data.frame(
      k = k,
      accuracy = ifelse(is.na(mean_m["accuracy"]), 0.5, mean_m["accuracy"]),
      precision = ifelse(is.na(mean_m["precision"]), 0, mean_m["precision"]),
      recall = ifelse(is.na(mean_m["recall"]), 0, mean_m["recall"]),
      f1 = ifelse(is.na(mean_m["f1"]), 0, mean_m["f1"]),
      balanced_accuracy = ifelse(is.na(mean_m["balanced_accuracy"]), 0.5, mean_m["balanced_accuracy"]),
      pr_auc = ifelse(is.na(mean_m["pr_auc"]), 0.5, mean_m["pr_auc"]),
      roc_auc = ifelse(is.na(mean_m["roc_auc"]), 0.5, mean_m["roc_auc"])
    ))
  }
  
  # Composite score prioritizing Balanced Accuracy, F1, Recall, and PR-AUC
  knn_tuning_results$composite_score <- with(knn_tuning_results,
    balanced_accuracy * 0.3 + f1 * 0.3 + recall * 0.2 + pr_auc * 0.2
  )
  
  optimal_k <- knn_tuning_results$k[which.max(knn_tuning_results$composite_score)]
  message("Optimal K selected: ", optimal_k, " (Composite Score: ", round(max(knn_tuning_results$composite_score), 4), ")")
  
  # Evaluate optimal KNN on untouched test set
  train_knn_x <- model.matrix(target ~ . - 1, data = train_scaled)
  test_knn_x <- model.matrix(target ~ . - 1, data = test_scaled)
  common_cols <- intersect(colnames(train_knn_x), colnames(test_knn_x))
  train_knn_x <- train_knn_x[, common_cols]
  test_knn_x <- test_knn_x[, common_cols]
  
  knn_pred <- knn(train = train_knn_x, test = test_knn_x, cl = train_scaled$target, k = optimal_k, prob = TRUE)
  knn_prob <- attr(knn_pred, "prob")
  knn_prob_class1 <- ifelse(knn_pred == "Class1", knn_prob, 1 - knn_prob)
  
  models$KNN <- list(train_x = train_knn_x, train_cl = train_scaled$target, k = optimal_k)
  results$KNN <- evaluate_model_preds(test_scaled$target, knn_pred, knn_prob_class1)
  
  # Caret Train Control for remaining models
  cv_ctrl <- trainControl(
    method = "cv",
    number = 5,
    classProbs = TRUE,
    summaryFunction = twoClassSummary,
    savePredictions = "final",
    allowParallel = TRUE
  )

  # 6. Random Forest (via ranger)
  message("Tuning Random Forest (ranger)...")
  rf_grid <- expand.grid(
    mtry = c(2, floor(sqrt(ncol(train_scaled))), 10),
    splitrule = "gini",
    min.node.size = c(1, 5, 10)
  )
  rf_model <- train(
    target ~ ., data = train_scaled,
    method = "ranger",
    trControl = cv_ctrl,
    tuneGrid = rf_grid,
    metric = "ROC",
    importance = 'impurity'
  )
  rf_prob <- predict(rf_model, newdata = test_scaled, type = "prob")[, "Class1"]
  rf_pred <- predict(rf_model, newdata = test_scaled)
  models$RandomForest <- rf_model
  results$RandomForest <- evaluate_model_preds(test_scaled$target, rf_pred, rf_prob)

  # 7. XGBoost
  message("Tuning XGBoost...")
  xgb_grid <- expand.grid(
    nrounds = c(50, 100),
    max_depth = c(3, 6),
    eta = c(0.01, 0.1),
    gamma = 0,
    colsample_bytree = c(0.6, 0.8),
    min_child_weight = 1,
    subsample = c(0.7, 1)
  )
  xgb_model <- train(
    target ~ ., data = train_scaled,
    method = "xgbTree",
    trControl = cv_ctrl,
    tuneGrid = xgb_grid,
    metric = "ROC",
    verbosity = 0
  )
  xgb_prob <- predict(xgb_model, newdata = test_scaled, type = "prob")[, "Class1"]
  xgb_pred <- predict(xgb_model, newdata = test_scaled)
  models$XGBoost <- xgb_model
  results$XGBoost <- evaluate_model_preds(test_scaled$target, xgb_pred, xgb_prob)

  # 8. Gradient Boosting (GBM)
  message("Tuning Gradient Boosting (GBM)...")
  gbm_grid <- expand.grid(
    interaction.depth = c(1, 3, 5),
    n.trees = c(50, 100, 150),
    shrinkage = c(0.01, 0.1),
    n.minobsinnode = 10
  )
  gbm_model <- train(
    target ~ ., data = train_scaled,
    method = "gbm",
    trControl = cv_ctrl,
    tuneGrid = gbm_grid,
    metric = "ROC",
    verbose = FALSE
  )
  gbm_prob <- predict(gbm_model, newdata = test_scaled, type = "prob")[, "Class1"]
  gbm_pred <- predict(gbm_model, newdata = test_scaled)
  models$GBM <- gbm_model
  results$GBM <- evaluate_model_preds(test_scaled$target, gbm_pred, gbm_prob)

  # Select best model based on Balanced Accuracy
  metric_df <- data.frame(
    Model = names(results),
    BalancedAccuracy = sapply(results, function(x) x$balanced_accuracy),
    Recall = sapply(results, function(x) x$recall),
    F1 = sapply(results, function(x) x$f1),
    ROCAUC = sapply(results, function(x) x$roc_auc),
    PRAUC = sapply(results, function(x) x$pr_auc)
  )
  
  best_model_name <- metric_df$Model[which.max(metric_df$BalancedAccuracy)]
  message("Best model selected: ", best_model_name)
  
  saveRDS(list(
    models = models,
    results = results,
    preproc = preproc_values,
    best_model = best_model_name,
    metric_df = metric_df,
    knn_tuning_results = knn_tuning_results,
    optimal_k = optimal_k
  ), file = file.path(output_dir, "model_results.rds"))
  
  message("Model training complete. Results saved to ", file.path(output_dir, "model_results.rds"))
  
  return(results)
}

evaluate_model_preds <- function(actual, predicted, probabilities) {
  cm <- confusionMatrix(predicted, actual)
  
  probabilities[is.na(probabilities)] <- 0.5
  
  acc <- as.numeric(cm$overall["Accuracy"])
  prec <- as.numeric(cm$byClass["Precision"])
  rec <- as.numeric(cm$byClass["Sensitivity"])
  spec <- as.numeric(cm$byClass["Specificity"])
  f1_val <- as.numeric(cm$byClass["F1"])
  bal_acc <- as.numeric(cm$byClass["Balanced Accuracy"])
  
  if(is.na(prec)) prec <- 0
  if(is.na(rec)) rec <- 0
  if(is.na(spec)) spec <- 0
  if(is.na(f1_val)) f1_val <- 0
  if(is.na(bal_acc)) bal_acc <- 0.5
  
  roc_obj <- tryCatch(roc(response = actual, predictor = probabilities, levels = c("Class0", "Class1"), quiet = TRUE), error = function(e) NULL)
  roc_auc_val <- if(!is.null(roc_obj)) auc(roc_obj) else 0.5
  
  pr_obj <- tryCatch(pr.curve(scores.class0 = probabilities[actual == "Class1"], scores.class1 = probabilities[actual == "Class0"], curve = FALSE), error = function(e) NULL)
  pr_auc_val <- if(!is.null(pr_obj)) pr_obj$auc.integral else 0.5
  
  list(
    confusion_matrix = cm$table,
    accuracy = acc,
    precision = prec,
    recall = rec,
    specificity = spec,
    f1 = f1_val,
    balanced_accuracy = bal_acc,
    roc_auc = as.numeric(roc_auc_val),
    pr_auc = as.numeric(pr_auc_val),
    roc_obj = roc_obj
  )
}

# Execute training and evaluation if run as script
if (!interactive()) {
  train_and_evaluate_models()
}
