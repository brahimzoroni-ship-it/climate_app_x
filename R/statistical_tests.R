# R/statistical_tests.R
# Statistical tests and hypothesis testing module

run_statistical_tests <- function(df) {
  results <- list()
  
  # 1. T-test & Mann-Whitney for avg_temperature between climate sensitive vs non-climate sensitive
  temp_0 <- df$avg_temperature[df$is_climate_sensitive == 0]
  temp_1 <- df$avg_temperature[df$is_climate_sensitive == 1]
  
  t_test_temp <- t.test(avg_temperature ~ is_climate_sensitive, data = df)
  wilcox_temp <- wilcox.test(avg_temperature ~ is_climate_sensitive, data = df)
  
  results$temp_ttest <- t_test_temp
  results$temp_wilcox <- wilcox_temp
  
  # 2. Chi-square test for zone vs target
  chi_zone <- chisq.test(table(df$zone, df$is_climate_sensitive))
  results$chi_zone <- chi_zone
  
  # 3. Chi-square test for gender vs target
  chi_gender <- chisq.test(table(df$gender, df$is_climate_sensitive))
  results$chi_gender <- chi_gender
  
  # 4. Correlation matrix of numerical variables
  num_vars <- df %>% dplyr::select(where(is.numeric), -is_climate_sensitive)
  cor_matrix <- cor(num_vars, use = "complete.obs")
  results$cor_matrix <- cor_matrix
  
  message("Statistical tests executed successfully.")
  return(results)
}
