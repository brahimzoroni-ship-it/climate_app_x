# R/data_loading.R
# Load raw dataset from local file storage

load_raw_data <- function(file_path = "data/raw/climate.csv") {
  if (!file.exists(file_path)) {
    stop("Raw dataset not found at: ", file_path)
  }
  df <- read.csv(file_path, stringsAsFactors = FALSE)
  message("Successfully loaded ", nrow(df), " records and ", ncol(df), " variables from ", file_path)
  return(df)
}
