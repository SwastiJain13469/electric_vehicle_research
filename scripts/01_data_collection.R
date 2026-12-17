# 01_data_collection.R
# Verifies raw input datasets required by the EV infrastructure & readiness pipeline

raw_files <- c(
  "data/raw/EV_Charging_Stations_structured.csv",
  "data/raw/india_statewise_population_income.csv",
  "data/raw/state_month_fuel_aggregated.csv",
  "data/raw/vehicle_registrations_500k.csv"
)

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

cat("=== RAW DATASET COLLECTION CHECK ===\n")

collection_summary <- do.call(rbind, lapply(raw_files, function(f) {
  exists_flag <- file.exists(f)
  info <- if (exists_flag) file.info(f) else NULL
  size_mb <- if (exists_flag) round(info$size / (1024^2), 2) else NA_real_
  
  # Read header/row count safely if file exists
  n_rows <- NA_integer_
  n_cols <- NA_integer_
  if (exists_flag) {
    tmp <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(tmp)) {
      n_rows <- nrow(tmp)
      n_cols <- ncol(tmp)
    }
  }
  
  cat(sprintf("- %s | Exists: %s | Size: %s MB | Rows: %s | Cols: %s\n",
              f, exists_flag,
              ifelse(is.na(size_mb), "NA", size_mb),
              ifelse(is.na(n_rows), "NA", n_rows),
              ifelse(is.na(n_cols), "NA", n_cols)))
  
  data.frame(
    file_path = f,
    exists = exists_flag,
    size_mb = size_mb,
    rows = n_rows,
    cols = n_cols,
    checked_at = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )
}))

write.csv(collection_summary, "output/tables/data_collection_summary.csv", row.names = FALSE)
cat("\nSaved: output/tables/data_collection_summary.csv\n")
