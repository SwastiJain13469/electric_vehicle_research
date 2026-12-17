# 03_data_validation.R
# Runs post-merge validation checks on data/cleaned/merged_state_ev_infrastructure.csv

merged_path <- "data/cleaned/merged_state_ev_infrastructure.csv"
stopifnot("Merged dataset not found!" = file.exists(merged_path))

df <- read.csv(merged_path, stringsAsFactors = FALSE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

checks <- list()

add_check <- function(name, passed, details) {
  checks[[length(checks) + 1]] <<- data.frame(
    check_name = name,
    passed = isTRUE(passed),
    details = as.character(details),
    stringsAsFactors = FALSE
  )
}

# Check 1: Expected 36 States/UTs
add_check(
  "state_ut_count_36",
  nrow(df) == 36,
  paste0("Row count = ", nrow(df), " (expected 36)")
)

# Check 2: No missing or duplicate cleaned state names
no_na_state <- sum(is.na(df$state_clean) | trimws(df$state_clean) == "") == 0
no_dup_state <- length(unique(df$state_clean)) == nrow(df)
add_check(
  "clean_state_unique_non_empty",
  no_na_state && no_dup_state,
  paste0("Missing states = ", sum(is.na(df$state_clean)),
         ", Unique states = ", length(unique(df$state_clean)))
)

# Check 3: Charging stations & 2026 density non-negative and non-NA
valid_stations <- all(!is.na(df$charging_stations_count) & df$charging_stations_count >= 0)
valid_density  <- all(!is.na(df$stations_per_lakh_2026) & df$stations_per_lakh_2026 >= 0)
add_check(
  "stations_and_density_valid",
  valid_stations && valid_density,
  paste0("Min stations = ", min(df$charging_stations_count, na.rm = TRUE),
         ", Max density = ", round(max(df$stations_per_lakh_2026, na.rm = TRUE), 2))
)

# Check 4: EV share percentage within [0, 100] where vehicle data exists
has_veh <- !is.na(df$total_vehicle_registrations) & df$total_vehicle_registrations > 0
valid_share <- all(!is.na(df$ev_share_pct[has_veh]) &
                     df$ev_share_pct[has_veh] >= 0 &
                     df$ev_share_pct[has_veh] <= 100)
add_check(
  "ev_share_pct_in_range",
  valid_share,
  paste0("States with vehicle data = ", sum(has_veh),
         ", Zero/missing registration states = ", sum(!has_veh))
)

# Check 5: Identify states with zero vehicle registrations (e.g., Telangana)
missing_veh_states <- df$state_clean[!has_veh]
add_check(
  "missing_vehicle_reg_states_flagged",
  TRUE,
  if (length(missing_veh_states) > 0) {
    paste0("Zero/missing registration states: ", paste(missing_veh_states, collapse = ", "))
  } else {
    "All states have positive vehicle registration counts"
  }
)

validation_df <- do.call(rbind, checks)
write.csv(validation_df, "output/tables/data_validation_report.csv", row.names = FALSE)

cat("=== DATA VALIDATION RESULTS ===\n")
print(validation_df, row.names = FALSE)
cat("\nSaved: output/tables/data_validation_report.csv\n")
