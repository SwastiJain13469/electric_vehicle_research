# 1. Load merged state dataset
df <- read.csv("data/cleaned/merged_state_ev_infrastructure.csv", stringsAsFactors = FALSE)

# Ensure output tables folder exists
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

# 2. Handle missing vehicle registration states (e.g., Telangana) as NA instead of 0
no_veh_data <- df$total_vehicle_registrations == 0
df$ev_registrations[no_veh_data] <- NA
df$ev_share_pct[no_veh_data]     <- NA

# 3. Min-Max normalization helper (scales values to 0-1)
min_max_norm <- function(x) {
  rng <- max(x, na.rm = TRUE) - min(x, na.rm = TRUE)
  if (is.na(rng) || rng == 0) return(rep(NA_real_, length(x)))
  (x - min(x, na.rm = TRUE)) / rng
}

# 4. Normalize 4 key indicators
df$norm_stations_per_lakh <- min_max_norm(df$stations_per_lakh_2026)
df$norm_total_stations    <- min_max_norm(df$charging_stations_count)
df$norm_ev_share          <- min_max_norm(df$ev_share_pct)
df$norm_ev_registrations  <- min_max_norm(df$ev_registrations)

# 5. Calculate Composite EV Readiness Index (0 to 100 scale)
# Uses rowMeans with na.rm = TRUE so missing-registration states aren't penalized as 0
indicator_cols <- c("norm_stations_per_lakh", "norm_total_stations",
                    "norm_ev_share", "norm_ev_registrations")

df$ev_readiness_index <- rowMeans(df[, indicator_cols], na.rm = TRUE) * 100

# 6. Rank States/UTs (1 = highest index)
df <- df[order(-df$ev_readiness_index), ]
df$index_rank <- seq_len(nrow(df))

# 7. Print Top 10 and Bottom 10 in Console
cat("=== TOP 10 STATES/UTs (EV Readiness Index) ===\n")
print(head(df[, c("index_rank", "state_clean", "ev_readiness_index",
                  "stations_per_lakh_2026", "ev_share_pct")], 10), row.names = FALSE)

cat("\n=== BOTTOM 10 STATES/UTs (EV Readiness Index) ===\n")
print(tail(df[, c("index_rank", "state_clean", "ev_readiness_index",
                  "stations_per_lakh_2026", "ev_share_pct")], 10), row.names = FALSE)

# 8. Save final ranked table
write.csv(df, "output/tables/state_ev_readiness_index.csv", row.names = FALSE)
cat("\nSaved: output/tables/state_ev_readiness_index.csv\n")
