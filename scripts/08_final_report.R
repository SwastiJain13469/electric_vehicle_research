# 1. Load generated tables
idx_df       <- read.csv("output/tables/state_ev_readiness_index.csv", stringsAsFactors = FALSE)
ineq_df      <- read.csv("output/tables/state_inequality_summary.csv", stringsAsFactors = FALSE)
pearson_df   <- read.csv("output/tables/correlation_pearson.csv", row.names = 1, check.names = FALSE)
spearman_df  <- read.csv("output/tables/correlation_spearman.csv", row.names = 1, check.names = FALSE)

dir.create("output", showWarnings = FALSE, recursive = TRUE)

# Helper: Gini coefficient (Base R)
calc_gini <- function(x) {
  x <- x[!is.na(x) & x >= 0]
  if (length(x) == 0 || sum(x) == 0) return(NA_real_)
  x <- sort(x)
  n <- length(x)
  (2 * sum((1:n) * x)) / (n * sum(x)) - (n + 1) / n
}

# Handle missing vehicle registration states (e.g., Telangana) cleanly
no_veh <- !is.na(idx_df$total_vehicle_registrations) & idx_df$total_vehicle_registrations == 0
idx_df$ev_registrations[no_veh] <- NA
idx_df$ev_share_pct[no_veh]     <- NA

gini_stations <- round(calc_gini(idx_df$charging_stations_count), 4)
gini_per_lakh <- round(calc_gini(idx_df$stations_per_lakh_2026), 4)
gini_ev_reg   <- round(calc_gini(idx_df$ev_registrations), 4)

top5    <- head(idx_df[order(-idx_df$ev_readiness_index), ], 5)
bottom5 <- tail(idx_df[order(-idx_df$ev_readiness_index), ], 5)
bottom5 <- bottom5[order(bottom5$index_rank), ]

# 2. Build report lines
lines <- c(
  "# India State-Level EV Infrastructure & Readiness Analysis — Final Report",
  paste0("Generated on: ", Sys.Date()),
  "",
  "## 1. Dataset & Coverage Overview",
  paste0("- Total States/UTs analyzed: ", nrow(idx_df)),
  "- Note on missing registration data: States/UTs with zero/missing vehicle registration records in source data (such as Telangana) are treated as `NA` for EV registration and EV share metrics rather than zero.",
  "",
  "## 2. Inequality Metrics (Gini Coefficients)",
  paste0("- Charging Stations Count Gini: ", gini_stations),
  paste0("- Charging Stations per Lakh (2026) Gini: ", gini_per_lakh),
  paste0("- EV Registrations Gini: ", gini_ev_reg),
  "",
  "## 3. Composite EV Readiness Index Rankings",
  "### Top 5 States/UTs",
  paste0("- Rank ", top5$index_rank, ": ", top5$state_clean,
         " (Index = ", round(top5$ev_readiness_index, 2),
         ", Stations/Lakh = ", round(top5$stations_per_lakh_2026, 2), ")"),
  "",
  "### Bottom 5 States/UTs",
  paste0("- Rank ", bottom5$index_rank, ": ", bottom5$state_clean,
         " (Index = ", round(bottom5$ev_readiness_index, 2),
         ", Stations/Lakh = ", round(bottom5$stations_per_lakh_2026, 2), ")"),
  "",
  "## 4. Key Correlation Findings",
  paste0("- Pearson r (stations_per_lakh_2026 vs ev_share_pct): ",
         round(pearson_df["stations_per_lakh_2026", "ev_share_pct"], 4)),
  paste0("- Spearman rho (stations_per_lakh_2026 vs ev_share_pct): ",
         round(spearman_df["stations_per_lakh_2026", "ev_share_pct"], 4)),
  paste0("- Pearson r (ev_readiness_index vs ev_share_pct): ",
         round(pearson_df["ev_readiness_index", "ev_share_pct"], 4)),
  paste0("- Spearman rho (ev_readiness_index vs ev_share_pct): ",
         round(spearman_df["ev_readiness_index", "ev_share_pct"], 4)),
  "",
  "## 5. Generated Artifacts",
  "- Tables: `output/tables/state_inequality_summary.csv`, `output/tables/state_ev_readiness_index.csv`, `output/tables/correlation_pearson.csv`, `output/tables/correlation_spearman.csv`",
  "- Charts: `output/graphs/lorenz_curve_ev_stations.png`, `output/graphs/top10_states_ev_density.png`, `output/graphs/top15_ev_readiness_index.png`, `output/graphs/scatter_ev_share_vs_station_density.png`, `output/graphs/correlation_heatmap_pearson.png`"
)

report_path <- "output/final_ev_analysis_report.md"
writeLines(lines, report_path)

cat("=== FINAL REPORT GENERATED ===\n")
cat(paste(lines, collapse = "\n"), "\n")
cat("\nSaved to:", report_path, "\n")
