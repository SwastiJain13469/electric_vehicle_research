# 1. Load readiness index dataset (includes merged infrastructure, registration, and income columns)
df <- read.csv("output/tables/state_ev_readiness_index.csv", stringsAsFactors = FALSE)

# Ensure output folders exist
dir.create("output/graphs", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

# 2. Treat missing vehicle-registration states as NA for EV share
no_veh <- !is.na(df$total_vehicle_registrations) & df$total_vehicle_registrations == 0
df$ev_share_pct[no_veh] <- NA

# 3. Detect per-capita income column automatically (or convert to numeric safely)
inc_candidates <- names(df)[grepl("income|per_capita|per\\.capita", names(df), ignore.case = TRUE)]
cat("Detected income-related columns:", paste(inc_candidates, collapse = ", "), "\n\n")

if (length(inc_candidates) > 0) {
  inc_col <- inc_candidates[1]
  # Remove commas/currency symbols if present and convert to numeric
  df$income_num <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(df[[inc_col]]))))
} else {
  df$income_num <- NA_real_
}

# 4. Select key numeric variables for correlation
vars_df <- df[, c("income_num", "stations_per_lakh_2026", "ev_share_pct", "ev_readiness_index")]
names(vars_df) <- c("per_capita_income", "stations_per_lakh_2026", "ev_share_pct", "ev_readiness_index")

# Keep only rows that have non-NA values in core metrics
valid_vars <- vars_df[, colSums(!is.na(vars_df)) >= 3, drop = FALSE]

pearson_mat  <- round(cor(valid_vars, use = "pairwise.complete.obs", method = "pearson"), 4)
spearman_mat <- round(cor(valid_vars, use = "pairwise.complete.obs", method = "spearman"), 4)

cat("=== PEARSON CORRELATION MATRIX ===\n")
print(pearson_mat)

cat("\n=== SPEARMAN CORRELATION MATRIX ===\n")
print(spearman_mat)

# 5. Pairwise correlation tests (r / rho and p-value)
col_names <- colnames(valid_vars)
cat("\n=== PAIRWISE CORRELATION TESTS ===\n")
for (i in seq_len(length(col_names) - 1)) {
  for (j in seq(i + 1, length(col_names))) {
    x <- valid_vars[[i]]
    y <- valid_vars[[j]]
    ok <- complete.cases(x, y)
    if (sum(ok) >= 4) {
      pt <- suppressWarnings(cor.test(x[ok], y[ok], method = "pearson"))
      st <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman"))
      cat(sprintf("%s vs %s (n=%d): Pearson r = %.4f (p=%.4f) | Spearman rho = %.4f (p=%.4f)\n",
                  col_names[i], col_names[j], sum(ok),
                  pt$estimate, pt$p.value, st$estimate, st$p.value))
    }
  }
}

# 6. Save correlation matrices as CSV tables
write.csv(pearson_mat, "output/tables/correlation_pearson.csv", row.names = TRUE)
write.csv(spearman_mat, "output/tables/correlation_spearman.csv", row.names = TRUE)

# 7. Save scatter plot: Income vs Stations per Lakh (if income is available)
if (sum(!is.na(df$income_num)) >= 4) {
  png("output/graphs/scatter_income_vs_stations_density.png", width = 850, height = 600, res = 120)
  ok_sc <- complete.cases(df$income_num, df$stations_per_lakh_2026)
  plot(df$income_num[ok_sc], df$stations_per_lakh_2026[ok_sc],
       pch = 19, col = "#1f77b4", cex = 1.2,
       xlab = "Per Capita Income",
       ylab = "Charging Stations per Lakh Population (2026)",
       main = "Income vs. EV Charging Station Density Across States/UTs")
  grid(col = "lightgray", lty = "dotted")
  abline(lm(df$stations_per_lakh_2026[ok_sc] ~ df$income_num[ok_sc]), col = "#d62728", lwd = 2)
  dev.off()
}

cat("\nSaved correlation tables in output/tables/\n")
