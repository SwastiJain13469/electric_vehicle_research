# 1. Load ranked readiness index dataset and correlation matrix
df <- read.csv("output/tables/state_ev_readiness_index.csv", stringsAsFactors = FALSE)
cor_mat <- read.csv("output/tables/correlation_pearson.csv", row.names = 1, check.names = FALSE)

# Ensure output graphs folder exists
dir.create("output/graphs", showWarnings = FALSE, recursive = TRUE)

# Treat missing vehicle-registration states (e.g., Telangana) as NA for EV share
no_veh <- !is.na(df$total_vehicle_registrations) & df$total_vehicle_registrations == 0
df$ev_share_pct[no_veh] <- NA

# 2. Chart 1: Top 15 States/UTs by Composite EV Readiness Index
top15 <- head(df[order(-df$ev_readiness_index), ], 15)

png("output/graphs/top15_ev_readiness_index.png", width = 950, height = 650, res = 120)
par(mar = c(5, 13, 4, 2))
bp <- barplot(rev(top15$ev_readiness_index),
              names.arg = rev(top15$state_clean),
              horiz = TRUE, las = 1, col = "#1f77b4", border = NA,
              xlim = c(0, max(top15$ev_readiness_index, na.rm = TRUE) * 1.15),
              xlab = "Composite EV Readiness Index (0 - 100)",
              main = "Top 15 States/UTs by EV Readiness Index")
text(rev(top15$ev_readiness_index) + 1.2, bp,
     labels = round(rev(top15$ev_readiness_index), 1),
     cex = 0.85, col = "gray20")
grid(nx = NULL, ny = NA, col = "lightgray", lty = "dotted")
dev.off()

# 3. Chart 2: Scatter Plot — EV Share (%) vs Charging Station Density (per Lakh)
ok_sc <- complete.cases(df$stations_per_lakh_2026, df$ev_share_pct)
sc_df <- df[ok_sc, ]

png("output/graphs/scatter_ev_share_vs_station_density.png", width = 900, height = 620, res = 120)
par(mar = c(5, 5, 4, 2))
plot(sc_df$stations_per_lakh_2026, sc_df$ev_share_pct,
     pch = 19, col = "#2ca02c", cex = 1.25,
     xlab = "Charging Stations per Lakh Population (2026)",
     ylab = "EV Share in Vehicle Registrations (%)",
     main = "EV Share (%) vs. Charging Station Density Across States/UTs")
grid(col = "lightgray", lty = "dotted")
abline(lm(ev_share_pct ~ stations_per_lakh_2026, data = sc_df), col = "#d62728", lwd = 2)

# Label notable/outlier states so plot stays readable
to_label <- sc_df$stations_per_lakh_2026 > 4 | sc_df$ev_share_pct > 7.5
text(sc_df$stations_per_lakh_2026[to_label], sc_df$ev_share_pct[to_label],
     labels = sc_df$state_clean[to_label], pos = 3, cex = 0.72, col = "gray15")
dev.off()

# 4. Chart 3: Pearson Correlation Heatmap
mat <- as.matrix(cor_mat)
n <- nrow(mat)
col_pal <- colorRampPalette(c("#d73027", "#f7f7f7", "#1a9850"))(100)

png("output/graphs/correlation_heatmap_pearson.png", width = 800, height = 680, res = 120)
par(mar = c(8, 10, 4, 3))
image(1:n, 1:n, t(mat[n:1, ]),
      col = col_pal, zlim = c(-1, 1), axes = FALSE,
      xlab = "", ylab = "",
      main = "Pearson Correlation Heatmap (EV Metrics)")
axis(1, at = 1:n, labels = colnames(mat), las = 2, cex.axis = 0.85)
axis(2, at = 1:n, labels = rev(rownames(mat)), las = 2, cex.axis = 0.85)

# Add numeric correlation values inside cells
for (i in 1:n) {
  for (j in 1:n) {
    val <- mat[n - j + 1, i]
    text(i, j, sprintf("%.2f", val), cex = 1.0, font = 2, col = "black")
  }
}
box()
dev.off()

cat("Saved 3 charts in output/graphs/:\n")
cat(" - output/graphs/top15_ev_readiness_index.png\n")
cat(" - output/graphs/scatter_ev_share_vs_station_density.png\n")
cat(" - output/graphs/correlation_heatmap_pearson.png\n")
