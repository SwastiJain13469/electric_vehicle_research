df <- read.csv("data/cleaned/merged_state_ev_infrastructure.csv", stringsAsFactors = FALSE)

dir.create("output/graphs", showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

calc_gini <- function(x) {
  x <- x[!is.na(x) & x >= 0]
  if (length(x) == 0 || sum(x) == 0) return(NA_real_)
  x <- sort(x)
  n <- length(x)
  return((2 * sum((1:n) * x)) / (n * sum(x)) - (n + 1) / n)
}

gini_stations <- calc_gini(df$charging_stations_count)
gini_per_lakh <- calc_gini(df$stations_per_lakh_2026)
gini_ev_reg   <- calc_gini(df$ev_registrations)

cat("Gini (Charging Stations Count):   ", round(gini_stations, 4), "\n")
cat("Gini (Stations per Lakh 2026):    ", round(gini_per_lakh, 4), "\n")
cat("Gini (EV Registrations):          ", round(gini_ev_reg, 4), "\n\n")

df_sorted <- df[order(-df$stations_per_lakh_2026), ]
cat("Top 10 States/UTs (Stations per Lakh):\n")
print(head(df_sorted[, c("state_clean", "charging_stations_count", "stations_per_lakh_2026", "ev_share_pct")], 10), row.names = FALSE)

png("output/graphs/lorenz_curve_ev_stations.png", width = 800, height = 600, res = 120)
x_sorted <- sort(df$charging_stations_count)
plot(c(0, (1:length(x_sorted)) / length(x_sorted)),
     c(0, cumsum(x_sorted) / sum(x_sorted)),
     type = "l", lwd = 2.5, col = "#1f77b4",
     xlab = "Cumulative Share of States/UTs",
     ylab = "Cumulative Share of EV Charging Stations",
     main = paste0("Lorenz Curve: EV Charging Stations (Gini = ", round(gini_stations, 3), ")"))
abline(0, 1, lty = 2, col = "gray40", lwd = 1.5)
dev.off()

top10 <- head(df_sorted, 10)
png("output/graphs/top10_states_ev_density.png", width = 900, height = 600, res = 120)
par(mar = c(5, 12, 4, 2))
barplot(rev(top10$stations_per_lakh_2026),
        names.arg = rev(top10$state_clean),
        horiz = TRUE, las = 1, col = "#2ca02c", border = NA,
        xlab = "Charging Stations per Lakh Population (2026)",
        main = "Top 10 States/UTs by EV Charging Density")
dev.off()

write.csv(df_sorted, "output/tables/state_inequality_summary.csv", row.names = FALSE)
