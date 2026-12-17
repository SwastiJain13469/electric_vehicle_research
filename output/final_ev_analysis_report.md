# India State-Level EV Infrastructure & Readiness Analysis — Final Report
Generated on: 2026-12-17

## 1. Dataset & Coverage Overview
- Total States/UTs analyzed: 36
- Note on missing registration data: States/UTs with zero/missing vehicle registration records in source data (such as Telangana) are treated as `NA` for EV registration and EV share metrics rather than zero.

## 2. Inequality Metrics (Gini Coefficients)
- Charging Stations Count Gini: 0.6251
- Charging Stations per Lakh (2026) Gini: 0.4154
- EV Registrations Gini: 0.6553

## 3. Composite EV Readiness Index Rankings
### Top 5 States/UTs
- Rank 1: Karnataka (Index = 64.1, Stations/Lakh = 3.93)
- Rank 2: Maharashtra (Index = 63.54, Stations/Lakh = 2.49)
- Rank 3: Uttar Pradesh (Index = 61.84, Stations/Lakh = 0.98)
- Rank 4: Delhi (UT) (Index = 52.84, Stations/Lakh = 5.21)
- Rank 5: Goa (Index = 51.98, Stations/Lakh = 9.43)

### Bottom 5 States/UTs
- Rank 32: Nagaland (Index = 5.27, Stations/Lakh = 1.87)
- Rank 33: Sikkim (Index = 4.92, Stations/Lakh = 1.83)
- Rank 34: Andaman & Nicobar Islands (UT) (Index = 3.93, Stations/Lakh = 0.99)
- Rank 35: Dadra & Nagar Haveli and Daman & Diu (UT) (Index = 2.85, Stations/Lakh = 0.13)
- Rank 36: Ladakh (UT) (Index = 1.43, Stations/Lakh = 0.65)

## 4. Key Correlation Findings
- Pearson r (stations_per_lakh_2026 vs ev_share_pct): 0.325
- Spearman rho (stations_per_lakh_2026 vs ev_share_pct): 0.1625
- Pearson r (ev_readiness_index vs ev_share_pct): 0.7458
- Spearman rho (ev_readiness_index vs ev_share_pct): 0.8331

## 5. Generated Artifacts
- Tables: `output/tables/state_inequality_summary.csv`, `output/tables/state_ev_readiness_index.csv`, `output/tables/correlation_pearson.csv`, `output/tables/correlation_spearman.csv`
- Charts: `output/graphs/lorenz_curve_ev_stations.png`, `output/graphs/top10_states_ev_density.png`, `output/graphs/top15_ev_readiness_index.png`, `output/graphs/scatter_ev_share_vs_station_density.png`, `output/graphs/correlation_heatmap_pearson.png`
