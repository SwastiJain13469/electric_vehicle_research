library(stringr)

# 1. Load cleaned charging stations + raw population/income + raw EV registration
charging <- read.csv("data/cleaned/EV_Charging_Stations_structured.csv", stringsAsFactors = FALSE)
pop_inc  <- read.csv("data/raw/india_statewise_population_income.csv", stringsAsFactors = FALSE)
#ev_reg   <- read.csv("data/raw/ev_registration_raw.csv", stringsAsFactors = FALSE)

# Helper: State / UT names ko ek uniform format mein lana

clean_state <- function(x) {
  # Extra spaces aur case normalize karein
  x_clean <- str_squish(as.character(x))
  x_key   <- tolower(x_clean)
  
  # Trailing "(UT)" aur "&" ko standardize karein
  x_key <- gsub("\\s*\\(ut\\)\\s*$", "", x_key)
  x_key <- gsub("\\s*&\\s*", " and ", x_key)
  x_key <- str_squish(x_key)
  
  # Exact target names jo india_statewise_population_income.csv mein hain
  map_lookup <- c(
    "andaman and nicobar" = "Andaman & Nicobar Islands (UT)",
    "andaman and nicobar islands" = "Andaman & Nicobar Islands (UT)",
    "chandigarh" = "Chandigarh (UT)",
    "dadra and nagar haveli" = "Dadra & Nagar Haveli and Daman & Diu (UT)",
    "daman and diu" = "Dadra & Nagar Haveli and Daman & Diu (UT)",
    "dadra and nagar haveli and daman and diu" = "Dadra & Nagar Haveli and Daman & Diu (UT)",
    "the dadra and nagar haveli and daman and diu" = "Dadra & Nagar Haveli and Daman & Diu (UT)",
    "delhi" = "Delhi (UT)",
    "nct of delhi" = "Delhi (UT)",
    "jammu and kashmir" = "Jammu & Kashmir (UT)",
    "ladakh" = "Ladakh (UT)",
    "lakshadweep" = "Lakshadweep (UT)",
    "andaman and nicobar island" = "Andaman & Nicobar Islands (UT)",
    "ut of dnh and dd" = "Dadra & Nagar Haveli and Daman & Diu (UT)",
    
    "puducherry" = "Puducherry (UT)"
  )
  
  matched <- unname(map_lookup[x_key])
  # Baaki states ko Title Case mein rakhein (jaise "uttar pradesh" -> "Uttar Pradesh")
  ifelse(!is.na(matched), matched, str_to_title(x_key))
}

# 2. State-wise Charging Station summary
charging$state_clean <- clean_state(charging$state)
charging_valid <- charging[!is.na(charging$state_clean) & charging$state_clean != "", ]

stations_by_state <- aggregate(
  x = list(
    charging_stations_count = rep(1, nrow(charging_valid)),
    total_connectors = ifelse(is.na(charging_valid$connector_count), 0, charging_valid$connector_count)
  ),
  by = list(state_clean = charging_valid$state_clean),
  FUN = sum
)

avg_kw <- aggregate(
  power_kw ~ state_clean,
  data = charging_valid,
  FUN = function(v) mean(v, na.rm = TRUE)
)
stations_by_state$avg_power_kw <- avg_kw$power_kw[match(stations_by_state$state_clean, avg_kw$state_clean)]

# 3. Prepare base table from population + income (36 States/UTs)
names(pop_inc) <- make.names(names(pop_inc))
pop_inc$state_clean <- clean_state(pop_inc$State.UT)

merged_df <- merge(pop_inc, stations_by_state, by = "state_clean", all.x = TRUE)
merged_df$charging_stations_count[is.na(merged_df$charging_stations_count)] <- 0
merged_df$total_connectors[is.na(merged_df$total_connectors)] <- 0

# 4. Merge EV registration data (agar state column present ho)
names(ev_reg) <- make.names(names(ev_reg))
ev_state_col <- names(ev_reg)[str_detect(tolower(names(ev_reg)), "state|region|ut")][1]

if (!is.na(ev_state_col)) {
  ev_reg$state_clean <- clean_state(ev_reg[[ev_state_col]])
  ev_reg_clean <- ev_reg[, setdiff(names(ev_reg), ev_state_col), drop = FALSE]
  merged_df <- merge(merged_df, ev_reg_clean, by = "state_clean", all.x = TRUE)
} else {
  print("Note: ev_registration_raw.csv ke column names:")
  print(names(ev_reg))
}

# 5. Per-capita / per-lakh infrastructure metrics
if ("Population.2026..projected." %in% names(merged_df)) {
  merged_df$stations_per_lakh_2026 <- (merged_df$charging_stations_count / merged_df$Population.2026..projected.) * 100000
  merged_df$connectors_per_lakh_2026 <- (merged_df$total_connectors / merged_df$Population.2026..projected.) * 100000
}

# 6. Save final merged dataset
dir.create("data/cleaned", showWarnings = FALSE, recursive = TRUE)
# --- Vehicle & EV registrations aggregation (from vehicle_registrations_500k.csv) ---
veh_df <- if (requireNamespace("data.table", quietly = TRUE)) {
  as.data.frame(data.table::fread("data/raw/vehicle_registrations_500k.csv"))
} else {
  read.csv("data/raw/vehicle_registrations_500k.csv", stringsAsFactors = FALSE)
}

veh_df$state_clean <- clean_state(veh_df$stateName)
veh_df$vehicleCount <- as.numeric(veh_df$vehicleCount)
veh_df$vehicleCount[is.na(veh_df$vehicleCount)] <- 0

# EV rows identify karein (ELECTRIC / EV / PURE EV / BATTERY / PLUG-IN)
is_ev <- grepl("electric|\\bev\\b|battery|plug", tolower(veh_df$fuelName))

total_veh_by_state <- aggregate(
  vehicleCount ~ state_clean,
  data = veh_df,
  FUN = sum
)
names(total_veh_by_state)[2] <- "total_vehicle_registrations"

ev_veh_by_state <- aggregate(
  vehicleCount ~ state_clean,
  data = veh_df[is_ev, ],
  FUN = sum
)
names(ev_veh_by_state)[2] <- "ev_registrations"

merged_df <- merge(merged_df, total_veh_by_state, by = "state_clean", all.x = TRUE)
merged_df <- merge(merged_df, ev_veh_by_state, by = "state_clean", all.x = TRUE)

merged_df$total_vehicle_registrations[is.na(merged_df$total_vehicle_registrations)] <- 0
merged_df$ev_registrations[is.na(merged_df$ev_registrations)] <- 0
merged_df$ev_share_pct <- ifelse(
  merged_df$total_vehicle_registrations > 0,
  (merged_df$ev_registrations / merged_df$total_vehicle_registrations) * 100,
  0
)

write.csv(merged_df, "data/cleaned/merged_state_ev_infrastructure.csv", row.names = FALSE)

# 7. Quick check in Console
print(dim(merged_df))
print(head(merged_df[, c("state_clean", "charging_stations_count", "total_connectors", "stations_per_lakh_2026")], 10))
