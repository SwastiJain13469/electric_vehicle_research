library(stringr)

# 1. Load cleaned CSV
df <- read.csv("data/raw/EV_Charging_Stations.csv", stringsAsFactors = FALSE)

# 2. Extract CPO / Operator from raw_before_coords
cpo_pattern <- "\\b(Ather|IOCL|Iocl|Tata Power|BPCL|HPCL|Reliance|Adani|BESCOM|MSEDCL|TNEB|KSEB|EESL|ChargeZone|Jio-bp|Statiq|Kazam)\\b"
df$cpo <- str_extract(df$raw_before_coords, regex(cpo_pattern, ignore_case = TRUE))
df$cpo <- ifelse(tolower(df$cpo) == "iocl", "IOCL", df$cpo)

# 3. Extract State / UT from raw_before_coords
states <- c(
  "Andhra Pradesh", "Arunachal Pradesh", "Assam", "Bihar", "Chhattisgarh",
  "Goa", "Gujarat", "Haryana", "Himachal Pradesh", "Jharkhand", "Karnataka",
  "Kerala", "Madhya Pradesh", "Maharashtra", "Manipur", "Meghalaya", "Mizoram",
  "Nagaland", "Odisha", "Punjab", "Rajasthan", "Sikkim", "Tamil Nadu",
  "Telangana", "Tripura", "Uttar Pradesh", "Uttarakhand", "West Bengal",
  "Andaman & Nicobar", "Andaman and Nicobar Islands", "Chandigarh",
  "Dadra & Nagar Haveli", "Daman & Diu",
  "Dadra and Nagar Haveli and Daman and Diu",
  "Delhi", "Jammu & Kashmir", "Jammu and Kashmir", "Ladakh", "Lakshadweep", "Puducherry"
)
state_pattern <- paste0("\\b(", paste(states, collapse = "|"), ")\\b")
df$state <- str_extract(df$raw_before_coords, regex(state_pattern, ignore_case = TRUE))

# 4. Extract Pincode (6 digits) if present
df$pincode <- str_extract(df$raw_before_coords, "\\b[1-9][0-9]{5}\\b")

# 5. Extract Charger Type from charger_and_rest
charger_type_pattern <- "(Type-II\\s*AC|LEV\\s*\\(IS-17017-2-7\\)\\s*DC\\s*Charge\\s*Point|LEV\\s*AC\\s*Charge\\s*point|CCS-II|CHAdeMO|Bharat\\s*DC-001|Bharat\\s*AC-001)"
df$charger_type <- str_extract(df$charger_and_rest, regex(charger_type_pattern, ignore_case = TRUE))

# 6. Extract Power Rating (kW) & Connector Count from charger_and_rest
nums <- str_extract_all(df$charger_and_rest, "[0-9]+\\.?[0-9]*")
df$power_kw <- sapply(nums, function(x) {
  if (length(x) >= 3) as.numeric(x[length(x) - 2]) else NA_real_
})
df$connector_count <- sapply(nums, function(x) {
  if (length(x) >= 1) as.integer(x[length(x)]) else NA_integer_
})

# 7. Summary check in Console
print(colSums(!is.na(df[, c("cpo", "state", "pincode", "charger_type", "power_kw", "connector_count")])))
print(head(df[, c("state", "cpo", "charger_type", "power_kw", "connector_count")], 10))

# 8. Save structured dataset
write.csv(df, "data/EV_Charging_Stations_structured.csv", row.names = FALSE)

library(stringr)

# 1. Raw charging stations CSV load karein
df <- read.csv("data/raw/EV_Charging_Stations.csv", stringsAsFactors = FALSE)

# 2. CPO / Operator extract karein
cpo_pattern <- "\\b(Ather|IOCL|Iocl|Tata Power|BPCL|HPCL|Reliance|Adani|BESCOM|MSEDCL|TNEB|KSEB|EESL|ChargeZone|Jio-bp|Statiq|Kazam)\\b"
df$cpo <- str_extract(df$raw_before_coords, regex(cpo_pattern, ignore_case = TRUE))
df$cpo <- ifelse(tolower(df$cpo) == "iocl", "IOCL", df$cpo)

# 3. State / UT extract karein
states <- c(
  "Andhra Pradesh", "Arunachal Pradesh", "Assam", "Bihar", "Chhattisgarh",
  "Goa", "Gujarat", "Haryana", "Himachal Pradesh", "Jharkhand", "Karnataka",
  "Kerala", "Madhya Pradesh", "Maharashtra", "Manipur", "Meghalaya", "Mizoram",
  "Nagaland", "Odisha", "Punjab", "Rajasthan", "Sikkim", "Tamil Nadu",
  "Telangana", "Tripura", "Uttar Pradesh", "Uttarakhand", "West Bengal",
  "Andaman & Nicobar", "Andaman and Nicobar Islands", "Chandigarh",
  "Dadra & Nagar Haveli", "Daman & Diu",
  "Dadra and Nagar Haveli and Daman and Diu",
  "Delhi", "Jammu & Kashmir", "Jammu and Kashmir", "Ladakh", "Lakshadweep", "Puducherry"
)
state_pattern <- paste0("\\b(", paste(states, collapse = "|"), ")\\b")
df$state <- str_extract(df$raw_before_coords, regex(state_pattern, ignore_case = TRUE))

# 4. Pincode extract karein
df$pincode <- str_extract(df$raw_before_coords, "\\b[1-9][0-9]{5}\\b")

# 5. Charger Type extract karein
charger_type_pattern <- "(Type-II\\s*AC|LEV\\s*\\(IS-17017-2-7\\)\\s*DC\\s*Charge\\s*Point|LEV\\s*AC\\s*Charge\\s*point|CCS-II|CHAdeMO|Bharat\\s*DC-001|Bharat\\s*AC-001)"
df$charger_type <- str_extract(df$charger_and_rest, regex(charger_type_pattern, ignore_case = TRUE))

# 6. Power Rating (kW) & Connector Count extract karein
nums <- str_extract_all(df$charger_and_rest, "[0-9]+\\.?[0-9]*")
df$power_kw <- sapply(nums, function(x) {
  if (length(x) >= 3) as.numeric(x[length(x) - 2]) else NA_real_
})
df$connector_count <- sapply(nums, function(x) {
  if (length(x) >= 1) as.integer(x[length(x)]) else NA_integer_
})

# 7. Ensure data/cleaned exists and save structured CSV
dir.create("data/cleaned", showWarnings = FALSE, recursive = TRUE)
write.csv(df, "data/cleaned/EV_Charging_Stations_structured.csv", row.names = FALSE)

print(file.exists("data/cleaned/EV_Charging_Stations_structured.csv"))
print(dim(df))

