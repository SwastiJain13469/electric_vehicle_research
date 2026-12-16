library(pdftools)
pdf_file <- "data/BEE_EV_Charging_Stations.pdf"
text_data <- pdf_text(pdf_file)
length(text_data)
cat(text_data[1])
# 1. Word-level coordinates nikalna
words_list <- pdf_data(pdf_file)

# Pehle page ke shuru ke words dekh kar x/y alignment samajhna
head(words_list[[1]], 30)

# 2. Har page ke words ko y-coordinate ke hisab se lines mein group karna
extract_page_lines <- function(df, y_tol = 4) {
  df <- df[order(df$y, df$x), ]
  df$line_id <- cumsum(c(1, diff(df$y) > y_tol))
  
  lines <- sapply(split(df, df$line_id), function(line_df) {
    line_df <- line_df[order(line_df$x), ]
    paste(line_df$text, collapse = " ")
  })
  as.character(lines)
}

all_lines <- unlist(lapply(words_list, extract_page_lines))

# 3. Raw lines ko temporary text/csv mein save karke verify karna
writeLines(all_lines, "output/raw_pdf_lines.txt")
head(all_lines, 25)
# 4. Jahan line "Ather " ya "IOCL " ya "Tata Power " (ya kisi CPO) se start nahi ho rahi,
# use pichli line ke saath jodna (wrapped address lines fix karne ke liye)
cpo_pattern <- "^(Ather|IOCL|Tata Power|BPCL|HPCL|Reliance|Adani|BESCOM|MSEDCL|TNEB|KSEB|EESL|ChargeZone|Jio-bp|Statiq|Kazam)\\b"

merged_lines <- character()
for (ln in all_lines) {
  ln_trim <- trimws(ln)
  if (nzchar(ln_trim) == FALSE) next
  
  if (length(merged_lines) == 0 || grepl(cpo_pattern, ln_trim)) {
    merged_lines <- c(merged_lines, ln_trim)
  } else {
    merged_lines[length(merged_lines)] <- paste(merged_lines[length(merged_lines)], ln_trim)
  }
}

# 5. Har record se Latitude, Longitude aur trailing numbers/charger info nikalna
parsed_df <- do.call(rbind, lapply(merged_lines, function(x) {
  # Latitude aur Longitude (decimal numbers jaise 13.622645  79.414697)
  coords_match <- regmatches(x, regexpr("\\b\\d{1,2}\\.\\d{4,}\\s+\\d{1,3}\\.\\d{4,}\\b", x))
  lat <- NA
  lon <- NA
  before_coords <- x
  after_coords <- ""
  
  if (length(coords_match) > 0 && nzchar(coords_match)) {
    parts_after <- strsplit(x, coords_match, fixed = TRUE)[[1]]
    before_coords <- trimws(parts_after[1])
    after_coords <- if (length(parts_after) > 1) trimws(parts_after[2]) else ""
    
    coords_split <- strsplit(trimws(coords_match), "\\s+")[[1]]
    lat <- coords_split[1]
    lon <- coords_split[2]
  }
  
  data.frame(
    raw_before_coords = before_coords,
    latitude = lat,
    longitude = lon,
    charger_and_rest = after_coords,
    raw_line = x,
    stringsAsFactors = FALSE
  )
}))
# `<NA>` ya khali latitude/longitude wali rows hatana
clean_df <- parsed_df[
  !is.na(parsed_df$latitude) &
    trimws(parsed_df$latitude) != "" &
    !is.na(parsed_df$longitude) &
    trimws(parsed_df$longitude) != "",
]

# Clean data ko CSV mein save karna
write.csv(clean_df, "data/EV_Charging_Stations.csv", row.names = FALSE)

# Check karein ki ab kitni rows bachi hain aur pehli row kaisi dikhti hai
nrow(clean_df)
head(clean_df[, c("latitude", "longitude", "charger_and_rest")], 5)


# 6. CSV save karna aur pehle kuch rows check karna
#write.csv(parsed_df, "data/EV_Charging_Stations.csv", row.names = FALSE)
head(parsed_df[, c("latitude", "longitude", "charger_and_rest")], 10)
