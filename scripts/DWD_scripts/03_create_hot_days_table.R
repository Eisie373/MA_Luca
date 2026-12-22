# Create a table of dates when a DWD reading reached or exceeded the threshold.
# The city and date columns match the keys in combined_day and combined_night.

# 1. Choose the threshold in degrees C and list one DWD table per city.
threshold <- 28
dwd_by_city <- list(
  Munich = DWD_Munich,
  Berlin = DWD_Berlin
)

if (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold)) {
  stop("Enter one numeric temperature threshold in degrees C.")
}

# 2. Find the qualifying dates for each city in German local time.
dates_by_city <- lapply(names(dwd_by_city), function(city_name) {
  dwd_table <- dwd_by_city[[city_name]]
  if (!all(c("MESS_DATUM", "TT_10") %in% names(dwd_table))) {
    stop("The DWD table for ", city_name, " must contain MESS_DATUM and TT_10.")
  }

  temperature <- dwd_table[["TT_10"]]
  reached_threshold <- is.finite(temperature) & temperature != -999 &
    temperature >= threshold

  timestamps <- as.POSIXct(
    as.character(dwd_table[["MESS_DATUM"]][reached_threshold]),
    format = "%Y%m%d%H%M",
    tz = "UTC"
  )
  dates <- as.Date(timestamps, tz = "Europe/Berlin")
  hot_dates <- sort(unique(dates[!is.na(dates)]))

  data.frame(
    city = rep(city_name, length(hot_dates)),
    date = hot_dates,
    stringsAsFactors = FALSE
  )
})

# 3. Combine the dates and create the table named for the threshold.
hot_days_table <- do.call(rbind, dates_by_city)
hot_days_table <- hot_days_table[order(hot_days_table$city, hot_days_table$date), ]
table_name <- paste0("hot_days_", threshold)
assign(table_name, hot_days_table)

# 4. Display the result.
message("Created ", table_name, ".")
print(hot_days_table)
