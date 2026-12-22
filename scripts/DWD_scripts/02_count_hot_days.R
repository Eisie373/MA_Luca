# Count days when one DWD station reached a temperature threshold.
# Use an imported table with MESS_DATUM (YYYYMMDDHHMM in UTC) and numeric TT_10.

count_hot_days <- function(dwd_table, threshold, start_date, end_date) {
  # 1. Check the input table and temperature threshold.
  if (!all(c("MESS_DATUM", "TT_10") %in% names(dwd_table))) {
    stop("The DWD table must contain MESS_DATUM and TT_10.")
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold)) {
    stop("Enter one numeric temperature threshold in degrees C.")
  }

  # 2. Convert and check the start and end dates.
  start_date <- as.Date(start_date, format = "%Y-%m-%d")
  end_date <- as.Date(end_date, format = "%Y-%m-%d")
  if (length(start_date) != 1L || length(end_date) != 1L ||
      anyNA(c(start_date, end_date)) || start_date > end_date) {
    stop("Enter valid start and end dates in YYYY-MM-DD order.")
  }

  # 3. Find the readings that reached the threshold.
  temperature <- dwd_table[["TT_10"]]
  reached_threshold <- is.finite(temperature) & temperature != -999 &
    temperature >= threshold

  # 4. Convert the selected timestamps to German local dates.
  timestamps <- as.POSIXct(
    as.character(dwd_table[["MESS_DATUM"]][reached_threshold]),
    format = "%Y%m%d%H%M",
    tz = "UTC"
  )
  dates <- as.Date(timestamps, tz = "Europe/Berlin")

  # 5. Count each qualifying date once and include both date bounds.
  in_date_range <- !is.na(dates) & dates >= start_date & dates <= end_date
  length(unique(dates[in_date_range]))
}

# Example using the merged Munich table.
# count_hot_days(munich_dwd, 30, "2025-06-01", "2025-08-31")
