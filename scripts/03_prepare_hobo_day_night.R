# Clean HOBO data, summarise day night, and match with EasyData

# 1. Read and check the input table.
hobo_files <- list.files("data/raw/hobo", pattern = "\\.csv$",
                         full.names = TRUE, ignore.case = TRUE)
if (length(hobo_files) != 1L) {
  stop("Expected one HOBO CSV in data/raw/hobo. Found ", length(hobo_files), ".")
}
hobo <- read.csv(hobo_files[[1]], check.names = FALSE)

stat_columns <- c("Mean", "SD", "Median", "MAD", "IQR", "Min", "Max", "Range")
required_columns <- c(
  "variable", "name", "city", "year", "month", "day", "day.night",
  "Datalevel", stat_columns
)
missing_columns <- setdiff(required_columns, names(hobo))

if (length(missing_columns) > 0L) {
  stop("Missing HOBO columns: ", paste(missing_columns, collapse = ", "))
}

# 2. Filter temperature rows.
clean_label <- function(x) {
  tolower(trimws(gsub("[\"']", "", as.character(x))))
}

levels_to_remove <- c(
  "imputed_daily_hobo_data",
  "yearly_hobo_data",
  "imputed_yearly_hobo_data",
  "monthly_hobo_data",
  "imputed_monthly_hobo_data"
)

keep_row <- hobo$variable %in% "Temp_Cels" &
  !(clean_label(hobo$day.night) %in% "daily") &
  !(clean_label(hobo$Datalevel) %in% levels_to_remove)

hobo_filtered <- hobo[keep_row, , drop = FALSE]

if (nrow(hobo_filtered) == 0L) {
  stop("No HOBO rows matched the temperature and data-level filters.")
}

# 3. Correct cities and build garden IDs.
garden_name <- trimws(as.character(hobo_filtered$name))
city_label <- clean_label(hobo_filtered$city)

berlin_gardens <- c("AKT", "GDB", "WL", "MG", "WS", "VG")
correct_city <- garden_name %in% berlin_gardens & city_label %in% "munich"
city_label[correct_city] <- "berlin"

if (anyNA(garden_name) || any(garden_name == "") ||
    !all(city_label %in% c("berlin", "munich"))) {
  stop("Every retained HOBO row needs a garden name and a city of Berlin or Munich.")
}

city <- ifelse(city_label == "berlin", "Berlin", "Munich")
garden_id <- paste0(ifelse(city == "Berlin", "BER_", "MUC_"), garden_name)

# 4. Prepare dates and temperature summaries.
# Use the recorded HOBO date for each night.
date <- as.Date(
  paste(hobo_filtered$year, hobo_filtered$month, hobo_filtered$day, sep = "-"),
  format = "%Y-%m-%d"
)
period <- clean_label(hobo_filtered$day.night)

if (anyNA(date) || !all(period %in% c("day", "night"))) {
  stop("Check the year, month, day, and day.night values in the retained HOBO rows.")
}

hobo_observed <- data.frame(
  garden_id, city, date, period,
  as.data.frame(hobo_filtered[stat_columns])
)

# Stop if garden, date, and period keys are duplicated.
key_columns <- c("garden_id", "city", "date", "period")
period_keys <- hobo_observed[key_columns]
repeated_key <- duplicated(period_keys)
if (any(repeated_key)) {
  print(unique(period_keys[repeated_key, , drop = FALSE]))
  stop("Some HOBO garden/date/period combinations have more than one row.")
}

# 5. Add missing day and night rows.
garden_list <- unique(hobo_observed[c("garden_id", "city")])
date_periods <- expand.grid(
  date = seq(min(date), max(date), by = "day"),
  period = c("day", "night"),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
calendar <- merge(garden_list, date_periods, by = NULL)

hobo_aligned <- merge(
  calendar, hobo_observed, by = key_columns, all.x = TRUE, sort = FALSE
)

# 6. Match the EasyData column layout and sort.
missing_time <- as.POSIXct(NA_character_, format = "%Y-%m-%d %H:%M:%S",
                          tz = "Europe/Berlin")
hobo_aligned$start <- missing_time
hobo_aligned$end <- missing_time
hobo_aligned$n_readings <- NA_integer_
hobo_aligned$n_temp <- NA_integer_
hobo_aligned$largest_gap_minutes <- NA_real_

output_columns <- c(
  "garden_id", "city", "date", "period", "start", "end",
  "n_readings", "n_temp", "largest_gap_minutes", stat_columns
)
row_order <- with(hobo_aligned, order(garden_id, date, period))
hobo_day_night <- hobo_aligned[row_order, output_columns]
