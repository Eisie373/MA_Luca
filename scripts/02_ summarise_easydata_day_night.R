# Summarise the merged easydata table by garden, date, and period.

# 1. Load packages and set options.
# install.packages(c("dplyr", "suncalc"))
library(dplyr)

if (packageVersion("dplyr") < "1.1.1") {
  stop("Please update dplyr with install.packages('dplyr') and restart R.")
}

local_tz <- "Europe/Berlin"
sampling_minutes <- 30
timing_tolerance_seconds <- 0
# Minutes excluded on each side of sunrise and sunset. Use 60 for Simon et al.
sunrise_sunset_buffer_minutes <- 0

if (!is.numeric(sunrise_sunset_buffer_minutes) ||
    length(sunrise_sunset_buffer_minutes) != 1L ||
    !is.finite(sunrise_sunset_buffer_minutes) || sunrise_sunset_buffer_minutes < 0) {
  stop("sunrise_sunset_buffer_minutes must be a non-negative number.")
}

buffer_seconds <- sunrise_sunset_buffer_minutes * 60
maximum_gap_seconds <- sampling_minutes * 60 + timing_tolerance_seconds

# 2. Prepare the readings and date range.
if (!exists("easydata", inherits = TRUE)) {
  stop("Load your merged logger table as easydata before running this script.")
}

readings <- easydata |>
  select(garden_id, city, timestamp, temp_c)

if (!inherits(readings$timestamp, "POSIXct")) {
  readings$timestamp <- as.POSIXct(
    readings$timestamp, format = "%Y-%m-%d %H:%M:%S", tz = local_tz
  )
}

gardens <- distinct(readings, garden_id, city)
if (anyNA(gardens$garden_id) ||
    !all(gardens$city %in% c("Berlin", "Munich"))) {
  stop("Each row needs a garden_id and a city of Berlin or Munich.")
}

missing_timestamps <- sum(is.na(readings$timestamp))
if (missing_timestamps > 0) {
  warning(missing_timestamps, " logger rows have a missing or invalid timestamp.")
}
readings <- filter(readings, !is.na(timestamp))

if (nrow(readings) == 0L || !is.numeric(readings$temp_c)) {
  stop("The easydata table needs valid timestamps and a numeric temp_c column.")
}

local_dates <- as.Date(readings$timestamp, tz = local_tz)
first_date <- min(local_dates)
last_date <- max(local_dates)

solar_dates <- seq(first_date, last_date + 1, by = "day")

# 3. Calculate day and night windows.
get_solar_times <- function(city_name, latitude, longitude) {
  suncalc::getSunlightTimes(
    date = solar_dates,
    lat = latitude,
    lon = longitude,
    keep = c("sunrise", "sunset"),
    tz = local_tz
  ) |>
    mutate(city = city_name)
}

solar <- bind_rows(
  get_solar_times("Berlin", 52.52, 13.41),
  get_solar_times("Munich", 48.14, 11.58)
) |>
  arrange(city, date) |>
  group_by(city) |>
  mutate(next_sunrise = lead(sunrise)) |>
  ungroup() |>
  filter(date <= last_date)

periods <- bind_rows(
  solar |> transmute(
    city, date, period = "day",
    start = sunrise + buffer_seconds,
    end = sunset - buffer_seconds
  ),
  solar |> transmute(
    city, date, period = "night",
    start = sunset + buffer_seconds,
    end = next_sunrise - buffer_seconds
  )
)

if (any(periods$start >= periods$end, na.rm = TRUE)) {
  stop("The sunrise/sunset buffer is too large for at least one period.")
}

garden_periods <- gardens |>
  inner_join(periods, by = "city", relationship = "many-to-many")

# 4. Match readings and check coverage.
period_readings <- garden_periods |>
  left_join(
    readings,
    by = join_by(garden_id, city, start <= timestamp, end > timestamp),
    relationship = "one-to-many"
  )

# Check gaps between usable readings and at the window boundaries.
largest_gap <- function(timestamp, temperature, start, end) {
  usable_times <- as.numeric(timestamp[is.finite(temperature)])
  points <- c(as.numeric(start), sort(unique(usable_times)), as.numeric(end))
  max(diff(points))
}

easydata_period_coverage <- period_readings |>
  group_by(garden_id, city, date, period, start, end) |>
  summarise(
    n_readings = sum(!is.na(timestamp)),
    n_temp = sum(is.finite(temp_c)),
    largest_gap_minutes = largest_gap(timestamp, temp_c, first(start), first(end)) / 60,
    .groups = "drop"
  ) |>
  mutate(
    coverage_status = case_when(
      n_readings == 0L ~ "no readings",
      n_temp == 0L ~ "no usable temperatures",
      largest_gap_minutes > maximum_gap_seconds / 60 ~ "gap too long",
      TRUE ~ "complete"
    )
  ) |>
  arrange(garden_id, date, period)

# 5. Summarise complete periods.
complete_periods <- filter(easydata_period_coverage, coverage_status == "complete")

temperature_statistics <- period_readings |>
  semi_join(complete_periods, by = c("garden_id", "city", "date", "period")) |>
  filter(is.finite(temp_c)) |>
  group_by(garden_id, city, date, period) |>
  summarise(
    Mean = mean(temp_c),
    SD = sd(temp_c),
    Median = median(temp_c),
    MAD = mad(temp_c),
    IQR = IQR(temp_c),
    Min = if (n() > 0L) min(temp_c) else NA_real_,
    Max = if (n() > 0L) max(temp_c) else NA_real_,
    Range = Max - Min,
    .groups = "drop"
  )

# 6. Keep every garden, date, and period.
easydata_day_night <- easydata_period_coverage |>
  mutate(
    n_readings = if_else(coverage_status == "complete", n_readings, 0L),
    n_temp = if_else(coverage_status == "complete", n_temp, 0L)
  ) |>
  left_join(
    temperature_statistics,
    by = c("garden_id", "city", "date", "period"),
    relationship = "one-to-one"
  ) |>
  select(-coverage_status)

# 7. Print coverage counts.
print(count(easydata_period_coverage, coverage_status))
