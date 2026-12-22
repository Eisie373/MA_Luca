# Combine the prepared HOBO and EasyData day/night summaries.

# 1. Load packages.
# install.packages(c("dplyr", "tidyr"))
library(dplyr)
library(tidyr)

# 2. Set the date range from the first HOBO date to the last EasyData date.
first_date <- min(hobo_day_night$date)
last_date <- max(easydata_day_night$date)
all_dates <- seq(first_date, last_date, by = "day")

# 3. Combine the two tables and check for duplicate periods.
stacked <- bind_rows(hobo_day_night, easydata_day_night)

if (anyDuplicated(stacked[c("garden_id", "date", "period")]) > 0L) {
  stop("The tables contain duplicate garden/date/period rows.")
}

# 4. Add missing periods and sort by garden, date, and period.
combined_day_night <- stacked |>
  complete(
    nesting(garden_id, city),
    date = all_dates,
    period = c("day", "night")
  ) |>
  filter(date >= first_date, date <= last_date) |>
  select(all_of(names(easydata_day_night))) |>
  arrange(garden_id, date, period)

# 5. Create the day and night tables.
combined_day <- subset(combined_day_night, period == "day")
combined_night <- subset(combined_day_night, period == "night")
