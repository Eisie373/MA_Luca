# Keep the garden records that match a hot date for their city.
# Run this after creating combined_day, combined_night, and the hot-days table.

# 1. Load dplyr.
# install.packages("dplyr")
library(dplyr)

# 2. Choose the threshold and load the matching hot-days table.
hot_days_threshold <- 28
hot_days_input <- paste0("hot_days_", hot_days_threshold)

if (!exists(hot_days_input)) {
  stop("Create the table ", hot_days_input, " before running this script.")
}

hot_dates_lookup <- get(hot_days_input)

# 3. Keep rows whose city and date both match the hot-days table.
hot_day_join_keys <- c("city", "date")
filtered_day <- semi_join(combined_day, hot_dates_lookup, by = hot_day_join_keys)
filtered_night <- semi_join(combined_night, hot_dates_lookup, by = hot_day_join_keys)

# 4. Name the filtered tables using the chosen threshold.
day_output_name <- paste0("combined_day_", hot_days_threshold)
night_output_name <- paste0("combined_night_", hot_days_threshold)

assign(day_output_name, filtered_day)
assign(night_output_name, filtered_night)

message("Created ", day_output_name, " with ", nrow(filtered_day), " rows.")
message("Created ", night_output_name, " with ", nrow(filtered_night), " rows.")
