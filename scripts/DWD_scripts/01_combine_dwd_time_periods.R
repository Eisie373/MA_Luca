# Combine the two Munich DWD temperature files into one time series.

# 1. Load packages.
# install.packages(c("readr", "dplyr"))
library(readr)
library(dplyr)

# 2. Define how to read a DWD text file.
read_dwd <- function(path) {
  read_delim(
    path,
    delim = ";",
    trim_ws = TRUE,
    na = "-999",
    col_types = cols(
      STATIONS_ID = col_character(),
      MESS_DATUM = col_character()
    )
  )
}

# 3. Select and read the two files.
message("Select the Munich DWD file for 2020–2025.")
older <- read_dwd(file.choose())

message("Select the Munich DWD file for 2025–2026.")
newer <- read_dwd(file.choose())

# 4. Combine the rows, resolve overlaps, and sort.
# For each station and timestamp, prefer the older row when it has a temperature.
# A newer row with a temperature takes precedence if the older value is missing.
munich_dwd <- bind_rows(older, newer) |>
  arrange(is.na(TT_10)) |>
  distinct(STATIONS_ID, MESS_DATUM, .keep_all = TRUE) |>
  arrange(STATIONS_ID, MESS_DATUM)

# 5. Save the merged table and check the station IDs.
write_delim(
  munich_dwd,
  "munich_dwd_2020_2026.txt",
  delim = ";",
  na = "-999"
)

print(unique(munich_dwd$STATIONS_ID))
