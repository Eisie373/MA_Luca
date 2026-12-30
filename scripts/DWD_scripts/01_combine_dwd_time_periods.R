# Combine the DWD temperature files into one time series per city.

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

# 3. Read the files and combine the two periods for one city.
combine_dwd_periods <- function(older_path, newer_path) {
  older <- read_dwd(older_path)
  newer <- read_dwd(newer_path)

  # For each station and timestamp, prefer the older row when it has a temperature.
  # A newer row with a temperature takes precedence if the older value is missing.
  bind_rows(older, newer) |>
    arrange(is.na(TT_10)) |>
    distinct(STATIONS_ID, MESS_DATUM, .keep_all = TRUE) |>
    arrange(STATIONS_ID, MESS_DATUM)
}

# 4. Load the Munich and Berlin tables used by the hot-day scripts.
munich_dwd <- combine_dwd_periods(
  "data/raw/DWD/DWD_MUC_2020-2025.txt",
  "data/raw/DWD/DWD_MUC_2025-2026.txt"
)
DWD_Munich <- munich_dwd
DWD_Berlin <- combine_dwd_periods(
  "data/raw/DWD/DWD_BER_2020-2025.txt",
  "data/raw/DWD/DWD_BER_2025-2026.txt"
)

# 5. Save the merged table and check the station IDs.
write_delim(
  munich_dwd,
  "munich_dwd_2020_2026.txt",
  delim = ";",
  na = "-999"
)

print(unique(munich_dwd$STATIONS_ID))
