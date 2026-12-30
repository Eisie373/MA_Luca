
library(dplyr)

# 1. Find the TXT files.
files <- list.files("data/raw/easydata", pattern = "\\.txt$",
                    full.names = TRUE, recursive = TRUE,
                    ignore.case = TRUE)
if (length(files) == 0) stop("No TXT files found in data/raw/easydata")

# 2. Read one file and give its columns consistent names.
read_one <- function(file) {
  x <- read.csv(file, fileEncoding = "Windows-1252",
                colClasses = "character", check.names = FALSE,
                fill = TRUE, na.strings = c("", "NA"))

  if (ncol(x) < 5 || names(x)[2] != "Time" ||
      !startsWith(names(x)[3], "Celsius") ||
      !startsWith(names(x)[4], "Humidity") ||
      !startsWith(names(x)[5], "Dew Point")) {
    stop("Unexpected columns in ", basename(file))
  }
  if (nrow(x) == 0) stop("No measurements in ", basename(file))

  # Extract garden and city from filename
  parts <- strsplit(basename(file), "_")[[1]]
  if (length(parts) < 3) stop("Unexpected filename: ", basename(file))
  garden <- paste(parts[1:2], collapse = "_")

  city <- if (parts[1] == "MUC") "Munich" else if (parts[1] == "BER") "Berlin" else NA_character_

  # Comments and Serial Number might not appear in every file.
  comments <- if ("Comments" %in% names(x)) x[["Comments"]] else rep(NA_character_, nrow(x))
  serial <- if ("Serial Number" %in% names(x)) x[["Serial Number"]] else rep(NA_character_, nrow(x))

  # Fill missing serial numbers when the file contains only one known serial number.
  known_serials <- unique(serial[!is.na(serial)])
  if (length(known_serials) == 1) serial[is.na(serial)] <- known_serials[1]

  # Paste data together in right format
  data.frame(
    garden_id = garden,
    city = city,
    timestamp_text = x[[2]],
    timestamp = as.POSIXct(x[[2]], format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Berlin"),
    temp_c = as.numeric(x[[3]]),
    rh_pct = as.numeric(x[[4]]),
    dewpoint_c = as.numeric(x[[5]]),
    serial_number = serial,
    comments = comments,
    row_in_file = as.integer(x[[1]]),
    source_file = basename(file)
  )
}

# 3. Read all files, combine their rows, and sort by garden/timestamp
easydata <- do.call(rbind, lapply(files, read_one))
easydata <- easydata[order(easydata$garden_id, easydata$timestamp), ]
row.names(easydata) <- NULL

# 4. Create folder and CSV file
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
csv_data <- easydata
csv_data$timestamp <- format(csv_data$timestamp,
                             "%Y-%m-%d %H:%M:%S", tz = "Europe/Berlin")
write.csv(csv_data, "data/processed/easydata_all_gardens.csv",
          row.names = FALSE, na = "")

# 5.  Output on console
cat("Done:", length(files), "TXT files,",
    length(unique(easydata$garden_id)), "gardens,",
    nrow(easydata), "measurements.\n")
