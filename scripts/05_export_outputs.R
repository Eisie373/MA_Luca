# Save the main workflow tables after running the analysis scripts in this R session.

# 1. List the tables to export.
export_threshold <- 28
output_names <- c(
  "easydata",
  "easydata_period_coverage",
  "easydata_day_night",
  "hobo_day_night",
  "combined_day_night",
  "combined_day",
  "combined_night",
  "DWD_Munich",
  "DWD_Berlin",
  paste0("hot_days_", export_threshold),
  paste0("combined_day_", export_threshold),
  paste0("combined_night_", export_threshold)
)

# 2. Check that the tables are available before writing any files.
output_tables <- mget(output_names, envir = environment(), ifnotfound = list(NULL))
missing_tables <- output_names[!vapply(output_tables, is.data.frame, logical(1))]
if (length(missing_tables) > 0) {
  stop(
    "Run the analysis scripts in this R session to create the following tables.\n",
    paste(missing_tables, collapse = ", "),
    call. = FALSE
  )
}

# 3. Save one CSV per table, using the table name as the filename.
output_dir <- file.path("data", "outputs")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

for (table_name in output_names) {
  output_path <- file.path(output_dir, paste0(table_name, ".csv"))
  readr::write_csv(output_tables[[table_name]], output_path)
  message("Saved ", output_path)
}
