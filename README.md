# MA_Luca
R code for my Master's thesis.

Running Order:
01_merge_easydata_TXT.R
02_ summarise_easydata_day_night.R -> The sunrise/sunset buffer can be set in the beginning of the code
03_prepare_hobo_day_night.R
04_combine_hobo_easydata_day_night.R
01_combine_dwd_time_periods.R
03_create_hot_days_table.R -> The temperature threshold can be set in the beginning of the code
04_filter_combined_to_hot_days.R

Extra (optional)
02_count_hot_days.R -> Run after 01_combine_dwd_time_periods.R to determine a good temperatre threshold
05_export_outputs.R -> Run after all other codes to save all output tables