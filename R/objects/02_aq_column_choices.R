# Individual PM2.5 / instrument checkboxes
DAILY_COL_CHOICES <- c(
  "9AM 4hr Avg"      = "avg_9AM4hr",
  "9AM 8hr Avg"      = "avg_9AM8hr",
  "4PM 4hr Avg"      = "avg_4PM4hr",
  "4PM 8hr Avg"      = "avg_4PM8hr",
  "24hr Avg"         = "avg_24hr",
  "24hr Max"         = "max_24hr",
  "Recorded Hrs"     = "n_valid",
  "REG Channel Hrs"  = "instrument_hrs_REG",
  "REG2 Channel Hrs" = "instrument_hrs_REG2"
)








DAILY_COL_DEFAULT <- c("avg_9AM4hr", "avg_9AM8hr", "avg_4PM4hr", "avg_4PM8hr", "avg_24hr")

# Bundled switches
WX_COLS <- c("wx_temp_max", "wx_rh_mean", "wx_wind_max", "wx_snowfall", "wx_precip")
QA_COLS <- c("qa_status")







