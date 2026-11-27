HOURLY_EXPORT_COLS <- c(
  "Year"                     = "year_txt",
  "Date"                     = "day_mt",
  "Hour_End"                 = "hr_txt",
  "PM25_raw"                 = "raw_clean",
  "PM25_final"               = "pm25",
  "PM25_health_cat"          = "pm25_cat",
  "Measurement_Channel"      = "parameter",
  "Thermo_BAM_5014i_reading" = "reg1",
  "MetOne_BAM_1020_reading"  = "reg2",
  "QA_BAMs_Mismatch"         = "flag_collocated",
  "QA_Iso_Spike"             = "flag_spike",
  "QA_Extreme"               = "flag_extreme",
  "QA_Any_Flag"              = "qa_flag",
  "QA_Reason"                = "qa_reason",
  "QA_Value_Subbed"          = "qa_subbed"
)



DAILY_EXPORT_COLS <- c(
  # Date identifiers (shared with hourly)
  "Year"                      = "year_txt",
  "Date"                      = "date_clean",
  
  # PM2.5 summary metrics & health category
  "PM25_24hr_avg"             = "avg_24hr",
  "PM25_24hr_max"             = "max_24hr",
  "PM25_health_cat"           = "pm25_cat_24hr",
  "PM25_Exceeds_NAAQS_24hr"   = "exceeds_naaqs_24hr",
  "PM25_9AM_4hr_avg"          = "avg_9AM4hr",
  "PM25_9AM_8hr_avg"          = "avg_9AM8hr",
  "PM25_4PM_4hr_avg"          = "avg_4PM4hr",
  "PM25_4PM_8hr_avg"          = "avg_4PM8hr",
  
  # Data completeness & instrument runtime (mirrors hourly BAM prefixes)
  "Valid_Hours"               = "n_valid",
  "Thermo_BAM_5014i_hours"    = "instrument_hrs_REG",
  "MetOne_BAM_1020_hours"     = "instrument_hrs_REG2",
  
  # QA/QC summary (shared prefix & matching flag/reason names)
  "QA_Any_Flag"               = "qa_flag",
  "QA_Status"                 = "qa_status",
  "QA_Flagged_Hours"          = "qa_flagged_hrs",
  "QA_Subbed_Hours"           = "qa_subbed_hrs",
  "QA_Reason"                 = "qa_details",
  "QA_Completeness_Flag"      = "completeness_flag",
  "QA_Completeness_Note"      = "completeness_note",
  
  # Weather context
  "Weather_Temp_Max_F"        = "wx_temp_max",
  "Weather_Temp_Min_F"        = "wx_temp_min",
  "Weather_Humidity_Mean_Pct" = "wx_rh_mean",
  "Weather_Wind_Avg_mph"      = "wx_wind_avg",
  "Weather_Wind_Max_mph"      = "wx_wind_max",
  "Weather_Snowfall_in"       = "wx_snowfall",
  "Weather_Precip_in"         = "wx_precip"
)


prep_aq_csv <- function(df, type = c("daily", "hourly"), include_qa = FALSE) {
  type    <- match.arg(type)
  col_map <- EpivalE::aq_export_col_map(type)
  
  if (!isTRUE(include_qa)) {
    col_map <- col_map[!grepl("^(QA_|Measurement_Channel|Thermo_BAM|MetOne_BAM)", names(col_map))]
  }
  
  EpivalE::aq_format_export(df, type = type, col_map = col_map)
}

#' Reformat an Air Quality Data Frame for CSV Export
#'
#' Optionally sorts, then selects, orders, and renames columns using a named
#' character vector (`"Export Name" = "source_col"`). Safely skips any columns
#' in `col_map` that aren't present in `df` (e.g., hidden table columns).
#'
#' @param df Data frame or tibble (daily or hourly).
#' @param col_map Required named character vector (`"Export Name" = "source_col"`).
#' @param keep_unmapped Logical; append columns not listed in `col_map`?
#' @param sort_col Optional source column name to sort by before selecting/renaming.
#' @param sort_desc Logical; sort descending when `sort_col` is provided?
#' @return A formatted tibble ready for CSV export.
aq_format_export <- function(
    df,
    col_map,
    keep_unmapped = FALSE,
    sort_col      = NULL,
    sort_desc     = TRUE
) {
  stopifnot(
    is.data.frame(df),
    is.character(col_map),
    length(col_map) > 0L,
    !is.null(names(col_map)),
    all(nzchar(names(col_map)))
  )
  
  if (!is.null(sort_col)) {
    stopifnot(is.character(sort_col), length(sort_col) == 1L)
    if (sort_col %in% names(df)) {
      df <- if (isTRUE(sort_desc)) {
        dplyr::arrange(df, dplyr::desc(.data[[sort_col]]))
      } else {
        dplyr::arrange(df, .data[[sort_col]])
      }
    }
  }
  
  if (isTRUE(keep_unmapped)) {
    dplyr::select(df, dplyr::any_of(col_map), dplyr::everything())
  } else {
    dplyr::select(df, dplyr::any_of(col_map))
  }
}