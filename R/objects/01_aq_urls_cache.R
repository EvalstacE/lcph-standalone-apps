#------------------------------------------------------------------------------#
# URLs & shared cache
#------------------------------------------------------------------------------#
AQ_URLS <- list(
  daily  = "https://github.com/EvalstacE/public-data-portal-releases/releases/download/air-quality-latest/aq_daily.rds",
  hourly = "https://github.com/EvalstacE/public-data-portal-releases/releases/download/air-quality-latest/aq_hourly.rds"
)
DEQ_DASH_URL <- "https://gis.mtdeq.us/portal/apps/experiencebuilder/experience/?id=000f42b119c44c7f9c3b4336470c721e"

aq_cache <- new.env(parent = emptyenv())
aq_cache$data <- list(daily = NULL, hourly = NULL, live = NULL)
aq_cache$fetched_at <- list(
  daily  = as.POSIXct(0, origin = "1970-01-01", tz = "UTC"),
  hourly = as.POSIXct(0, origin = "1970-01-01", tz = "UTC"),
  live   = as.POSIXct(0, origin = "1970-01-01", tz = "UTC")
)
aq_cache$disk_dir <- file.path(tempdir(), "httr2_aq_cache")