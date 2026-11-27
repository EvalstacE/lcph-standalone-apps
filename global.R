library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(purrr)
library(lubridate)
library(httr2)
library(reactable)
library(plotly)
library(janitor)
library(here)
library(arcgislayers)
library(arcgisutils)
library(EpivalE)
library(plotly)
library(openxlsx2)
library(sass)




#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#- Authenticate to AGOL with OAuth2 token
#
# #- build named token so to not override default 'token = NULL' 
# set_arc_token(
#   agol = auth_client(
#     client = Sys.getenv("AGOL_CLIENT_ID"),
#     secret = Sys.getenv("AGOL_CLIENT_SECRET"),
#     host   = "https://helenamtmaps.maps.arcgis.com"
#   )
# )


####################################################
####################################################
########       Source all functions      ###########
####################################################

# Load global global helper functions first
function_files <- list.files("R/functions", full.names = TRUE, pattern = "\\.R$")

# Source all files
walk(function_files, function(file) {
  tryCatch({
    source(file, local = FALSE)
    message("✅ Sourced function: ", file)
  }, error = function(e) {
    warning("❌ Failed to source function: ", file, " | Error: ", e$message)
  })
})


####################################################
####################################################
########  Source all global objects      ###########
####################################################

# Load global global helper functions first
object_files <- list.files("R/objects", full.names = TRUE, pattern = "\\.R$")

# Source all files
walk(object_files, function(file) {
  tryCatch({
    source(file, local = FALSE)
    message("✅ Sourced function: ", file)
  }, error = function(e) {
    warning("❌ Failed to source function: ", file, " | Error: ", e$message)
  })
})


#------------------------------------------------------------------------------#
# Preload GitHub .rds archives on startup (date picker bounds)
# Live DEQ pull is fetched lazily in server.R so DEQ slowness never blocks boot
#------------------------------------------------------------------------------#
#


initial_aq_daily  <- get_aq_rds("daily")
initial_aq_hourly <- get_aq_rds("hourly")

today_mt <- today(tzone = "America/Denver")

max_avail <- if (!is.null(initial_aq_daily) && nrow(initial_aq_daily) > 0L) {
  max(today_mt, max(initial_aq_daily$date_clean, na.rm = TRUE))
} else {
  today_mt
}

min_avail <- if (!is.null(initial_aq_daily) && nrow(initial_aq_daily) > 0L) {
  min(initial_aq_daily$date_clean, na.rm = TRUE)
} else {
  max_avail - days(30)
}

default_start <- max(min_avail, max_avail - days(30))