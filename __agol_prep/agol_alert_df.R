seed_log <- tibble::tibble(
  log_date        = "2025-12-01",
  morning_aq      = "GOOD",
  afternoon_aq    = "WATCH (Stage 1)",
  alert_called    = "Y",
  alert_time      = "12:00 PM",
  alert_8hr_avg   = 22.0,
  dispersion_fcst = "Poor",
  notes           = "SEED ROW - DELETE AFTER PUBLISHING",
  logged_by       = "SEED",
  logged_at_mt    = "2025-12-01 12:05:00"
)

readr::write_csv(seed_log, "aq_alert_log_seed.csv")


tbl_url <- "https://services1.arcgis.com/zy02xMI7T6QrPvfO/arcgis/rest/services/lcph_aq_alert_log/FeatureServer/0"


set_arc_token(
  agol = auth_client(
    client = Sys.getenv("AGOL_CLIENT_ID"),
    secret = Sys.getenv("AGOL_CLIENT_SECRET"),
    host   = "https://helenamtmaps.maps.arcgis.com"
  )
)

agol_lyr <- arc_open(tbl_url, token = arc_token("agol"))

