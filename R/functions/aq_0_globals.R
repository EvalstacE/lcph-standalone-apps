#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
# Internal Helpers
#----------------------------------------------------------------------------#


trunc_1dp <- function(x) {
  floor((x + 1e-9) * 10) / 10
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
#' Default Regulatory Month (Oct–Feb; falls back to Feb off-season)
default_reg_month <- function(date = lubridate::today("America/Denver")) {
  mo <- as.character(lubridate::month(date))
  if (mo %in% c("10", "11", "12", "1", "2")) mo else "2"
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

default_reg_month <- function(date = lubridate::today("America/Denver")) {
  mo <- as.character(lubridate::month(date))
  if (mo %in% c("10", "11", "12", "1", "2")) mo else "2"
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

get_reg_seasons <- function(dates) {
  d <- dates[!is.na(dates)]
  if (length(d) == 0L) {
    yr <- lubridate::year(lubridate::today(tzone = "America/Denver"))
    return(sprintf("%d - %d", yr, yr + 1L))
  }
  mo <- lubridate::month(d)
  yr <- lubridate::year(d)
  start_yrs <- unique(dplyr::case_when(
    mo >= 10L ~ yr,
    mo <= 2L  ~ yr - 1L,
    TRUE      ~ NA_integer_
  ))
  start_yrs <- sort(stats::na.omit(start_yrs), decreasing = TRUE)
  if (length(start_yrs) == 0L) {
    cur_yr <- lubridate::year(lubridate::today(tzone = "America/Denver"))
    start_yrs <- cur_yr
  }
  sprintf("%d - %d", start_yrs, start_yrs + 1L)
}


#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

calc_today_window <- function(hourly_df, cutoff_hour, window_hrs) {
  if (is.null(hourly_df) || nrow(hourly_df) == 0L) return(NA_real_)
  now_mt    <- lubridate::with_tz(Sys.time(), "America/Denver")
  today_d   <- lubridate::today(tzone = "America/Denver")
  cutoff_ts <- as.POSIXct(
    sprintf("%s %02d:00:00", today_d, cutoff_hour),
    tz = "America/Denver"
  )
  if (now_mt < cutoff_ts) return(NA_real_)
  
  vals <- hourly_df$raw_clean[
    hourly_df$date_mt >= (cutoff_ts - lubridate::dhours(window_hrs)) &
      hourly_df$date_mt < cutoff_ts
  ]
  if (length(vals) == 0L || all(is.na(vals))) return(NA_real_)
  round(mean(vals, na.rm = TRUE), 1)
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

qa_status_badge <- function(value) {
  badge_style <- switch(
    value,
    "Substituted" = "background:#e8eef7; color:#395D9C;",
    "Flagged"     = "background:#fdecea; color:#b42318;",
    "Partial"     = "background:#fef4e5; color:#9a5b13;",
    "background:#e6f6f4; color:#010e1e;"
  )
  htmltools::span(
    value,
    style = paste0(
      badge_style,
      "padding: 1px 7px; border-radius: 999px; font-size: 0.72rem; font-weight: 600;"
    )
  )
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

pm25_cat_badge <- function(value) {
  if (is.na(value) || !nzchar(as.character(value))) return("—")
  cols <- EpivalE::aq_pm25_palette(value, palette = "accessible")
  htmltools::span(
    as.character(value),
    style = sprintf(
      "background:%s; color:%s; padding: 1px 7px; border-radius: 999px; font-size: 0.72rem; font-weight: 600; white-space: nowrap;",
      cols$bg[1], cols$fg[1]
    )
  )
}


#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#


#' Single-Metric KPI Card (Used for Hourly Latest & Rolling 8-hr)
aq_kpi_card <- function(label, value_txt, sub_txt, bg = "#f3f4f6", fg = "#000000") {
  htmltools::div(
    class = "aq-kpi-card p-3 rounded-2",
    style = sprintf("background-color:%s; color:%s;", bg, fg),
    htmltools::div(class = "aq-kpi-label text-uppercase small fw-semibold", label),
    htmltools::div(class = "aq-kpi-value fs-2 fw-bold my-1", value_txt),
    htmltools::div(class = "aq-kpi-sub small opacity-75", sub_txt)
  )
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
#' Dual-Metric Window Card (Used for Daily 9 AM and 4 PM 4hr/8hr Cards)
aq_window_card <- function(heading, val_4hr, val_8hr) {
  fmt_val <- function(x) if (is.null(x) || is.na(x)) "-" else sprintf("%.1f", x)
  
  htmltools::div(
    class = "aq-window-card p-3 rounded-2 bg-light",
    htmltools::div(class = "text-center fw-bold mb-2", heading),
    htmltools::div(
      class = "row g-2",
      htmltools::div(
        class = "col-6",
        htmltools::div(
          class = "bg-white rounded-1 p-2 text-center border",
          htmltools::div(class = "small text-muted fw-semibold", "4HR AVG"),
          htmltools::div(class = "fs-4 fw-bold", fmt_val(val_4hr))
        )
      ),
      htmltools::div(
        class = "col-6",
        htmltools::div(
          class = "bg-white rounded-1 p-2 text-center border",
          htmltools::div(class = "small text-muted fw-semibold", "8HR AVG"),
          htmltools::div(class = "fs-4 fw-bold", fmt_val(val_8hr))
        )
      )
    )
  )
}


#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#

#' Download Link Styled for the Offcanvas Drawer
aq_download_item <- function(output_id, label) {
  shiny::downloadLink(
    outputId = output_id,
    class    = "aq-dl-item",
    label    = htmltools::tagList(
      bsicons::bs_icon("download", size = "1rem"),
      htmltools::span(label)
    )
  )
}

#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
