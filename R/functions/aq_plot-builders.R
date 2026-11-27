#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# HOURLY LINE PLOTLY
#
#------------------------------------------------------------------------------#
#'
#' @param df Hourly tibble from `EpivalE::aq_get_deq_pm25()` (e.g., `aq_live()`
#'   or `aq_combined()` filtered to the selected date range).
#' @param y_max Optional fixed upper y-axis limit (e.g., `225.5`). Defaults to
#'   `NULL`, which scales dynamically to the next EPA band above the data peak.
#' @param show_rangeslider Logical; display Plotly's bottom range slider?
#' @param title,subtitle Optional chart title and muted subtitle.
#' @param theme An `"epi_plot_theme"` object from [EpivalE::epi_plot_theme()].
#' @return A `plotly` htmlwidget.




build_hourly_plotly <- function(
    df,
    y_max            = NULL,
    show_rangeslider = TRUE,
    title            = NULL,
    subtitle         = NULL,
    theme            = EpivalE::epi_plot_theme()
) {
  stopifnot(is.data.frame(df), inherits(theme, "epi_plot_theme"))

#------------------------------------------------------------------------------#
# Pull colors from local PM25_CAT_PALETTE (defined in R/table_helpers.R)
  pal_keys <- c("Good", "Moderate", "USG", "Unhealthy", "Very Unhealthy", "Hazardous")
  pal_cols <- pm25_cat_colors(pal_keys)
  bg_map   <- stats::setNames(pal_cols$bg, pal_keys)
  fg_map   <- stats::setNames(pal_cols$fg, pal_keys)
  
  hover_titles <- c(
    "Good"           = "Good",
    "Moderate"       = "Moderate",
    "USG"            = "Unhealthy for Sensitive Groups",
    "Unhealthy"      = "Unhealthy",
    "Very Unhealthy" = "Very Unhealthy",
    "Hazardous"      = "Hazardous"
  )

#------------------------------------------------------------------------------#
# Ensure required columns exist and align to 1-decimal EPA truncation
  
plot_data <- df %>%
    dplyr::arrange(.data$date_end_mt) %>%
    dplyr::mutate(
      pm25_1dp = dplyr::if_else(
        is.na(.data$raw_clean),
        NA_real_,
        floor((.data$raw_clean + 1e-9) * 10) / 10
      ),
      cat_key = if ("pm25_cat" %in% names(.)) {
        dplyr::if_else(
          as.character(.data$pm25_cat) == "Unhealthy for Sensitive Groups",
          "USG",
          as.character(.data$pm25_cat)
        )
      } else {
        as.character(EpivalE::aq_pm25_category(.data$pm25_1dp, short_usg = TRUE))
      },

# stops plotly.js from shifting MT times to UTC

      x_mt           = format(.data$date_end_mt, "%Y-%m-%d %H:%M:%S"),
      datetime_label = paste0(.data$date_txt, " | <b>", .data$hr_txt, "</b>"),
      qa_line        = if (all(c("qa_flag", "qa_reason") %in% names(.))) {
        dplyr::if_else(
          dplyr::coalesce(.data$qa_flag, FALSE),
          paste0("<br><b>QA/QC:</b> ", dplyr::coalesce(.data$qa_reason, "Flagged")),
          ""
        )
      } else {
        ""
      },
      aqi_line       = if ("aqi_value" %in% names(.)) {
        dplyr::if_else(
          !is.na(.data$aqi_value),
          paste0("<br><b>DEQ AQI:</b> ", .data$aqi_value),
          ""
        )
      } else {
        ""
      }
    )
  
#------------------------------------------------------------------------------#
# Dynamic y-axis ceiling 
  peak <- suppressWarnings(max(plot_data$pm25_1dp, na.rm = TRUE))
  if (!is.finite(peak)) peak <- 0
  
  y_top <- if (!is.null(y_max)) {
    y_max
  } else {
    dplyr::case_when(
      peak <= 30  ~ 40,
      peak <= 50  ~ 60,
      peak <= 115 ~ 130,
      peak <= 215 ~ 230,
      TRUE        ~ ceiling(peak / 25) * 25 + 25
    )
  }


#------------------------------------------------------------------------------#  
# EPA PM2.5 background bands

  band_defs <- tibble::tribble(
    ~key,             ~y0,    ~y1,
    "Good",             0.0,    9.05,
    "Moderate",         9.05,  35.45,
    "USG",             35.45,  55.45,
    "Unhealthy",       55.45, 125.45,
    "Very Unhealthy", 125.45, 225.45,
    "Hazardous",      225.45, max(500, y_top)
  ) %>%
    dplyr::filter(.data$y0 < y_top) %>%
    dplyr::mutate(y1 = pmin(.data$y1, y_top))
  
  shapes <- lapply(seq_len(nrow(band_defs)), function(i) {
    list(
      type      = "rect",
      fillcolor = bg_map[[band_defs$key[i]]],
      line      = list(width = 0),
      opacity   = 0.55,
      layer     = "below",
      x0        = 0,
      x1        = 1,
      xref      = "paper",
      y0        = band_defs$y0[i],
      y1        = band_defs$y1[i],
      yref      = "y"
    )
  })
  
  
#------------------------------------------------------------------------------#
# Breakpoint ticks + inside-left threshold labels
  
  break_defs <- tibble::tribble(
    ~val,   ~tick_lbl,          ~txt,    ~key,     ~no_lbl,
    9.1,  "Moderate",         "9.1",   "Moderate",  "-",
    35.5,  "Unhealthy-Sens.",  "35.5",  "USG",      "-",
    55.5,  "Unhealthy",        "55.5",  "Unhealthy",  "-",
    125.5,  "Very Unhealthy",   "125.5", "Very Unhealthy",  "-",
    225.5,  "Hazardous",        "225.5", "Hazardous",  "-"
  ) %>%
    dplyr::filter(.data$val < y_top)
  
  annotations <- lapply(seq_len(nrow(break_defs)), function(i) {
    list(
      x         = 0.005,
      xref      = "paper",
      y         = break_defs$val[i],
      yref      = "y",
      text      = break_defs$txt[i],
      showarrow = FALSE,
      xanchor   = "left",
      yanchor   = "bottom",
      font      = list(size = theme$base_size - 2, color = fg_map[[break_defs$key[i]]])
    )
    
})


#------------------------------------------------------------------------------# 
#------------------------------------------------------------------------------#   
# Dynamic line width based on selected time span length
span_days <- if (nrow(plot_data) > 1L) {
  as.numeric(difftime(
    max(plot_data$date_end_mt, na.rm = TRUE),
    min(plot_data$date_end_mt, na.rm = TRUE),
    units = "days"
  ))
} else {
  0
}
if (!is.finite(span_days)) span_days <- 0

line_w <- dplyr::case_when(
  span_days <= 3  ~ 2.5,
  span_days <= 7  ~ 2.0,
  span_days <= 14 ~ 1.6,
  span_days <= 31 ~ 1.25,
  span_days <= 90 ~ 1.0,
  TRUE            ~ 0.75
) 

#------------------------------------------------------------------------------# 
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#  
# Base line trace
# 

p <- plotly::plot_ly() %>%
  plotly::add_trace(
    data        = plot_data,
    x           = ~x_mt,
    y           = ~pm25_1dp,
    type        = "scatter",
    mode        = "lines",
    connectgaps = FALSE,
    line        = list(color = "#000000", width = line_w),
    showlegend  = FALSE,
    hoverinfo   = "skip"
  )

#------------------------------------------------------------------------------#    
# Invisible hover targets (no visible markers + EPA-colored tooltips)

for (cat_k in pal_keys) {
  sub_df <- plot_data %>%
    dplyr::filter(!is.na(.data$pm25_1dp), .data$cat_key == cat_k)
  
  if (nrow(sub_df) == 0L) next
  
  p <- p %>%
    plotly::add_trace(
      x = sub_df$x_mt,
      y = sub_df$pm25_1dp,
      type = "scatter",
      mode = "markers",
      marker = list(
        size    = 10,
        color   = bg_map[[cat_k]],
        opacity = 0
      ),
      text = paste0(
        "<b>", hover_titles[[cat_k]], "</b><br>",
        sub_df$datetime_label, "<br>",
        "PM2.5: <b>", sprintf("%.1f", sub_df$pm25_1dp), "</b>",
        sub_df$aqi_line,
        sub_df$qa_line
      ),
      hoverinfo = "text",
      hoverlabel = list(
        bgcolor     = bg_map[[cat_k]],
        bordercolor = theme$text_color,
        font        = list(
          family = theme$font_family,
          size   = theme$base_size - 1,
          color  = fg_map[[cat_k]]
        )
      ),
      showlegend = FALSE
    )
}

#------------------------------------------------------------------------------#    
# Apply shared EpivalE theme

p %>%
    EpivalE::epi_apply_plotly_theme(
      theme            = theme,
      title            = title,
      subtitle         = subtitle,
      x_title          = "",
      y_title          = "",
      x_type           = "date",
      y_zero           = FALSE,
      y_range          = c(0, y_top),
      show_rangeslider = show_rangeslider,
      show_legend      = FALSE,
      margin           = list(l = 125)
    ) %>%
    plotly::layout(
      xaxis = list(tickformat = "%b %d\n%I %p"),
      yaxis = list(
        tickvals = break_defs$val,
        ticktext = break_defs$no_lbl,
        showgrid = FALSE
      ),
      annotations = annotations,
      shapes      = shapes
    )
}


#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# DAILY AVERAGE BAR PLOTLY 
#
#------------------------------------------------------------------------------#


build_daily_bar_plotly <- function(df, subtitle_txt = NULL, theme = EpivalE::epi_plot_theme()) {
  bar_theme <- theme
  bar_theme$palette <- "#1f2933"
  
  hover_txt <- paste0(
    "<b>", df$date_txt, "</b><br>",
    "AVG PM2.5: <b>", sprintf("%.1f", df$avg_24hr), " \u00b5g/m\u00b3</b>"
  )
  
  EpivalE::epi_plot_series(
    data         = df,
    x            = "date_clean",
    y            = "avg_24hr",
    trace        = "bar",
    ref_y        = 35.0,
    ref_label    = "EPA Level (35.0 \u00b5g/m\u00b3)",
    ref_color    = "#c44536",
    value_format = "rate",
    digits       = 1,
    unit         = "\u00b5g/m\u00b3",
    title        = "24-HR PM2.5 AVERAGES",
    subtitle     = subtitle_txt,
    x_title      = "",
    y_title      = "",
    theme        = bar_theme
  ) %>%

plotly::style(
      hovertemplate = "<b>%{x|%b %d}</b><br>AVG PM2.5<br> <b>%{y:.1f} \u00b5g/m\u00b3</b><extra></extra>",
      traces        = 1
) %>%
    
plotly::style(textposition = "none") 
  
}
