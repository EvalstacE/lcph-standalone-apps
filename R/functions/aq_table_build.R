qa_status_badge <- function(value) {
  badge_style <- switch(
    value,
    "Substituted" = "background:#e8eef7; color:#395D9C;",
    "Flagged"     = "background:#fdecea; color:#b42318;",
    "Partial"     = "background:#fef4e5; color:#9a5b13;",
    "background:#e6f6f4; color:#1c6b66;"
  )
  htmltools::span(
    value,
    style = paste0(
      badge_style,
      "padding: 1px 7px; border-radius: 999px; font-size: 0.72rem; font-weight: 600;"
    )
  )
}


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


build_aq_reactable <- function(
    df,
    visible_cols      = NULL,
    show_weather      = FALSE,
    show_qa           = FALSE,
    sticky_cols       = character(0),
    detail_col        = NULL,
    highlight_rows    = NULL,
    wx_cols           = WX_COLS,
    qa_cols           = QA_COLS,
    vertical_headers  = FALSE,
    default_page_size = 30,
    page_size_options = c(30, 60, 90, 120),
    searchable        = FALSE
) {
  vis <- if (is.null(visible_cols)) {
    setdiff(names(df), c(wx_cols, qa_cols, detail_col))
  } else {
    visible_cols
  }
  
  vis <- if (isTRUE(show_weather)) unique(c(vis, wx_cols)) else setdiff(vis, wx_cols)
  vis <- if (isTRUE(show_qa))      unique(c(vis, qa_cols)) else setdiff(vis, qa_cols)
  vis <- unique(c(sticky_cols, vis))
  
  is_vis   <- function(col) col %in% vis
  stick_to <- function(col) if (col %in% sticky_cols) "left" else NULL
  
  num_min <- if (isTRUE(vertical_headers)) 46 else 60
  rot_cls <- if (isTRUE(vertical_headers)) "rot-col" else NULL
  
  num_fmt  <- colFormat(digits = 1)
  int_fmt  <- colFormat(digits = 0)
  prec_fmt <- colFormat(digits = 2)
  
  sticky_border <- list(borderRight = "1px solid #d9d8d2")
  
  all_col_defs <- list(
    #--- Daily & Shared Date Fields -------------------------------------------#
    date_clean = colDef(
      name        = "Date",
      align       = "left",
      width       = 64,
      sticky      = stick_to("date_clean"),
      show        = is_vis("date_clean"),
      style       = if ("date_clean" %in% sticky_cols) sticky_border else NULL,
      headerStyle = if ("date_clean" %in% sticky_cols) sticky_border else NULL,
      cell        = function(value) if (is.na(value)) "—" else format(value, "%m/%d")
    ),
    avg_9AM4hr          = colDef(name = "9AM 4hr",    minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("avg_9AM4hr")),
    avg_9AM8hr          = colDef(name = "9AM 8hr",    minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("avg_9AM8hr")),
    avg_4PM4hr          = colDef(name = "4PM 4hr",    minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("avg_4PM4hr")),
    avg_4PM8hr          = colDef(name = "4PM 8hr",    minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("avg_4PM8hr")),
    avg_24hr            = colDef(name = "24hr",   minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("avg_24hr"), style = list(fontWeight = "600")),
    pm25_cat_24hr       = colDef(name = "24hr AQI Cat", align = "center", minWidth = 90, show = is_vis("pm25_cat_24hr"), cell = pm25_cat_badge),
    pm25_cat            = colDef(name = "AQI Cat",      align = "center", minWidth = 86, show = is_vis("pm25_cat"),      cell = pm25_cat_badge),
    max_24hr            = colDef(name = "24hr Max",   minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("max_24hr")),
    n_valid             = colDef(name = "Hrs",        minWidth = 46,      headerClass = rot_cls, format = int_fmt, show = is_vis("n_valid")),
    qa_status           = colDef(name = "QA",         align = "center", minWidth = 84, maxWidth = 102, show = is_vis("qa_status"), cell = qa_status_badge),
    qa_note_display     = colDef(name = "QA / Notes", align = "left",   minWidth = 180, show = is_vis("qa_note_display")),
    instrument_hrs_REG  = colDef(name = "REG Hrs",    minWidth = num_min, headerClass = rot_cls, format = int_fmt, show = is_vis("instrument_hrs_REG")),
    instrument_hrs_REG2 = colDef(name = "REG2 Hrs",   minWidth = num_min, headerClass = rot_cls, format = int_fmt, show = is_vis("instrument_hrs_REG2")),
    
    #--- Hourly Fields --------------------------------------------------------#
    date_txt  = colDef(name = "Date",      align = "left",   width = 68, sticky = stick_to("date_txt"), show = is_vis("date_txt")),
    hr_txt    = colDef(name = "Hr End",    align = "left",   width = 66, sticky = stick_to("hr_txt"),   show = is_vis("hr_txt"),
                       style = if ("hr_txt" %in% sticky_cols) sticky_border else NULL),
    raw_clean = colDef(name = "PM2.5",     minWidth = num_min, headerClass = rot_cls, format = num_fmt, show = is_vis("raw_clean")),
    pm25      = colDef(name = "PM2.5 Int", minWidth = num_min, headerClass = rot_cls, format = int_fmt, show = is_vis("pm25")),
    parameter = colDef(name = "Channel",   align = "center", minWidth = 78, maxWidth = 92, show = is_vis("parameter")),
    qa_reason = colDef(name = "QA Note",   align = "left",   minWidth = 140, show = is_vis("qa_reason")),
    
    #--- Weather Bundle (Open-Meteo) ------------------------------------------#
    wx_temp_max = colDef(name = "High °F",   minWidth = num_min, headerClass = rot_cls, format = num_fmt,  show = is_vis("wx_temp_max")),
    wx_temp_min = colDef(name = "Low °F",    minWidth = num_min, headerClass = rot_cls, format = num_fmt,  show = is_vis("wx_temp_min")),
    wx_rh_mean  = colDef(name = "RH% Avg",      minWidth = num_min, headerClass = rot_cls, format = int_fmt,  show = is_vis("wx_rh_mean")),
    wx_wind_max = colDef(name = "Wind (mph) Max",  minWidth = num_min, headerClass = rot_cls, format = num_fmt,  show = is_vis("wx_wind_max")),
    wx_wind_avg = colDef(name = "Wind (mph) Avg",  minWidth = num_min, headerClass = rot_cls, format = num_fmt,  show = is_vis("wx_wind_avg")),
    wx_snowfall = colDef(name = "Snow (in)",   minWidth = num_min, headerClass = rot_cls, format = prec_fmt, show = is_vis("wx_snowfall")),
    wx_precip   = colDef(name = "Precip (in)", minWidth = num_min, headerClass = rot_cls, format = prec_fmt, show = is_vis("wx_precip"))
  )
  
  active_defs <- all_col_defs[names(all_col_defs) %in% names(df)]
  
  # Explicit column groups keep sticky `Date` separate so PM2.5 + Weather scroll cleanly
  present_sticky <- intersect(sticky_cols, names(df))
  present_wx     <- intersect(names(df), intersect(wx_cols, vis))
  present_main   <- setdiff(intersect(names(df), vis), c(present_sticky, wx_cols))
  
  # Apply vertical divider to the leftmost visible weather column (sub-header + data cells)
  if (isTRUE(show_weather) && length(present_wx) > 0L) {
    first_wx <- present_wx[1]
    if (first_wx %in% names(active_defs)) {
      active_defs[[first_wx]]$className       <- trimws(paste(active_defs[[first_wx]]$className, "wx-divider"))
      active_defs[[first_wx]]$headerClassName <- trimws(paste(active_defs[[first_wx]]$headerClassName, "wx-divider"))
    }
  }
  
  col_groups <- if (isTRUE(show_weather) && length(present_wx) > 0L) {
    Filter(
      Negate(is.null),
      list(
        if (length(present_sticky) > 0L) {
          colGroup(name = "", columns = present_sticky, sticky = "left")
        },
        if (length(present_main) > 0L) {
          colGroup(
            name        = "PM2.5 (µg/m³) Averages",
            columns     = present_main,
            headerStyle = list(fontSize = "0.75rem", background = "#f7f6f2", borderBottom = "2px solid #5b7c99")
          )
        },
        colGroup(
          name        = "Weather",
          columns     = present_wx,
          headerClass = "wx-divider",
          headerStyle = list(fontSize = "0.75rem", background = "#f1f0ea", borderBottom = "2px solid #395D9C")
        )
      )
    )
  } else {
    NULL
  }
  
  # Expandable QA row details: active ONLY when show_qa = TRUE (na = "" removes stray dashes)
  row_details <- if (isTRUE(show_qa) && !is.null(detail_col) && detail_col %in% names(df)) {
    colDef(
      name   = "",
      na     = "",
      width  = 28,
      align  = "center",
      sticky = if (length(sticky_cols) > 0L) "left" else NULL,
      details = function(index) {
        note <- df[[detail_col]][index]
        if (is.na(note) || !nzchar(note)) return(NULL)
        htmltools::div(
          style = "padding: 8px 10px; background: #f8f9fa; border-left: 4px solid #395D9C; font-size: 0.85rem;",
          htmltools::strong("QA / Completeness Details: "),
          note
        )
      }
    )
  } else {
    NULL
  }
  
  # Frame a contiguous block of rows (e.g., today's hours)
  row_class_fn <- if (!is.null(highlight_rows) && any(highlight_rows, na.rm = TRUE)) {
    idx     <- which(highlight_rows)
    first_i <- min(idx)
    last_i  <- max(idx)
    
    function(index) {
      if (!isTRUE(highlight_rows[index])) return(NULL)
      cls <- "aq-today-row"
      if (index == first_i) cls <- paste(cls, "aq-today-first")
      if (index == last_i)  cls <- paste(cls, "aq-today-last")
      cls
    }
  } else {
    NULL
  }
  
  tbl_class <- if (isTRUE(vertical_headers)) "aq-table aq-rot-headers" else "aq-table"
  
  reactable(
    df,
    class               = tbl_class,
    rowClass            = row_class_fn,
    searchable          = searchable,
    highlight           = TRUE,
    striped             = TRUE,
    compact             = TRUE,
    resizable           = TRUE,
    wrap                = TRUE,
    defaultPageSize     = default_page_size,
    showPageSizeOptions = length(page_size_options) > 0L,
    pageSizeOptions     = page_size_options,
    defaultColDef       = colDef(na = "—", align = "right", minWidth = num_min),
    columns             = active_defs,
    columnGroups        = col_groups,
    details             = row_details,
    theme               = reactableTheme(
      backgroundColor = "#ffffff",
      stripedColor    = "#f9f8f4",
      cellPadding     = "4px 6px",
      style           = list(fontSize = "0.82rem", fontVariantNumeric = "tabular-nums"),
      headerStyle     = list(fontSize = "0.73rem", fontWeight = "600", lineHeight = "1.15")
    )
  )
}