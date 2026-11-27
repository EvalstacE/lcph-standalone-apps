server <- function(input, output, session) {
  
  aq_daily   <- reactiveVal(get_aq_rds("daily"))
  aq_hourly  <- reactiveVal(get_aq_rds("hourly"))
  aq_live    <- reactiveVal(get_aq_live())
  fetched_ts <- reactiveVal(aq_cache$fetched_at$daily)
  
#----------------------------------------------------------------------------#
# Refresh Button
#----------------------------------------------------------------------------#
  observeEvent(input$refresh_btn, {
    fresh_daily  <- get_aq_rds("daily",  force_refresh = TRUE)
    fresh_hourly <- get_aq_rds("hourly", force_refresh = TRUE)
    fresh_live   <- get_aq_live(force_refresh = TRUE)
    
    if (!is.null(fresh_daily)) {
      aq_daily(fresh_daily)
      fetched_ts(aq_cache$fetched_at$daily)
      updateDateRangeInput(
        session, "date_range",
        min = min(fresh_daily$date_clean, na.rm = TRUE),
        max = max(fresh_daily$date_clean, na.rm = TRUE)
      )
    }
    if (!is.null(fresh_hourly)) aq_hourly(fresh_hourly)
    if (!is.null(fresh_live))   aq_live(fresh_live)
    
    if (!is.null(fresh_daily) || !is.null(fresh_hourly) || !is.null(fresh_live)) {
      showNotification("Air quality data refreshed.", type = "message", duration = 3)
    } else {
      showNotification(
        "Uh-oh. Could not reach the source. Showing last cached data.",
        type = "warning"
      )
    }
  })

  
  
  observeEvent(input$open_filters, {
    toggle_offcanvas("aq_filters")
  })
  
  
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#  
#
# SIDEBAR ACTIONS (DATE FILTER, FIELD SELECTION, REFRESH)
# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#  
#--- Quick links for column picker ------------------------------------------#

  observeEvent(input$daily_cols_default, {
    updateCheckboxGroupInput(session, "daily_cols", selected = DAILY_COL_DEFAULT)
    update_switch("show_weather", value = TRUE, session = session)
    update_switch("show_QA",      value = FALSE, session = session)
  })
  
  observeEvent(input$daily_cols_all, {
    updateCheckboxGroupInput(session, "daily_cols", selected = unname(DAILY_COL_CHOICES))
    update_switch("show_weather", value = TRUE, session = session)
    update_switch("show_QA",      value = TRUE, session = session)
  })

#----------------------------------------------------------------------------#  
#--- Column Selection (table displays and downloads) ------------------------#

active_daily_cols <- reactive({
    sel <- input$daily_cols %||% character(0)
    if (isTRUE(input$show_QA))      sel <- c(sel, QA_COLS)
    if (isTRUE(input$show_weather)) sel <- c(sel, WX_COLS)
    unique(sel)
})
  
#----------------------------------------------------------------------------# 
#--- Date Range Filter ------------------------------------------------------#

filter_date_window <- function(df, date_col) {
  dr <- input$date_range
  if (!is.null(dr) && length(dr) == 2L && !anyNA(dr)) {
    df <- df %>%
      filter(.data[[date_col]] >= dr[1], .data[[date_col]] <= dr[2])
  }
  df
}



#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#  
#
# DATA FRANE WRANGLES + RESPONSES 
# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#
# Splice live readings (yesterday onward) to the GitHub hourly archive
#----------------------------------------------------------------------------#
#----------------------------------------------------------------------------#
#--- backfills 12-month GitHub .rds archive + 
#--- fill/append last 48 hrs from live DEQ
#----------------------------------------------------------------------------#

aq_hourly_combined <- reactive({
    arch <- aq_hourly()
    live <- aq_live()
    
    if (is.null(live) || nrow(live) == 0L) return(arch)
    if (is.null(arch) || nrow(arch) == 0L) return(live)
    
    # Starts yesterday so day-1 lag() inside aq_get_deq_pm25() had a valid neighbor
    live_cutoff <- today(tzone = "America/Denver") - days(1)
    live_slice  <- live %>% filter(day_mt >= live_cutoff)
    
    bind_rows(
      live_slice %>% mutate(.src = 1L),
      arch       %>% mutate(.src = 2L)
    ) %>%
      arrange(date_mt, is.na(raw_clean), .src) %>%
      distinct(date_mt, .keep_all = TRUE) %>%
      select(-.src) %>%
      arrange(date_mt)
})
  

#----------------------------------------------------------------------------#
# Filtered Daily Summary DF
#----------------------------------------------------------------------------#
filt_aq_daily <- reactive({
    df <- aq_daily()
    req(df, nrow(df) > 0L)

    df <- df %>%
      filter_date_window("date_clean")

    df %>% arrange(desc(date_clean))
})
  
#----------------------------------------------------------------------------#
# Filtered Hourly DF (for CSV export & optional hourly views)
#----------------------------------------------------------------------------#

filt_aq_hourly <- reactive({
    df <- aq_hourly_combined()
    req(df, nrow(df) > 0L)
    
    now_mt <- with_tz(Sys.time(), "America/Denver")
    
    df %>%
      filter(date_end_mt <= now_mt) %>%
      filter_date_window("day_mt") %>%
      arrange(desc(date_mt))
})
  
#----------------------------------------------------------------------------#
# Last Hour Recorded DF Row
#----------------------------------------------------------------------------#
  aq_last_hour <- reactive({
    df <- aq_hourly_combined()
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    
    val_col  <- if ("raw_clean" %in% names(df)) "raw_clean" else "pm25"
    valid_df <- df %>% filter(!is.na(.data[[val_col]]))
    if (nrow(valid_df) == 0L) return(NULL)
    
    valid_df %>%
      slice_max(date_mt, n = 1, with_ties = FALSE)
  })
  
#----------------------------------------------------------------------------#
# Rolling 8-hr Average (requires >= 6 of 8 valid hrs)
#----------------------------------------------------------------------------#
  rolling_8hr <- reactive({
    df       <- aq_hourly_combined()
    last_row <- aq_last_hour()
    if (is.null(df) || is.null(last_row)) return(NULL)
    
    val_col   <- if ("raw_clean" %in% names(df)) "raw_clean" else "pm25"
    latest_ts <- last_row$date_mt[1]
    win       <- df %>% filter(date_mt >= (latest_ts - dhours(7)), date_mt <= latest_ts)
    n_hrs     <- sum(!is.na(win[[val_col]]))
    
    list(
      avg    = if (n_hrs >= 6L) mean(win[[val_col]], na.rm = TRUE) else NA_real_,
      n_hrs  = n_hrs,
      end_t  = last_row$hr_txt[1],
      r_date = last_row$date_txt[1]
    )
  })
  
  #----------------------------------------------------------------------------#
  # Value Boxes & Metadata Text (Dynamic 2024 EPA AQI Colors)
  #----------------------------------------------------------------------------#

  

  output$vb_last_pm25_box <- renderUI({
    df <- aq_last_hour()
    val <- if (is.null(df) || nrow(df) == 0L) {
      NA_real_
    } else if ("raw_clean" %in% names(df)) {
      df$raw_clean[1]
    } else {
      df$pm25[1]
    }
    
    sub <- if (is.null(df) || nrow(df) == 0L) {
      "Hourly data unavailable"
    } else {
      sprintf("%s | %s", df$date_txt[1], df$hr_txt[1])
    }
    
    make_pm25_value_box(
      title      = "Last Recorded PM2.5",
      val        = val,
      subtitle   = sub,
      icon_name  = "wind",
      icon_title = "Last recorded hourly PM2.5"
    )
})
  
  
  
output$vb_roll8_box <- renderUI({
    r <- rolling_8hr()
    
    val <- if (is.null(r) || is.na(r$avg) || r$n_hrs < 6L) NA_real_ else r$avg
    
    sub <- if (is.null(r)) {
      "Hourly data unavailable"
    } else if (r$n_hrs < 6L) {
      sprintf("Insufficient hrs (%d/8) as of %s | %s", r$n_hrs, r$r_date, r$end_t)
    } else if (r$n_hrs < 8L) {
      sprintf("As of %s | %s (%d/8 hrs)", r$r_date, r$end_t, r$n_hrs)
    } else {
      sprintf("As of %s | %s", r$r_date, r$end_t)
    }
    
    make_pm25_value_box(
      title      = "Rolling 8-Hr Avg",
      val        = val,
      subtitle   = sub,
      icon_name  = "clock-history",
      icon_title = "Latest rolling 8-hour PM2.5 average",
      box_style  = "pill"
    )
})
  
#----------------------------------------------------------------------------#
# TABLES
#----------------------------------------------------------------------------#
#--- Live hourly PM2.5 (last 48 hours ending at latest valid reading) -------#

output$aq_live_table <- renderReactable({
    hourly_df <- filt_aq_hourly()
    is_today  <- hourly_df$date_clean == today(tzone = "America/Denver")
    
    hourly_display <- hourly_df %>%
      select(any_of(c("date_txt", "hr_txt", "raw_clean", "parameter", "qa_reason")))
    
    build_aq_reactable(
      df                = hourly_display,
      show_qa           = isTRUE(input$show_QA),
      qa_cols           = "qa_reason",
      sticky_cols       = c("date_txt", "hr_txt"),
      highlight_rows    = is_today,
      default_page_size = 24,
      page_size_options = c(24, 48, 72, 168),
      searchable        = FALSE
    )
})



output$hourly_pm25_plot <- renderPlotly({
  df <- aq_live() 
  req(df, nrow(df) > 0L)
  
  build_hourly_plotly(df)
})

  
#----------------------------------------------------------------------------#
#--- Daily summaries for DEQ reports ----------------------------------------#

output$aq_table <- renderReactable({
    display_df <- filt_aq_daily() %>%
      select(any_of(c("date_clean", unname(DAILY_COL_CHOICES), QA_COLS, "qa_note_display", WX_COLS)))
    
    build_aq_reactable(
      df               = display_df,
      visible_cols     = input$daily_cols %||% character(0),
      show_weather     = isTRUE(input$show_weather),
      show_qa          = isTRUE(input$show_QA),
      sticky_cols      = "date_clean",
      detail_col       = "qa_note_display",
      vertical_headers = FALSE
    )
})
  
#----------------------------------------------------------------------------#  
#----------------------------------------------------------------------------#
# Montana DEQ Today's Air: embed iframe
#----------------------------------------------------------------------------#

deq_loaded <- reactiveVal(FALSE)

  
observeEvent(input$main_nav, {
  if (identical(input$main_nav, "deq_dash")) {
    deq_loaded(TRUE)
  }
})
  

output$deq_iframe <- renderUI({
    req(deq_loaded())
    tags$iframe(
      src             = DEQ_DASH_URL,
      title           = "Montana DEQ Today's Air Dashboard",
      style           = "width: 100%; height: 100%; min-height: 78vh; border: 0; display: block;",
      allow           = "geolocation; fullscreen",
      allowfullscreen = NA
    )
})
 

#----------------------------------------------------------------------------# 
#----------------------------------------------------------------------------#
# CSV Exports
#----------------------------------------------------------------------------#

output$download_daily <- downloadHandler(
  filename = function() {
    sprintf("helena_pm25_daily_%s.csv", format(today(tzone = "America/Denver"), "%Y-%m-%d"))
  },
  content = function(file) {
    out <- filt_aq_daily()
    
    if (isTRUE(input$apply_filters)) {
      sel <- active_daily_cols()
      if (isTRUE(input$show_QA)) {
        sel <- unique(c(sel, "qa_note_display"))
      }
      out <- out %>% select(any_of(c("date_clean", sel)))
    }
    
    write.csv(out, file, row.names = FALSE, na = "")
  }
)

#----------------------------------------------------------------------------#  
#----------------------------------------------------------------------------#

output$download_hourly <- downloadHandler(
    filename = function() {
      sprintf("helena_pm25_hourly_%s.csv", format(today(tzone = "America/Denver"), "%Y-%m-%d"))
    },
    content = function(file) {
      out <- filt_aq_hourly()
      write.csv(out, file, row.names = FALSE, na = "")
    }
  )
}

#----------------------------------------------------------------------------#