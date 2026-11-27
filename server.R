server <- function(input, output, session) {
  
#----------------------------------------------------------------------------#
# Data Stores (Cached GitHub .rds + Live MT DEQ)
#----------------------------------------------------------------------------#
  aq_daily   <- reactiveVal(get_aq_rds("daily"))
  aq_hourly  <- reactiveVal(get_aq_rds("hourly"))
  aq_live    <- reactiveVal(get_aq_live())
  fetched_ts <- reactiveVal(aq_cache$fetched_at$daily)
  

# Initial season dropdown & hourly date bounds on startup

observe({
    seasons <- get_reg_seasons(aq_daily()$date_clean)
    updateSelectInput(
      session, "daily_season",
      choices  = seasons,
      selected = seasons[1]
    )
}) |> bindEvent(aq_daily(), once = TRUE)
  

observe({
    df <- aq_hourly_combined()
    req(df, nrow(df) > 0L)
    min_d <- min(df$date_clean, na.rm = TRUE)
    max_d <- max(df$date_clean, na.rm = TRUE)
    updateDateRangeInput(
      session, "hourly_date_range",
      min   = min_d,
      max   = max_d,
      start = max(min_d, max_d - lubridate::days(2)),
      end   = max_d
    )
}) |> bindEvent(aq_hourly_combined(), once = TRUE)
  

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
      seasons <- get_reg_seasons(fresh_daily$date_clean)
      cur_sel <- if (input$daily_season %in% seasons) input$daily_season else seasons[1]
      updateSelectInput(session, "daily_season", choices = seasons, selected = cur_sel)
    }
    if (!is.null(fresh_hourly)) aq_hourly(fresh_hourly)
    if (!is.null(fresh_live))   aq_live(fresh_live)
    
    if (!is.null(fresh_hourly) || !is.null(fresh_live)) {
      comb <- aq_hourly_combined()
      if (!is.null(comb) && nrow(comb) > 0L) {
        updateDateRangeInput(
          session, "hourly_date_range",
          min = min(comb$date_clean, na.rm = TRUE),
          max = max(comb$date_clean, na.rm = TRUE)
        )
      }
    }
    
    if (!is.null(fresh_daily) || !is.null(fresh_hourly) || !is.null(fresh_live)) {
      showNotification("Air quality data refreshed.", type = "message", duration = 3)
    } else {
      showNotification(
        "Uh-oh. Could not reach the source. Showing last cached data.",
        type = "warning"
      )
    }
})
 
 
#----------------------------------------------------------------------------#
# Core Spliced Hourly Dataset (Archive + Live DEQ from Yesterday Onward)
#----------------------------------------------------------------------------#

aq_hourly_combined <- reactive({
    arch <- aq_hourly()
    live <- aq_live()
    
    if (is.null(live) || nrow(live) == 0L) return(arch)
    if (is.null(arch) || nrow(arch) == 0L) return(live)
    
# Starts yesterday so day-1 lag() inside aq_get_deq_pm25() had a valid neighbor
    live_cutoff <- lubridate::today(tzone = "America/Denver") - lubridate::days(1)
    live_slice  <- live %>% dplyr::filter(.data$date_clean >= live_cutoff)
    
    dplyr::bind_rows(
      live_slice %>% dplyr::mutate(.src = 1L),
      arch       %>% dplyr::mutate(.src = 2L)
    ) %>%
      dplyr::arrange(.data$date_mt, is.na(.data$raw_clean), .data$.src) %>%
      dplyr::distinct(.data$date_mt, .keep_all = TRUE) %>%
      dplyr::select(-".src") %>%
      dplyr::arrange(.data$date_mt)
})
  

#----------------------------------------------------------------------------#
# Top Status Bar: TODAY: NOV 27 | LAST RECORDED: 9 AM
#----------------------------------------------------------------------------#

aq_last_hour <- reactive({
    df <- aq_hourly_combined()
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    
    val_col  <- if ("raw_clean" %in% names(df)) "raw_clean" else "pm25"
    valid_df <- df %>% dplyr::filter(!is.na(.data[[val_col]]))
    if (nrow(valid_df) == 0L) return(NULL)
    
    valid_df %>%
      dplyr::slice_max(.data$date_mt, n = 1L, with_ties = FALSE)
})
  


output$top_date_bar <- renderUI({
    today_txt <- toupper(format(lubridate::today(tzone = "America/Denver"), "%b %d"))
    last_row  <- aq_last_hour()
    last_txt  <- if (is.null(last_row)) "UNAVAILABLE" else toupper(last_row$hr_txt[1])
    
    htmltools::tagList(
      htmltools::span(class = "mx-1 text-muted fw-normal", "Last Record: "),
      htmltools::span(class = "mx-1 text-muted", today_txt),
      htmltools::span(class = "mx-1 text-muted", "|"),
      htmltools::span(class = "mx-2 fw-bold", last_txt)
    )
})

#==============================================================================#
#==============================================================================#
#==============================================================================#  
#==============================================================================#
#==============================================================================#
#==============================================================================#
#
# SECTION 1
# 
# HOURLY DEQ PM2.5 
# 
#==============================================================================# 
#==============================================================================# 
#==============================================================================#
  
filt_aq_hourly <- reactive({
    df <- aq_hourly_combined()
    req(df, nrow(df) > 0L)
    
    now_mt <- lubridate::with_tz(Sys.time(), "America/Denver")
    df     <- df %>% dplyr::filter(.data$date_end_mt <= now_mt)
    
    dr <- input$hourly_date_range
    if (!is.null(dr) && length(dr) == 2L && !anyNA(dr)) {
      df <- df %>% dplyr::filter(.data$date_clean >= dr[1], .data$date_clean <= dr[2])
    }
    
    df %>% dplyr::arrange(dplyr::desc(.data$date_mt))
})
  

# Rolling 8-hr Average (requires >= 6 of 8 valid hrs)

rolling_8hr <- reactive({
    df       <- aq_hourly_combined()
    last_row <- aq_last_hour()
    if (is.null(df) || is.null(last_row)) return(NULL)
    
    val_col    <- if ("raw_clean" %in% names(df)) "raw_clean" else "pm25"
    latest_ts  <- last_row$date_mt[1]
    latest_end <- last_row$date_end_mt[1]
    win        <- df %>%
      dplyr::filter(
        .data$date_mt >= (latest_ts - lubridate::dhours(7)),
        .data$date_mt <= latest_ts
      )
    n_hrs <- sum(!is.na(win[[val_col]]))
    
    list(
      avg     = if (n_hrs >= 6L) mean(win[[val_col]], na.rm = TRUE) else NA_real_,
      n_hrs   = n_hrs,
      start_t = sub("^0", "", format(latest_end - lubridate::dhours(8), "%I %p")),
      end_t   = last_row$hr_txt[1],
      r_date  = toupper(format(latest_end, "%b %d"))
    )
})
  
#--- Hourly KPI Cards -------------------------------------------------------#

output$kpi_latest_pm25 <- renderUI({
    df <- aq_last_hour()
    if (is.null(df) || nrow(df) == 0L) {
      return(aq_kpi_card("Latest PM2.5 Measurement", "-", "Hourly data unavailable"))
    }
    
    val <- if ("raw_clean" %in% names(df)) df$raw_clean[1] else df$pm25[1]
    cat_key <- if ("pm25_cat_1hr" %in% names(df)) {
      as.character(df$pm25_cat_1hr[1])
    } else {
      as.character(EpivalE::aq_pm25_category(val, short_usg = TRUE))
    }
    col <- pm25_cat_colors(cat_key)
    sub <- sprintf("%s | %s", toupper(format(df$date_end_mt[1], "%b %d")), df$hr_txt[1])
    
    aq_kpi_card(
      label     = "Latest PM2.5 Measurement",
      value_txt = sprintf("%.1f", trunc_1dp(val)),
      sub_txt   = sub,
      bg        = col$bg,
      fg        = col$fg
    )
})
  

output$kpi_rolling_8hr <- renderUI({
    r <- rolling_8hr()
    if (is.null(r)) {
      return(aq_kpi_card("Rolling 8-Hr Average", "-", "Hourly data unavailable"))
    }
    
    val_txt <- if (is.na(r$avg) || r$n_hrs < 6L) "-" else sprintf("%.1f", r$avg)
    sub_txt <- dplyr::case_when(
      r$n_hrs < 6L ~ sprintf("%s | Insufficient hrs (%d/8)", r$r_date, r$n_hrs),
      r$n_hrs < 8L ~ sprintf("%s | %s - %s (%d/8 hrs)", r$r_date, r$start_t, r$end_t, r$n_hrs),
      TRUE         ~ sprintf("%s | %s - %s", r$r_date, r$start_t, r$end_t)
    )
    
    aq_kpi_card(
      label     = "Rolling 8-Hr Average",
      value_txt = val_txt,
      sub_txt   = sub_txt
    )
})
  

#--- Hourly Table, Plot & CSV Download --------------------------------------#

output$hourly_table <- renderReactable({
    df <- filt_aq_hourly()
    req(df, nrow(df) > 0L)
    build_hourly_table(df)
})
  
  
output$hourly_pm25_plot <- renderPlotly({
    df <- filt_aq_hourly()
    req(df, nrow(df) > 0L)
    build_hourly_plotly(
        df, 
        show_rangeslider = FALSE, 
        title = "Hourly PM2.5 (\u00b5g/m\u00b3)"
      )
})
  

output$download_hourly_csv <- downloadHandler(
    filename = function() {
      sprintf(
        "%s_helena_pm25_hourly.csv",
        format(lubridate::today(tzone = "America/Denver"), "%Y-%m-%d")
      )
    },
    content = function(file) {
      out_hourly <- prep_aq_csv(
        df         = filt_aq_hourly(),
        type       = "hourly",
        include_qa = isTRUE(input$hourly_include_qa)
      )
      utils::write.csv(out_hourly, file, row.names = FALSE, na = "")
    }
)
  

#==============================================================================#
#==============================================================================#
#==============================================================================#
#==============================================================================#
#==============================================================================#
#==============================================================================#
#
# SECTION 2
# 
# DAILY AQ SUMMARIES / DEQ REPORTS
# 
#==============================================================================#
#==============================================================================# 
#==============================================================================# 


SEASON_MONTHS <- c("10", "11", "12", "1", "2")


# Sync "ALL MONTHS" switch <-> month checkboxes
observeEvent(input$daily_all_months, {
  if (isTRUE(input$daily_all_months)) {
    updateCheckboxGroupInput(session, "daily_months", selected = SEASON_MONTHS)
  } else if (setequal(input$daily_months %||% character(0), SEASON_MONTHS)) {
    updateCheckboxGroupInput(session, "daily_months", selected = default_reg_month())
  }
}, ignoreInit = TRUE)
  

observeEvent(input$daily_months, {
    all_checked <- setequal(input$daily_months %||% character(0), SEASON_MONTHS)
    if (!identical(isTRUE(input$daily_all_months), all_checked)) {
      bslib::update_switch("daily_all_months", value = all_checked, session = session)
    }
}, ignoreNULL = FALSE, ignoreInit = TRUE)
  


  
filt_aq_daily <- reactive({
    df <- aq_daily()
    req(df, nrow(df) > 0L, input$daily_season)
    
    yrs <- as.integer(strsplit(input$daily_season, "\\s*-\\s*")[[1]])
    season_start <- as.Date(sprintf("%d-10-01", yrs[1]))
    feb_last     <- if (lubridate::leap_year(yrs[2])) "02-29" else "02-28"
    season_end   <- as.Date(sprintf("%d-%s", yrs[2], feb_last))
    
    sel_months <- as.integer(input$daily_months %||% character(0))
    
    df %>%
      dplyr::filter(
        .data$date_clean >= season_start,
        .data$date_clean <= season_end,
        lubridate::month(.data$date_clean) %in% sel_months
      ) %>%
      dplyr::arrange(dplyr::desc(.data$date_clean))
})
  


#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# VALUE BOXES / CARDS 
# 

output$kpi_daily_9am <- renderUI({
    h_df <- aq_hourly_combined()
    aq_window_card(
      heading = "9 AM",
      val_4hr = calc_today_window(h_df, cutoff_hour = 9L, window_hrs = 4L),
      val_8hr = calc_today_window(h_df, cutoff_hour = 9L, window_hrs = 8L)
    )
})
  

output$kpi_daily_4pm <- renderUI({
    h_df <- aq_hourly_combined()
    aq_window_card(
      heading = "4 PM",
      val_4hr = calc_today_window(h_df, cutoff_hour = 16L, window_hrs = 4L),
      val_8hr = calc_today_window(h_df, cutoff_hour = 16L, window_hrs = 8L)
    )
})
  

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# TABLES 
# 
#--- DAILY AQ SUMMARIES 

output$daily_table <- renderReactable({
    df <- filt_aq_daily()
    req(df, nrow(df) > 0L)
    build_daily_table(df)
})
  

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# PLOTS 
#
#---DAILY 24-HR AVGS

output$daily_24hr_plot <- renderPlotly({
    df <- filt_aq_daily() %>% dplyr::filter(!is.na(.data$avg_24hr))
    req(nrow(df) > 0L)
    
    mos <- sort(unique(lubridate::month(df$date_clean)))
    sub_txt <- if (length(mos) == 1L) {
      sprintf("%s | %s", toupper(month.name[mos]), unique(df$year_txt)[1])
    } else {
      sprintf("REGULATORY SEASON | %s", input$daily_season)
    }
    
    build_daily_bar_plotly(df, subtitle_txt = sub_txt)
})
  


#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#
# DOWNLOADS
# 
#--- DAILY CSV ----------------------------------------------------------------#

output$download_daily_csv <- downloadHandler(
    filename = function() {
      sprintf(
        "%s_helena_pm25_daily.csv",
        format(lubridate::today(tzone = "America/Denver"), "%Y-%m-%d")
      )
    },
    content = function(file) {
      out_daily <- prep_aq_csv(
        df         = filt_aq_daily(),
        type       = "daily",
        include_qa = isTRUE(input$daily_include_qa)
      )
      utils::write.csv(out_daily, file, row.names = FALSE, na = "")
    }
  )
  



#--- DEQ Monthly Report -------------------------------------------------------#

output$download_deq_reports <- downloadHandler(
  filename = function() {
    season_tag <- gsub("\\s+", "", input$daily_season %||% "season")
    sprintf(
      "%s_helena_deq_monthly_log_%s.xlsx",
      format(lubridate::today(tzone = "America/Denver"), "%Y-%m-%d"),
      season_tag
    )
  },
  content = function(file) {
    sel_months <- input$daily_months
    if (is.null(sel_months) || length(sel_months) == 0L) {
      sel_months <- SEASON_MONTHS
    }
    
    build_deq_monthly_xlsx(
      df         = filt_aq_daily(),
      file       = file,
      season     = input$daily_season,
      months     = sel_months,
      include_qa = isTRUE(input$daily_include_qa)
    )
  }
)
  

#----------------------------------------------------------------------------#
# Montana DEQ Today's Air: Lazy-Loaded Embed Iframe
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
  

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
# CLOSE SERVER
}
#------------------------------------------------------------------------------#