ui <- bslib::page_navbar(
  id       = "main_nav",
  title    = "Helena Air Quality Monitor",
  theme    = bslib::bs_theme(version = 5),
  fillable = FALSE,
  
  # Shared structural CSS across tabs
  header = htmltools::tags$head(
    htmltools::tags$style(htmltools::HTML("
      .aq-section-bar      { background: #f2f2f2; border-radius: 4px; overflow: hidden; }
      .aq-drawer-btn       { background: #144d8c; color: #fff; border-radius: 0; font-size: 0.8rem;
                             font-weight: 600; letter-spacing: 0.03em; padding: 0.65rem 1rem; }
      .aq-drawer-btn:hover { background: #0f3c6e; color: #fff; }
      .aq-section-title    { letter-spacing: 0.08em; padding-right: 140px; }
      .aq-dl-btn           { background: #144d8c; color: #fff; border: none; font-size: 0.8rem;
                             font-weight: 600; letter-spacing: 0.03em; }
      .aq-dl-btn:hover     { background: #0f3c6e; color: #fff; }
    "))
  ),
  
  # ============================================================================
  # TAB 1: AIR QUALITY MONITOR (HOURLY + DAILY MIRRORED SECTIONS)
  # ============================================================================
  bslib::nav_panel(
    title = "Air Quality Monitor",
    value = "aq_monitor",
    
    htmltools::div(
      class = "container-fluid px-3 pb-4",
      
      # Top status bar: TODAY: NOV 27 | LAST RECORDED: 9 AM
      htmltools::div(
        class = "text-center py-3 fs-5 fw-semibold text-uppercase",
        shiny::uiOutput("top_status_bar", inline = TRUE)
      ),
      
# ------------------------------------------------------------------------
# SECTION 1: HOURLY
# ------------------------------------------------------------------------
      aq_section_shell(
        id               = "hourly",
        section_title    = "HOURLY",
        drawer_btn_label = "CHANGE DATE RANGE",
        drawer_title     = "HOURLY PM2.5",
        drawer_body      = htmltools::tagList(
          shiny::dateRangeInput(
            "hourly_date_range",
            label = "DATE RANGE",
            start = lubridate::today("America/Denver") - lubridate::days(2),
            end   = lubridate::today("America/Denver")
          ),
          htmltools::hr(),
          bslib::input_switch(
            "hourly_include_qa",
            label = "Include QA/QC in CSV download",
            value = FALSE
          )
        ),
        left_panel = reactable::reactableOutput("hourly_table"),
        kpi_row    = bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::uiOutput("kpi_latest_pm25"),
          shiny::uiOutput("kpi_rolling_8hr")
        ),
        chart_ui   = plotly::plotlyOutput("hourly_pm25_plot", height = "340px"),
        action_row = shiny::downloadButton(
          "download_hourly_csv",
          label = "HOURLY DATA .CSV",
          class = "aq-dl-btn"
        )
      ),
      
# ------------------------------------------------------------------------
# SECTION 2: DAILY
# ------------------------------------------------------------------------
      aq_section_shell(
        id               = "daily",
        section_title    = "DAILY",
        drawer_btn_label = "BUILD MONTHLY DEQ REPORT(S)",
        drawer_title     = "REGULATORY SEASON",
        drawer_body      = htmltools::tagList(
          shiny::selectInput(
            "daily_season",
            label   = "REGULATORY SEASON:",
            choices = c("2026 - 2027", "2025 - 2026")
          ),
          htmltools::hr(),
          bslib::input_switch(
            "daily_all_months",
            label = "ALL MONTHS",
            value = TRUE
          ),
          shiny::checkboxGroupInput(
            "daily_months",
            label    = NULL,
            choices  = c(
              "October"  = "10",
              "November" = "11",
              "December" = "12",
              "January"  = "1",
              "February" = "2"
            ),
            selected = c("10", "11", "12", "1", "2")
          ),
          htmltools::hr(),
          bslib::input_switch(
            "daily_include_qa",
            label = "Include QA/QC in CSV download",
            value = FALSE
          ),
          htmltools::p(
            class = "small text-muted mt-2 mb-0",
            "Daily weather summaries automatically included in downloads."
          )
        ),
        left_panel = reactable::reactableOutput("daily_table"),
        kpi_row    = bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::uiOutput("kpi_daily_9am"),
          shiny::uiOutput("kpi_daily_4pm")
        ),
        chart_ui   = plotly::plotlyOutput("daily_24hr_plot", height = "340px"),
        action_row = htmltools::tagList(
          shiny::downloadButton("download_daily_csv",   "RAW DATA .CSV",     class = "aq-dl-btn"),
          shiny::downloadButton("download_deq_reports", "MONTHLY REPORT(S)", class = "aq-dl-btn")
        )
      )
    )
  ),
  
  # ============================================================================
  # TAB 2: MONTANA DEQ TODAY'S AIR (LAZY-LOADED IFRAME)
  # ============================================================================
  bslib::nav_panel(
    title = "DEQ Today's Air",
    value = "deq_dash",
    shiny::uiOutput("deq_iframe")
  ),
  
  # ============================================================================
  # RIGHT-ALIGNED NAVBAR REFRESH BUTTON
  # ============================================================================
  bslib::nav_spacer(),
  bslib::nav_item(
    shiny::actionButton(
      "refresh_btn",
      label = "Refresh Data",
      icon  = bsicons::bs_icon("arrow-clockwise"),
      class = "btn-sm btn-outline-secondary"
    )
  )

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
# CLOSE UI 
)
#------------------------------------------------------------------------------#