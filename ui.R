ui <- bslib::page_navbar(
  id           = "main_nav",
  window_title = "LCPH Internal App: AQ Monitor",
  title        = htmltools::div(
    class = "aq-brand-wrap",
    htmltools::tags$img(
      src   = "lcph_logo_lng_blk.png",
      alt   = "Lewis & Clark Public Health",
      class = "aq-brand-logo"
    ),
    htmltools::div(
      class = "aq-brand-titles",
      htmltools::span(class = "aq-brand-kicker", "INTERNAL APPLICATION"),
      htmltools::span(class = "aq-brand-main",   "AIR QUALITY MONITORING")
    )
  ),
  
  theme = 
    bslib::bs_theme(version = 5) |>
    bslib::bs_add_rules(sass::sass_file("www/styles/main.scss")),
  
  fillable = FALSE,
  

# ============================================================================
# TAB 1: AIR QUALITY MONITOR (HOURLY + DAILY MIRRORED SECTIONS)
# ============================================================================
  bslib::nav_panel(
    title = "PM2.5 Stats",
    value = "aq_monitor",
    
    htmltools::div(
      class = "aq-page-wrap",
      
      htmltools::div(
        class = "aq-top-date-bar text-start fs-5 fw-semibold text-uppercase",
        shiny::uiOutput("top_date_bar", inline = TRUE)
      ),
# ------------------------------------------------------------------------
# SECTION 1: HOURLY
# ------------------------------------------------------------------------

  aq_section_shell(
        id               = "hourly",
        section_title    = "HOURLY",
        drawer_btn_label = htmltools::tagList(
          "FILTERS",
          htmltools::span(class = "aq-pill-sep", "|"),
          bsicons::bs_icon("download", size = "0.95rem"),
          "DOWNLOADS"
        ),
        drawer_title     = "HOURLY PM2.5",
        drawer_body      = htmltools::tagList(
          shiny::dateRangeInput(
            "hourly_date_range",
            label = "DATE RANGE",
            start = lubridate::today("America/Denver") - lubridate::days(2),
            end   = lubridate::today("America/Denver")
          )
        ),
        
      download_menu    = htmltools::tagList(
        bslib::input_switch(
          "hourly_include_qa",
          label = "INCLUDE QA/QC INFO",
          value = FALSE
        ),

        aq_download_item("download_hourly_csv", "HOURLY DATA .CSV")
      ),
      
      left_panel       = reactable::reactableOutput("hourly_table"),
      
      kpi_row          = bslib::layout_columns(
        col_widths = c(6, 6),
        gap        = "1.25rem",
        shiny::uiOutput("kpi_latest_pm25"),
        shiny::uiOutput("kpi_rolling_8hr")
      ),
      
      chart_ui = bslib::card(
        full_screen = TRUE,
        height      = "420px",
        plotly::plotlyOutput("hourly_pm25_plot", height = "100%")
      )
        
      
    ),
      
# ------------------------------------------------------------------------
# SECTION 2: DAILY
# ------------------------------------------------------------------------
      aq_section_shell(
        id               = "daily",
        section_title    = "DAILY",
        drawer_btn_label = htmltools::tagList(
          "FILTERS",
          htmltools::span(class = "aq-pill-sep", "|"),
          bsicons::bs_icon("download", size = "0.95rem"),
          "DOWNLOADS"
        ),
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
            value = FALSE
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
            selected = default_reg_month()
          )
        ),
        download_menu    = htmltools::tagList(
          bslib::input_switch(
            "daily_include_qa",
            label = "INCLUDE QA/QC INFO",
            value = FALSE
          ),

          aq_download_item("download_daily_csv",   "RAW SUMMARY DATA .CSV"),
          aq_download_item("download_deq_reports", "MONTHLY REPORTS .XLSX"),
          htmltools::p(
            class = "small text-muted mt-2 mb-0 px-1",
            style = "font-size: 0.7rem;",
            "Daily weather summaries are automatically included."
          )
        ),
        left_panel       = reactable::reactableOutput("daily_table"),
        kpi_row          = bslib::layout_columns(
          col_widths = c(6, 6),
          gap        = "1.25rem",
          shiny::uiOutput("kpi_daily_9am"),
          shiny::uiOutput("kpi_daily_4pm")
        ),
        
        chart_ui = bslib::card(
          full_screen = TRUE,
          height      = "420px",
          plotly::plotlyOutput("daily_24hr_plot", height = "100%")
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
)