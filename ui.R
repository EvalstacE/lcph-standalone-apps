#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
ui <- page_navbar(
  id       = "main_nav",
  title    = "Helena PM2.5 Air Quality",
  fillable = TRUE,
  header   = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "table-styles.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "offcanvas-styles.css")
  ),
  theme    = bs_theme(
    version = 5,
    bg      = "#fffef9",
    fg      = "#1f2933",
    primary = "#044795",
    info    = "#daf0f5"
  ) %>% 
    bs_add_rules(sass::sass_file("www/table-styles.css")) %>%
    bs_add_rules(sass::sass_file("www/offcanvas-styles.css")),

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#  
#--- Landing page: daily and hourly summaries ---------------------------------#
#

nav_panel(
  title = "Daily and Hourly PM2.5 Data",
  value = "pm25_tab",
  icon  = bs_icon("table", title = "Daily PM2.5 table"),
  
  offcanvas(
    title     = "Filters",
    id        = "aq_filters",
    width     = 280,
    scroll    = TRUE,
    placement = "left",
    
    div(
      class = "aq-offcanvas-stack",
      
      dateRangeInput(
        "date_range",
        "Date Range",
        start = default_start,
        end   = max_avail,
        min   = min_avail,
        max   = max_avail
      ),
      
      actionButton(
        "refresh_btn",
        "Refresh Data",
        icon  = bs_icon("arrow-clockwise", title = "Refresh air quality data"),
        class = "btn-outline-primary btn-sm w-100"
      ),
    
    accordion(
      open = TRUE,
      accordion_panel(
        title = "Show/Hide Fields",
        icon  = bs_icon("layout-three-columns"),
        div(
          class = "d-flex gap-3 mb-2 small",
          actionLink("daily_cols_default", "Reset defaults"),
          actionLink("daily_cols_all",     "Select all")
        ),
        
        input_switch(
          id    = "show_weather",
          label = "Include weather data",
          value = TRUE
        ),
        
        input_switch(
          id    = "show_QA",
          label = "QA/QC Notes",
          value = FALSE
        ),
        
        conditionalPanel(
          condition = "input.show_QA",
          tags$small(
            class = "text-muted d-block mb-2",
            style = "font-size: 0.74rem; line-height: 1.25; margin-top: -6px;",
            "Click the arrow on flagged rows to inspect QA details."
          )
        ),
        
        tags$hr(class = "my-2"),
        
        checkboxGroupInput(
          inputId  = "daily_cols",
          label    = NULL,
          choices  = DAILY_COL_CHOICES,
          selected = DAILY_COL_DEFAULT
        )
      )
    ),
    

    
    tags$hr(),
    tags$h5("Downloads"),
    
    checkboxInput(
      inputId = "apply_filters",
      label   = tags$small("Apply filters"),
      value   = FALSE,
      width = 150
    ),
    
    downloadButton(
      "download_daily",
      "Daily Summary .CSV",
      class = "btn-primary btn-sm w-100"
    ),
    
    downloadButton(
      "download_hourly",
      "Hourly .CSV",
      class = "btn-primary btn-sm w-100"
    ),
      
      tags$div(
        class = "small text-muted mt-3",
        textOutput("last_fetched_txt")
      )
#------------------------------------------------------------------------------#   
# Sidebar: END
# 

)),

#------------------------------------------------------------------------------#
# - Main Panel: START 
#------------------------------------------------------------------------------#    
# -- Value boxes
# 

layout_column_wrap(
  width = 1 / 3,
  fill  = FALSE,
  style = "margin-top: 3rem; alignment: center",
  uiOutput("vb_last_pm25_box", fill = TRUE),
  uiOutput("vb_roll8_box",     fill = TRUE)
),

#------------------------------------------------------------------------------#      
# -- Main Panel: Tabbed Cards for Tables

navset_card_tab(
  
  nav_item(
    actionButton(
      inputId = "open_filters",
      label   = tagList(bs_icon("sliders"), "Filters"),
      class   = "btn btn-primary btn-sm aq-header-filter-btn"
    )
  ),
  
  nav_panel(title = "Daily Summary",
    card(
      full_screen = TRUE,
      card_body(
        padding = 0,
        reactableOutput("aq_table", height = "100%")
      )
    )
  ),
  
  nav_panel(title = "Hourly Data",
            
      layout_column_wrap(
        width = 1/2,
        
        reactableOutput("aq_live_table", height = "100%"),
        plotlyOutput("hourly_pm25_plot", height = "100%")

      )
    )
  )

#------------------------------------------------------------------------------#   
# Sidebar Layout: END
# 
),

#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#--- Second page: Montana DEQ Today's Air Dashboard
#

nav_panel(
    title = "DEQ Today's Air",
    value = "deq_dash",
    icon  = bs_icon("map", title = "DEQ Today's Air"),

        tags$a(
          href   = DEQ_DASH_URL,
          target = "_blank",
          rel    = "noopener noreferrer",
          class  = "btn btn-outline-primary btn-sm",
          bs_icon("box-arrow-up-right", title = "Open in new tab"),
          " Open in New Tab"
        ),

        uiOutput("deq_iframe", fill = TRUE)
)



#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
#------------------------------------------------------------------------------#
# CLOSE UI 
)
#------------------------------------------------------------------------------#