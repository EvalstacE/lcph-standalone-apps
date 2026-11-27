#' Mirrored Section Shell: Standalone Title + Single Offcanvas Trigger + 2-Column Body
aq_section_shell <- function(
    id,
    section_title,
    drawer_btn_label,
    drawer_title,
    drawer_body,
    download_menu,
    left_panel,
    kpi_row,
    chart_ui,
    col_widths = c(5, 7)
) {
  canvas_id <- paste0(id, "_offcanvas")
  
  htmltools::tagList(

# Slide-out Bootstrap 5 offcanvas drawer (Filters + Downloads)
    htmltools::div(
      class             = "offcanvas offcanvas-start aq-offcanvas",
      tabindex          = "-1",
      id                = canvas_id,
      `aria-labelledby` = paste0(canvas_id, "_label"),
      
      htmltools::div(
        class = "offcanvas-header aq-offcanvas-header",
        htmltools::h4(
          class = "offcanvas-title aq-offcanvas-title",
          id    = paste0(canvas_id, "_label"),
          drawer_title
        ),
        htmltools::tags$button(
          type              = "button",
          class             = "btn-close",
          `data-bs-dismiss` = "offcanvas",
          `aria-label`      = "Close"
        )
      ),
      
      htmltools::div(
        class = "offcanvas-body aq-offcanvas-body",
        
        # Section 1: Filters
        htmltools::div(
          class = "aq-drawer-section",
          htmltools::div(
            class = "aq-drawer-heading",
            bsicons::bs_icon("sliders", size = "1.35rem"),
            htmltools::span("FILTERS")
          ),
          htmltools::div(class = "aq-drawer-filters", drawer_body)
        ),
        
        # Section 2: Downloads
        htmltools::div(
          class = "aq-drawer-section",
          htmltools::div(
            class = "aq-drawer-heading",
            bsicons::bs_icon("download", size = "1.35rem"),
            htmltools::span("DOWNLOADS")
          ),
          htmltools::div(class = "aq-drawer-downloads", download_menu)
        )
      )
    ),
    
    # Visible section: standalone title bar + bslib card with single trigger header
    htmltools::tags$section(
      class = "aq-section",
      
      htmltools::div(class = "aq-section-banner", section_title),
      
      bslib::card(
        class       = "aq-section-card",
        fill        = FALSE,
        full_screen = FALSE,
        
        bslib::card_header(
          class = "aq-card-header",
          
          htmltools::tags$button(
            type             = "button",
            class            = "btn aq-hdr-pill",
            `data-bs-toggle` = "offcanvas",
            `data-bs-target` = paste0("#", canvas_id),
            `aria-controls`  = canvas_id,
            bsicons::bs_icon("sliders", size = "1rem"),
            htmltools::span(class = "aq-hdr-pill-lbl", drawer_btn_label)
          )
        ),
        
        bslib::card_body(
          bslib::layout_columns(
            col_widths = col_widths,
            gap        = "1.75rem",
            class      = "align-items-start",
            htmltools::div(class = "aq-left-col", left_panel),
            htmltools::div(
              class = "aq-right-col",
              kpi_row,
              chart_ui
            )
          )
        )
      )
    )
  )
}