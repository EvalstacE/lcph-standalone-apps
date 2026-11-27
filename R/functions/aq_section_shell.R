#' Mirrored Section Shell with Dedicated Bootstrap 5 Offcanvas Drawer
#'
#' Creates a consistent top/bottom dashboard section: header bar with left
#' offcanvas button + centered title, hidden slide-out filter drawer, and
#' 2-column body (left table, right KPIs + chart + download buttons).

aq_section_shell <- function(
    id,
    section_title,
    drawer_btn_label,
    drawer_title,
    drawer_body,
    left_panel,
    kpi_row,
    chart_ui,
    action_row,
    col_widths = c(5, 7)
) {
  canvas_id <- paste0(id, "_offcanvas")
  
  htmltools::tagList(
    # Slide-out Bootstrap 5 offcanvas drawer
    htmltools::div(
      class             = "offcanvas offcanvas-start aq-offcanvas",
      tabindex          = "-1",
      id                = canvas_id,
      `aria-labelledby` = paste0(canvas_id, "_label"),
      htmltools::div(
        class = "offcanvas-header border-bottom",
        htmltools::h5(
          class = "offcanvas-title fw-semibold mb-0",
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
      htmltools::div(class = "offcanvas-body", drawer_body)
    ),
    
    # Visible section container
    htmltools::tags$section(
      class = "aq-section mb-4",
      htmltools::div(
        class = "aq-section-bar d-flex align-items-center mb-3",
        htmltools::tags$button(
          type               = "button",
          class              = "btn aq-drawer-btn d-inline-flex align-items-center gap-2",
          `data-bs-toggle`   = "offcanvas",
          `data-bs-target`   = paste0("#", canvas_id),
          `aria-controls`    = canvas_id,
          bsicons::bs_icon("chevron-double-right"),
          htmltools::span(drawer_btn_label)
        ),
        htmltools::div(
          class = "aq-section-title flex-grow-1 text-center fw-bold",
          section_title
        )
      ),
      bslib::layout_columns(
        col_widths = col_widths,
        class      = "align-items-start",
        htmltools::div(class = "aq-left-col", left_panel),
        htmltools::div(
          class = "aq-right-col d-flex flex-column gap-3",
          kpi_row,
          chart_ui,
          htmltools::div(
            class = "aq-action-row d-flex flex-wrap gap-2 pt-1",
            action_row
          )
        )
      )
    )
  )
}

#' Single-Metric KPI Card (Used for Hourly Latest & Rolling 8-hr)
aq_kpi_card <- function(label, value_txt, sub_txt, bg = "#f3f4f6", fg = "#1f2933") {
  htmltools::div(
    class = "aq-kpi-card p-3 rounded-2",
    style = sprintf("background-color:%s; color:%s;", bg, fg),
    htmltools::div(class = "aq-kpi-label text-uppercase small fw-semibold", label),
    htmltools::div(class = "aq-kpi-value fs-2 fw-bold my-1", value_txt),
    htmltools::div(class = "aq-kpi-sub small opacity-75", sub_txt)
  )
}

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