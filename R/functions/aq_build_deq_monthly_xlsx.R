#' Build Formatted Multi-Tab Montana DEQ Episodic Control Log (.xlsx)
#'
#' Matches the 3-row header layout:
#'   A: Day | B-C: 9:00 AM (4/8 hr) | D-E: 4:00 PM (4/8 hr) | F: 24 HR AVG |
#'   G: Divider | H-K: Alerts | L: Divider | M-P: Weather Forecast | Q: NOTES
#'
#' @param df Filtered daily tibble (e.g., `filt_aq_daily()`).
#' @param file Output `.xlsx` file path.
#' @param include_qa Logical; if `TRUE`, pre-fills `NOTES` with non-OK
#'   `qa_note_display` messages.
#' @param location_label Header location text (default `"Helena MT"`).
#' @return Invisibly returns `file`.
build_deq_monthly_xlsx <- function(
    df,
    file,
    season         = NULL,
    months         = NULL,
    include_qa     = FALSE,
    location_label = "Helena MT"
) {
  has_data <- is.data.frame(df) && nrow(df) > 0L && "date_clean" %in% names(df)
  
  # Build tab schedule from selected season + months (includes future/empty shells)
  if (!is.null(season) && !is.null(months) && length(months) > 0L) {
    yrs <- as.integer(strsplit(season, "\\s*-\\s*")[[1]])
    if (length(yrs) != 2L || anyNA(yrs)) {
      stop("`season` must look like 'YYYY - YYYY' (e.g., '2026 - 2027').", call. = FALSE)
    }
    
    sel_mo <- sort(unique(as.integer(months)))
    ym_tbl <- tibble::tibble(
      mo = sel_mo,
      yr = dplyr::if_else(sel_mo >= 10L, yrs[1], yrs[2])
    ) %>%
      dplyr::arrange(.data$yr, .data$mo)
  } else {
    # Fallback if called standalone without season/months
    if (!has_data) {
      stop("Provide either non-empty `df` or `season` + `months`.", call. = FALSE)
    }
    ym_tbl <- df %>%
      dplyr::distinct(
        yr = lubridate::year(.data$date_clean),
        mo = lubridate::month(.data$date_clean)
      ) %>%
      dplyr::arrange(.data$yr, .data$mo)
  }
  
  wb <- openxlsx2::wb_workbook()
  
  # Conditional formatting styles for Morning / Afternoon Alert Status
  wb$add_dxfs_style(
    name       = "aq_watch_style",
    bg_fill    = openxlsx2::wb_color(hex = "F9E784"),
    font_color = openxlsx2::wb_color(hex = "000000")
  )
  wb$add_dxfs_style(
    name       = "aq_poor_style",
    bg_fill    = openxlsx2::wb_color(hex = "F4CCCC"),
    font_color = openxlsx2::wb_color(hex = "990000")
  )
  
  pull_col <- function(data, col, fallback) {
    if (col %in% names(data)) data[[col]] else rep(fallback, nrow(data))
  }
  
  for (i in seq_len(nrow(ym_tbl))) {
    yr_i     <- ym_tbl$yr[i]
    mo_i     <- ym_tbl$mo[i]
    mo_start <- as.Date(sprintf("%d-%02d-01", yr_i, mo_i))
    mo_end   <- lubridate::ceiling_date(mo_start, "month") - lubridate::days(1)
    all_days <- seq.Date(mo_start, mo_end, by = "day")
    n_days   <- length(all_days)
    last_row <- n_days + 3L  # 3 header rows (Rows 1-3) + data starting at Row 4
    
    tab_name   <- sprintf("%s %d", month.abb[mo_i], yr_i)
    title_text <- sprintf(
      "Air Quality Daily PM 2.5 Episodic Control Log\n%s   |  %s %d",
      location_label, month.name[mo_i], yr_i
    )
    
    mo_df <- if (has_data) {
      tibble::tibble(date_clean = all_days) %>%
        dplyr::left_join(
          df %>% dplyr::distinct(.data$date_clean, .keep_all = TRUE),
          by = "date_clean"
        )
    } else {
      tibble::tibble(date_clean = all_days)
    }
    
    notes_vec <- rep("", n_days)
    if (isTRUE(include_qa) && "qa_note_display" %in% names(mo_df)) {
      qa_raw <- as.character(mo_df$qa_note_display)
      notes_vec <- dplyr::if_else(
        !is.na(qa_raw) & nzchar(trimws(qa_raw)) & !(trimws(qa_raw) %in% c("OK", "None", "-")),
        qa_raw,
        ""
      )
    }
    
    sheet_data <- tibble::tibble(
      day_num      = seq_len(n_days),
      pm25_9am4    = round(pull_col(mo_df, "avg_9AM4hr", NA_real_), 1),
      pm25_9am8    = round(pull_col(mo_df, "avg_9AM8hr", NA_real_), 1),
      pm25_4pm4    = round(pull_col(mo_df, "avg_4PM4hr", NA_real_), 1),
      pm25_4pm8    = round(pull_col(mo_df, "avg_4PM8hr", NA_real_), 1),
      pm25_24hr    = round(pull_col(mo_df, "avg_24hr",   NA_real_), 1),
      div_1        = rep("", n_days),
      morning_aq   = rep("", n_days),
      afternoon_aq = rep("", n_days),
      alert_time   = rep("", n_days),
      alert_8hr    = rep(NA_real_, n_days),
      div_2        = rep("", n_days),
      wx_wind      = round(pull_col(mo_df, "wx_wind_max", NA_real_), 0),
      wx_temp      = round(pull_col(mo_df, "wx_temp_max", NA_real_), 0),
      wx_rh        = round(pull_col(mo_df, "wx_rh_mean",  NA_real_), 0),
      snow_cover   = rep("", n_days),
      notes        = notes_vec
    )
    
    wb$add_worksheet(sheet = tab_name, grid_lines = TRUE)
    
    # --- Row 1: Top Banners --------------------------------------------------
    wb$add_data(sheet = tab_name, x = title_text,         start_col = 1L,  start_row = 1L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "Weather Forecast", start_col = 13L, start_row = 1L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "NOTES",            start_col = 17L, start_row = 1L, col_names = FALSE)
    
    # --- Row 2: Section Sub-Banners ------------------------------------------
    wb$add_data(sheet = tab_name, x = "Day",         start_col = 1L, start_row = 2L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "9:00 AM",     start_col = 2L, start_row = 2L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "4:00 PM",     start_col = 4L, start_row = 2L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "24 HR\nAVG",  start_col = 6L, start_row = 2L, col_names = FALSE)
    wb$add_data(sheet = tab_name, x = "Alerts",      start_col = 8L, start_row = 2L, col_names = FALSE)
    
    # --- Row 3: Column Headers -----------------------------------------------
    wb$add_data(
      sheet     = tab_name,
      x         = matrix(c("4 HR AVG", "8 HR AVG", "4 HR AVG", "8 HR AVG"), nrow = 1L),
      start_col = 2L, start_row = 3L, col_names = FALSE
    )
    wb$add_data(
      sheet     = tab_name,
      x         = matrix(c(
        "Morning\nAlert Status",
        "Afternoon\nAlert Status",
        "Time Alert\nCalled",
        "Alert 8-HR\nAVG"
      ), nrow = 1L),
      start_col = 8L, start_row = 3L, col_names = FALSE
    )
    wb$add_data(
      sheet     = tab_name,
      x         = matrix(c(
        "MAX\nWIND\n(mph)",
        "MAX\nTEMP\n(\u00b0F)",
        "AVG\nHUMIDITY\n(%)",
        "SNOW\nCOVER"
      ), nrow = 1L),
      start_col = 13L, start_row = 3L, col_names = FALSE
    )
    
    # --- Merges (Rows 1-3) ---------------------------------------------------
    wb$merge_cells(sheet = tab_name, dims = "A1:K1")
    wb$merge_cells(sheet = tab_name, dims = "A2:A3")
    wb$merge_cells(sheet = tab_name, dims = "B2:C2")
    wb$merge_cells(sheet = tab_name, dims = "D2:E2")
    wb$merge_cells(sheet = tab_name, dims = "F2:F3")
    wb$merge_cells(sheet = tab_name, dims = "H2:K2")
    wb$merge_cells(sheet = tab_name, dims = "M1:P2")
    wb$merge_cells(sheet = tab_name, dims = "Q1:Q3")
    
    # --- Rows 4..last_row: Daily Data ----------------------------------------
    wb$add_data(
      sheet      = tab_name,
      x          = sheet_data,
      start_col  = 1L,
      start_row  = 4L,
      col_names  = FALSE,
      na.strings = ""
    )
    
    # --- Fonts ---------------------------------------------------------------
    wb$add_font(sheet = tab_name, dims = sprintf("A1:Q%d", last_row), name = "Arial", size = 10)
    wb$add_font(sheet = tab_name, dims = "A1:K1",  name = "Arial", size = 12, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "M1:Q1",  name = "Arial", size = 12, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "B2:E2",  name = "Arial", size = 11, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "H2:K2",  name = "Arial", size = 11, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "F2:F3",  name = "Arial", size = 10, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "B3:E3",  name = "Arial", size = 10, bold = TRUE)
    wb$add_font(sheet = tab_name, dims = "M3:P3",  name = "Arial", size = 10, bold = TRUE)
    # Bold italic for "Day" header and day numbers 1..N
    wb$add_font(
      sheet = tab_name,
      dims  = sprintf("A2:A%d", last_row),
      name  = "Arial", size = 10, bold = TRUE, italic = TRUE
    )
    
    # --- Alignment & Text Wrapping -------------------------------------------
    wb$add_cell_style(
      sheet      = tab_name,
      dims       = "A1:Q3",
      horizontal = "center",
      vertical   = "center",
      wrap_text  = TRUE
    )
    wb$add_cell_style(
      sheet      = tab_name,
      dims       = sprintf("A4:P%d", last_row),
      horizontal = "center",
      vertical   = "center"
    )
    wb$add_cell_style(
      sheet      = tab_name,
      dims       = sprintf("Q4:Q%d", last_row),
      horizontal = "left",
      vertical   = "center",
      wrap_text  = TRUE
    )
    
    # --- Fills ---------------------------------------------------------------
    wb$add_fill(sheet = tab_name, dims = "B2:E3",  color = openxlsx2::wb_color(hex = "F2F2F2"))
    wb$add_fill(sheet = tab_name, dims = "F2:F3",  color = openxlsx2::wb_color(hex = "D9D9D9"))
    wb$add_fill(sheet = tab_name, dims = "H2:K2",  color = openxlsx2::wb_color(hex = "F9E784"))
    wb$add_fill(sheet = tab_name, dims = "J3:K3",  color = openxlsx2::wb_color(hex = "F9E784"))
    # Dark charcoal vertical dividers (Col G starts at Row 2; Col L starts at Row 1)
    wb$add_fill(
      sheet = tab_name,
      dims  = sprintf("G2:G%d", last_row),
      color = openxlsx2::wb_color(hex = "404040")
    )
    wb$add_fill(
      sheet = tab_name,
      dims  = sprintf("L1:L%d", last_row),
      color = openxlsx2::wb_color(hex = "404040")
    )
    
    # --- Borders -------------------------------------------------------------
    # Thin inner grid across the three data blocks
    for (blk in c(
      sprintf("A2:F%d", last_row),
      sprintf("H2:K%d", last_row),
      sprintf("M1:Q%d", last_row)
    )) {
      wb$add_border(
        sheet         = tab_name,
        dims          = blk,
        inner_hgrid   = "thin",
        inner_vgrid   = "thin",
        top_border    = "thin",
        bottom_border = "thin",
        left_border   = "thin",
        right_border  = "thin"
      )
    }
    
    # Heavier structural dividers matching template
    wb$add_border(sheet = tab_name, dims = "A1:K1", bottom_border = "medium")
    wb$add_border(sheet = tab_name, dims = "H2:K2", bottom_border = "medium")
    wb$add_border(sheet = tab_name, dims = "M2:P2", bottom_border = "medium")
    wb$add_border(sheet = tab_name, dims = "A3:F3", bottom_border = "double")
    wb$add_border(sheet = tab_name, dims = "H3:K3", bottom_border = "double")
    wb$add_border(sheet = tab_name, dims = "M3:Q3", bottom_border = "double")
    
    # Medium vertical separators between Day | 9:00 AM | 4:00 PM | 24 HR AVG
    wb$add_border(sheet = tab_name, dims = "B2:C3", left_border = "medium", right_border = "medium")
    wb$add_border(sheet = tab_name, dims = "D2:E3", left_border = "medium", right_border = "medium")
    
    # --- Number Formats ------------------------------------------------------
    wb$add_numfmt(sheet = tab_name, dims = sprintf("B4:F%d", last_row), numfmt = "0.0")
    wb$add_numfmt(sheet = tab_name, dims = sprintf("K4:K%d", last_row), numfmt = "0.0")
    wb$add_numfmt(sheet = tab_name, dims = sprintf("M4:O%d", last_row), numfmt = "0")
    
    # --- Excel Dropdown Validation (Manual Staff Fields) ---------------------
    aq_status_dims <- sprintf("H4:I%d", last_row)
    wb$add_data_validation(
      sheet = tab_name,
      dims  = aq_status_dims,
      type  = "list",
      value = '"GOOD,WATCH (Stage 1),POOR (Stage 3)"'
    )
    wb$add_data_validation(
      sheet = tab_name,
      dims  = sprintf("P4:P%d", last_row),
      type  = "list",
      value = '"Y,N"'
    )
    
    # --- Conditional Formatting for WATCH & POOR -----------------------------
    wb$add_conditional_formatting(
      sheet = tab_name,
      dims  = aq_status_dims,
      type  = "containsText",
      rule  = "WATCH",
      style = "aq_watch_style"
    )
    wb$add_conditional_formatting(
      sheet = tab_name,
      dims  = aq_status_dims,
      type  = "containsText",
      rule  = "POOR",
      style = "aq_poor_style"
    )
    
    # --- Column Widths, Row Heights, Freeze Pane & Landscape Print Setup -----
    wb$set_col_widths(
      sheet  = tab_name,
      cols   = 1:17,
      widths = c(6, 11, 11, 11, 11, 11, 3, 12, 12, 11, 11, 3, 10, 10, 11, 10, 34)
    )
    wb$set_row_heights(sheet = tab_name, rows = 1:3, heights = c(38, 24, 42))
    wb$freeze_pane(sheet = tab_name, first_active_row = 4L)
    wb$page_setup(
      sheet         = tab_name,
      orientation   = "landscape",
      fit_to_width  = 1L,
      fit_to_height = 1L
    )
  }
  
  wb$save(file = file, overwrite = TRUE)
  invisible(file)
}