
#' Compact 4-Column Hourly Reactable (No QA Columns Displayed)
build_hourly_table <- function(df) {
  tbl_df <- df %>%
    dplyr::arrange(dplyr::desc(.data$date_end_mt)) %>%
    dplyr::transmute(
      date_disp = format(.data$date_clean, "%m/%d"),
      hr_disp   = .data$hr_txt,
      pm25_disp = trunc_1dp(.data$raw_clean),
      cat_disp  = dplyr::case_when(
        as.character(.data$pm25_cat_1hr) == "USG" ~ "Unhealthy for Sens. Groups",
        TRUE                                      ~ as.character(.data$pm25_cat_1hr)
      )
    )
  
  reactable::reactable(
    tbl_df,
    compact         = TRUE,
    striped         = FALSE,
    highlight       = TRUE,
    defaultPageSize = 14,
    paginationType  = "simple",
    columns = list(
      date_disp = reactable::colDef(name = "Date", width = 65),
      hr_disp   = reactable::colDef(name = "Hour", width = 70),
      pm25_disp = reactable::colDef(
        name   = "PM2.5",
        width  = 70,
        format = reactable::colFormat(digits = 1),
        na     = "-"
      ),
      cat_disp  = reactable::colDef(
        name = "",
        maxWidth = 180,
        cell = function(value) {
          if (is.na(value) || !nzchar(value)) return("-")
          pal_key <- if (value == "Unhealthy for Sens. Groups") "USG" else value
          dot_col <- pm25_cat_colors(pal_key)$bg
          htmltools::div(
            class = "d-flex align-items-center gap-2",
            htmltools::span(
              style = sprintf(
                "display:inline-block;width:10px;height:10px;border-radius:50%%;background:%s;flex-shrink:0;",
                dot_col
              )
            ),
            htmltools::span(value)
          )
        }
      )
    )
  )
}

#' Compact 6-Column Daily Reactable (No QA or Weather Columns Displayed)
build_daily_table <- function(df) {
  tbl_df <- df %>%
    dplyr::arrange(dplyr::desc(.data$date_clean)) %>%
    dplyr::transmute(
      date_disp = format(.data$date_clean, "%m/%d"),
      avg_9am4  = .data$avg_9AM4hr,
      avg_9am8  = .data$avg_9AM8hr,
      avg_4pm4  = .data$avg_4PM4hr,
      avg_4pm8  = .data$avg_4PM8hr,
      avg_24    = .data$avg_24hr
    )
  
  num_col <- function(lbl) {
    reactable::colDef(
      name   = lbl,
      align  = "center",
      minWidth = 62,
      format = reactable::colFormat(digits = 1),
      na     = "-"
    )
  }
  
  reactable::reactable(
    tbl_df,
    compact         = TRUE,
    highlight       = TRUE,
    defaultPageSize = 14,
    paginationType  = "simple",
    columnGroups = list(
      reactable::colGroup(
        name    = "PM2.5 Averages",
        columns = c("avg_9am4", "avg_9am8", "avg_4pm4", "avg_4pm8", "avg_24")
      )
    ),
    columns = list(
      date_disp = reactable::colDef(name = "Date", width = 65),
      avg_9am4  = num_col("9 AM\n4hr"),
      avg_9am8  = num_col("9 AM\n8hr"),
      avg_4pm4  = num_col("4 PM\n4hr"),
      avg_4pm8  = num_col("4 PM\n8hr"),
      avg_24    = num_col("24 hr")
    )
  )
}