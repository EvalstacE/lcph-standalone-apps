#------------------------------------------------------------------------------#
# Local PM2.5 Health Category Palette (tweak freely without rebuilding EpivalE)
#------------------------------------------------------------------------------#
PM25_CAT_PALETTE <- tibble::tribble(
  ~category,                        ~bg,       ~fg,
  "Good",                           "#6BBF59", "#142912",
  "Moderate",                       "#F4D35E", "#2B2306",
  "USG",                            "#EE8938", "#2B1404",
  "Unhealthy for Sensitive Groups", "#EE8938", "#2B1404",
  "Unhealthy",                      "#D63B3B", "#FFFFFF",
  "Very Unhealthy",                 "#7D3C98", "#FFFFFF",
  "Hazardous",                      "#7A1C2E", "#FFFFFF"
)

pm25_cat_colors <- function(category, na_bg = "#6C7A89", na_fg = "#FFFFFF") {
  cat_chr <- as.character(category)
  idx     <- match(cat_chr, PM25_CAT_PALETTE$category)
  
  list(
    bg = ifelse(is.na(idx), na_bg, PM25_CAT_PALETTE$bg[idx]),
    fg = ifelse(is.na(idx), na_fg, PM25_CAT_PALETTE$fg[idx])
  )
}

pm25_cat_badge <- function(value) {
  if (is.na(value) || !nzchar(as.character(value))) return("—")
  cols <- pm25_cat_colors(value)
  htmltools::span(
    as.character(value),
    style = sprintf(
      "background:%s; color:%s; padding: 1px 7px; border-radius: 999px; font-size: 0.72rem; font-weight: 600; white-space: nowrap;",
      cols$bg[1], cols$fg[1]
    )
  )
}