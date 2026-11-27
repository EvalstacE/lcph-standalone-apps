make_pm25_value_box <- function(
    title,
    val,
    subtitle,
    icon_name,
    icon_title,
    box_style  = c("fill", "pill"),
    neutral_bg = "#ffffff",
    neutral_fg = "#1f2933"
) {
  box_style <- match.arg(box_style)
  
  has_val <- !is.null(val) && length(val) == 1L && !is.na(val)
  val_1dp <- if (has_val) floor((val + 1e-9) * 10) / 10 else NA_real_
  
  cat_val <- aq_pm25_category(val_1dp)
  cols    <- pm25_cat_colors(cat_val)
  accent  <- cols$bg[1]
  
  val_txt <- if (has_val) sprintf("%.1f µg/m³", val_1dp) else "—"
  
  if (box_style == "pill") {
    pill_content <- if (is.na(cat_val)) {
      subtitle
    } else {
      tagList(tags$strong(paste0(as.character(cat_val), ": ")), subtitle)
    }
    
    sub_node <- p(
      class = "mb-0 mt-1",
      tags$span(
        pill_content,
        style = sprintf(
          paste(
            "display: inline-block;",
            "padding: 2px 10px;",
            "border-radius: 999px;",
            "font-size: 0.80rem;",
            "line-height: 1.3;",
            "background-color: %s29;",
            "border: 1.5px solid %s;",
            "color: %s;"
          ),
          accent, accent, neutral_fg
        )
      )
    )
    
    box_theme <- value_box_theme(bg = neutral_bg, fg = neutral_fg)
  } else {
    sub_node <- if (is.na(cat_val)) {
      p(subtitle)
    } else {
      p(tags$strong(as.character(cat_val)), " · ", subtitle)
    }
    
    box_theme <- value_box_theme(bg = accent, fg = cols$fg[1])
  }
  
  value_box(
    title    = title,
    value    = val_txt,
    sub_node,
    showcase = bs_icon(icon_name, title = icon_title),
    theme    = box_theme
  )
}