
#------------------------------------------------------------------------------#
# Live 48-Hr DEQ Gap-Fill Loader (30-min memory TTL + silent NULL fallback)
#------------------------------------------------------------------------------#
get_aq_live <- function(force_refresh = FALSE, max_age_mins = 30) {
  age_mins <- as.numeric(difftime(Sys.time(), aq_cache$fetched_at$live, units = "mins"))
  
  if (!force_refresh && !is.null(aq_cache$data$live) && age_mins < max_age_mins) {
    return(aq_cache$data$live)
  }
  
  start_d <- today(tzone = "America/Denver") - days(2)
  
  fresh <- tryCatch(
    EpivalE::aq_get_deq_pm25(
      start_date  = start_d,
      end_date = today(tzone = "America/Denver") + days(1),
      output      = "hourly",
      publish_lag = minutes(20),
      verbose     = FALSE
    ),
    error = function(e) {
      warning("Live DEQ pull failed; falling back to archived hourly data: ", conditionMessage(e))
      NULL
    }
  )
  
  if (!is.null(fresh) && nrow(fresh) > 0L) {
    aq_cache$data$live       <- fresh
    aq_cache$fetched_at$live <- Sys.time()
  }
  
  aq_cache$data$live
}