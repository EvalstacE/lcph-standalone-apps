#------------------------------------------------------------------------------#
# GitHub Releases Loader (20-min memory TTL + 24-hr disk fallback)
#------------------------------------------------------------------------------#
get_aq_rds <- function(which = c("daily", "hourly"), force_refresh = FALSE, max_age_mins = 20) {
  which    <- match.arg(which)
  age_mins <- as.numeric(difftime(Sys.time(), aq_cache$fetched_at[[which]], units = "mins"))
  
  if (!force_refresh && !is.null(aq_cache$data[[which]]) && age_mins < max_age_mins) {
    return(aq_cache$data[[which]])
  }
  
  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  
  fresh <- tryCatch({
    req <- request(AQ_URLS[[which]]) |>
      req_user_agent("lcph-aq-portal-shiny (https://github.com/EvalstacE)") |>
      req_timeout(15) |>
      req_retry(max_tries = 3, retry_on_failure = TRUE)
    
    if (!force_refresh) {
      req <- req |>
        req_cache(
          path         = aq_cache$disk_dir,
          use_on_error = TRUE,
          max_age      = 60 * 60 * 24
        )
    }
    
    req |> req_perform(path = tmp)
    readRDS(tmp)
  }, error = function(e) {
    warning("Failed to fetch aq_", which, ".rds: ", conditionMessage(e))
    NULL
  })
  
  if (!is.null(fresh)) {
    aq_cache$data[[which]]       <- fresh
    aq_cache$fetched_at[[which]] <- Sys.time()
  }
  
  aq_cache$data[[which]]
}