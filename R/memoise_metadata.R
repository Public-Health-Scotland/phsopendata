#' Helper to set memoise options centrally
#' 
#' @keywords internal
#' @noRd
memoise_metadata <- function(fun) {
  cache_max_age_days <- 1
  cache_max_age_seconds <- cache_max_age_days * 24 * 60 * 60
  memoise::memoise(
    f = fun,
    cache = cachem::cache_mem(
      max_age = cache_max_age_seconds
    )
  )
}