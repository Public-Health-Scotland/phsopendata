#' Get resource metadata from CKAN
#'
#' @keywords internal
#' @noRd
#' @include memoise_metadata.R
get_resource_show <- memoise_metadata(function(res_id) {
  phs_GET(
    action = "resource_show",
    query = list(id = res_id)
  )
})
