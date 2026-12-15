#' Get resource metadata from CKAN
#'
#' @keywords internal
#' @noRd
get_resource_show <- memoise(function(res_id) {
  phs_GET(
    action = "resource_show",
    query = list(id = res_id)
  )
})