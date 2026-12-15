#' Get the list of dataset names from CKAN
#'
#' @keywords internal
#' @noRd
get_package_list <- memoise(function() {
  phs_GET(
    action = "package_list",
    query = list()
  )
})