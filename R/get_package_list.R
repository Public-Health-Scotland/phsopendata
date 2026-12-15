#' Get the list of dataset names from CKAN
#'
#' @keywords internal
#' @noRd
#' @include memoise_metadata.R
get_package_list <- memoise_metadata(function() {
  phs_GET(
    action = "package_list",
    query = list()
  )
})
