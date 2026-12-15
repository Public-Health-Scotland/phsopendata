#' Get dataset metadata from CKAN
#'
#' @keywords internal
#' @noRd
get_package_show <- memoise(function(dataset_name) {
  phs_GET(
    action = "package_show",
    query = list(id = dataset_name)
  )
})