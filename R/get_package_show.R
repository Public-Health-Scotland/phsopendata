#' Get dataset metadata from CKAN
#'
#' @keywords internal
#' @noRd
#' @include memoise_metadata.R
get_package_show <- memoise_metadata(function(dataset_name) {
  phs_GET(
    action = "package_show",
    query = list(id = dataset_name)
  )
})
