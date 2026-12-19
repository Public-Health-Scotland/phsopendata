skip_if_offline(host = "www.opendata.nhs.scot")

test_that("get_dataset returns data in the expected format", {
  n_resources <- 2L
  n_rows <- 2L
  data <- get_dataset(
    dataset_name = "gp-practice-populations",
    max_resources = n_resources,
    rows = n_rows
  )

  expect_s3_class(data, "tbl_df")
  expect_identical(nrow(data), n_resources * n_rows)
  expect_named(data)
  expect_gte(ncol(data), 4L)
})

test_that("get_dataset works properly with filters", {
  n_resources <- 3L
  n_rows <- 10L
  columns <- c("Date", "PracticeCode", "HSCP", "AllAges")

  data <- get_dataset(
    "gp-practice-populations",
    max_resources = n_resources,
    rows = n_rows,
    row_filters = list(HSCP = "S37000026"),
    col_select = columns
  )

  expect_s3_class(data, "tbl_df")
  expect_identical(nrow(data), n_resources * n_rows)
  expect_named(data, columns)
  expect_true(all(data[["HSCP"]] == "S37000026"))
})

test_that("get_dataset errors properly", {
  expect_error(
    # treated as a title due to the capital letter - it matches none exactly
    get_dataset("Mal-formed-name"),
    regexp = "Can't find the dataset title .+?Mal-formed-name.+?"
  )
  expect_error(
    # made lower case, so it passes through resolve_dataset_title_to_name()
    get_dataset("-bad-name-"),
    regexp = "The dataset name supplied .+?-bad-name-.+? is invalid"
  )
  expect_error(
    get_dataset("dataset-name-with-no-close-match"),
    regexp = "Can't find the dataset name .+?dataset-name-with-no-close-match.+?"
  )
  expect_error(
    get_dataset("gp-practice-population"),
    regexp = "Did you mean .+?gp-practice-populations.+?\\?"
  )
})

test_that("get_dataset filters error properly", {
  expect_error(
    get_dataset("gp-practice-populations", col_select = "Non-existent column"),
    regexp = "API error"
  )
})

test_that("get_dataset works with multiple filters", {
  n_resources <- 3L
  columns <- c("Date", "PracticeCode", "HSCP", "AllAges")

  data <- get_dataset(
    "gp-practice-populations",
    max_resources = n_resources,
    row_filters = list(PracticeCode = c("10002", "10017")),
    col_select = columns
  )

  expect_s3_class(data, "tbl_df")
  expect_gte(nrow(data), n_resources * 4L)
  expect_named(data, columns)
  expect_in(data[["PracticeCode"]], c("10002", "10017"))
})

test_that("Warns when having to coerce types", {
  expect_warning(
    coerced_data <- get_dataset(
      dataset_name = "nhsscotland-payments-to-general-practice",
      rows = 1L,
      col_select = "PracticeListSize"
    ),
    "Due to conflicts between column types across resources"
  )

  expect_s3_class(coerced_data, "tbl_df")
  expect_named(coerced_data, "PracticeListSize")
  expect_type(coerced_data[["PracticeListSize"]], "character")
})

test_that("get_dataset works with resource_contains", {
  data <- get_dataset(
    "geography-codes-and-labels",
    resource_contains = "country"
  )

  expect_s3_class(data, "tbl_df")
  expect_identical(nrow(data), 1L)
})

test_that("warns when resource_contains filters return empty", {
  # Explicit empty case to assert warning + empty tibble
  expect_warning(
    data_none <- get_dataset(
      "geography-codes-and-labels",
      resource_contains = "___no_such_resource___"
    ),
    regexp = "No resources found"
test_that("get_dataset resolves an exact dataset title and warns", {
  expect_warning(
    data <- get_dataset(
      "GP Practice Population Demographics",
      max_resources = 1L,
      rows = 2L
    ),
    "resolved to name"
  )
  expect_s3_class(data, "tbl_df")
  expect_identical(nrow(data), 2L)
})

test_that("get_dataset() rejects invalid dataset_name", {
  expect_error(
    get_dataset(c("a", "b")),
    "character vector of length 2",
    class = "rlang_error"
  )
  expect_error(
    get_dataset(character()),
    "character vector of length 0",
    class = "rlang_error"
  )
  expect_error(get_dataset(1), "number of length 1", class = "rlang_error")
  expect_error(
    get_dataset(NA_character_),
    "missing value",
    class = "rlang_error"
  )
})
