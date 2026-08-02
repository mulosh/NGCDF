suppressPackageStartupMessages({
  library(testthat)
})

source(file.path("..", "..", "R", "config.R"))
source(file.path("..", "..", "R", "data_prep.R"))
data_file <- file.path("..", "..", "NEW_NGCDF_DATA_28-JAN_2026.xlsx")

test_that("normalize_county_name standardizes punctuation and case", {
  values <- c("Murang'a", "Nairobi City", "Elgeyo-Marakwet")
  got <- normalize_county_name(values)
  expect_equal(got, c("MURANGA", "NAIROBI CITY", "ELGEYO MARAKWET"))
})

test_that("detect_year_columns identifies allocation columns", {
  cols <- c("County", "Constituency", "2014.0", "2015.0", "X2026.0", "Other")
  expect_equal(detect_year_columns(cols), c("2014.0", "2015.0", "X2026.0"))
})

test_that("build_ngcdf_dataset creates expected output structures", {
  bundle <- build_ngcdf_dataset(data_file, "NEW_NGCDF_DATA_28-JAN_2026")
  expect_true(is.data.frame(bundle$data))
  expect_true(all(c("Allocation_per_1000_Voters", "Need_Adjusted_Ratio", "Region") %in% names(bundle$data)))
  expect_gt(nrow(bundle$quality_summary), 0)
  expect_gt(nrow(bundle$join_audit), 0)
})

test_that("compute_peer_benchmark returns benchmark stats", {
  bundle <- build_ngcdf_dataset(data_file, "NEW_NGCDF_DATA_28-JAN_2026")
  result <- compute_peer_benchmark(bundle$data, list(
    year = max(bundle$data$Year),
    region = "All",
    county = "All",
    constituency = "All",
    map_metric = "Allocation",
    benchmark_level = "County"
  ))
  expect_true(all(c("peer_name", "Need_Adjusted_Ratio", "Percentile") %in% names(result)))
  expect_gt(nrow(result), 0)
})
