suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
})

source("R/config.R")
source("R/data_prep.R")

timings <- tibble::tibble(
  check = c("build_ngcdf_dataset", "compute_peer_benchmark_county"),
  seconds = c(NA_real_, NA_real_)
)

t0 <- Sys.time()
bundle <- build_ngcdf_dataset(
  file_name = "NEW_NGCDF_DATA_28-JAN_2026.xlsx",
  sheet_name = "NEW_NGCDF_DATA_28-JAN_2026"
)
timings$seconds[timings$check == "build_ngcdf_dataset"] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

t1 <- Sys.time()
bench_result <- compute_peer_benchmark(
  bundle$data,
  list(
    year = max(bundle$data$Year),
    region = "All",
    county = "All",
    constituency = "All",
    map_metric = "Allocation",
    benchmark_level = "County"
  )
)
invisible(bench_result)
timings$seconds[timings$check == "compute_peer_benchmark_county"] <- as.numeric(difftime(Sys.time(), t1, units = "secs"))

threshold_seconds <- 5
timings <- timings %>%
  mutate(pass = seconds <= threshold_seconds)

readr::write_csv(timings, "performance_results.csv")
print(timings)

if (!all(timings$pass)) {
  stop("Performance threshold failed. See performance_results.csv.")
}
