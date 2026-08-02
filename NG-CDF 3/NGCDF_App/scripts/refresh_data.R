suppressPackageStartupMessages({
  library(readxl)
})

args <- commandArgs(trailingOnly = TRUE)

parse_arg <- function(name, default = NULL) {
  token <- paste0("--", name)
  idx <- which(args == token)
  if (length(idx) == 0) {
    return(default)
  }
  if (idx == length(args)) {
    stop(sprintf("Missing value for argument %s", token))
  }
  args[idx + 1]
}

input_file <- parse_arg("input")
sheet_name <- parse_arg("sheet", "NEW_NGCDF_DATA_28-JAN_2026")
target_file <- "NEW_NGCDF_DATA_28-JAN_2026.xlsx"

if (is.null(input_file) || !file.exists(input_file)) {
  stop("Pass a valid workbook path with --input /path/to/workbook.xlsx")
}

tmp <- readxl::read_excel(input_file, sheet = sheet_name)
if (nrow(tmp) == 0) {
  stop("Input workbook sheet is empty.")
}

file.copy(input_file, target_file, overwrite = TRUE)
message(sprintf("Updated %s using %s [%s]", target_file, input_file, sheet_name))
message("Run: Rscript tests/testthat.R")
message("Run: Rscript scripts/performance_check.R")
