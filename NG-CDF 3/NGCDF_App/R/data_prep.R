normalize_county_name <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_replace_all("'", "") %>%
    stringr::str_replace_all("-", " ") %>%
    stringr::str_squish() %>%
    toupper()
}

detect_year_columns <- function(column_names) {
  column_names[stringr::str_detect(column_names, "^(X)?20[0-9]{2}(\\.0)?$")]
}

to_long_allocations <- function(raw_data) {
  year_columns <- detect_year_columns(names(raw_data))
  if (length(year_columns) == 0) {
    stop("No annual allocation columns matching year pattern were found.")
  }

  raw_data %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(year_columns),
      names_to = "Year",
      values_to = "Allocation"
    ) %>%
    dplyr::mutate(
      Year = as.numeric(stringr::str_extract(Year, "20[0-9]{2}")),
      Allocation = as.numeric(Allocation),
      VOTERS = suppressWarnings(as.numeric(VOTERS))
    ) %>%
    dplyr::filter(!is.na(Year), !is.na(Allocation))
}

join_region <- function(df) {
  region_key <- region_lookup %>%
    dplyr::mutate(County_norm = normalize_county_name(County)) %>%
    dplyr::select(County_norm, Region)

  df %>%
    dplyr::mutate(County_norm = normalize_county_name(County)) %>%
    dplyr::left_join(region_key, by = "County_norm") %>%
    dplyr::mutate(
      Region = dplyr::coalesce(Region, "Unmapped"),
      Region = dplyr::if_else(County_norm == "NAIROBI CITY", "Nairobi", Region)
    )
}

build_need_adjusted <- function(df) {
  with_expected <- df %>%
    dplyr::group_by(Year) %>%
    dplyr::mutate(
      voters_total = sum(VOTERS, na.rm = TRUE),
      alloc_total = sum(Allocation, na.rm = TRUE),
      expected_by_voters = dplyr::if_else(voters_total > 0, alloc_total * (VOTERS / voters_total), NA_real_),
      Need_Adjusted_Ratio = dplyr::if_else(expected_by_voters > 0, Allocation / expected_by_voters, NA_real_)
    ) %>%
    dplyr::ungroup()

  with_expected %>%
    dplyr::mutate(
      Allocation_per_1000_Voters = dplyr::if_else(VOTERS > 0, (Allocation / VOTERS) * 1000, NA_real_)
    ) %>%
    dplyr::select(-voters_total, -alloc_total, -expected_by_voters)
}

build_join_audit <- function(panel_df) {
  panel_df %>%
    dplyr::distinct(County, County_norm, Region) %>%
    dplyr::mutate(
      region_join_status = dplyr::if_else(Region == "Unmapped", "Unmapped region", "Joined")
    ) %>%
    dplyr::arrange(region_join_status, County)
}

build_quality_summary <- function(panel_df) {
  tibble::tibble(
    metric = c(
      "Rows in long panel",
      "Distinct counties",
      "Distinct constituencies",
      "Rows with missing voters",
      "Rows with non-positive voters",
      "Rows with missing region mapping"
    ),
    value = c(
      nrow(panel_df),
      dplyr::n_distinct(panel_df$County),
      dplyr::n_distinct(panel_df$Constituency),
      sum(is.na(panel_df$VOTERS)),
      sum(!is.na(panel_df$VOTERS) & panel_df$VOTERS <= 0),
      sum(panel_df$Region == "Unmapped", na.rm = TRUE)
    )
  )
}

build_ngcdf_dataset <- function(file_name, sheet_name) {
  raw_data <- readxl::read_excel(file_name, sheet = sheet_name)
  names(raw_data) <- make.names(names(raw_data), unique = TRUE)

  required <- c("County", "Constituency", "VOTERS")
  missing_required <- setdiff(required, names(raw_data))
  if (length(missing_required) > 0) {
    stop(sprintf("Missing required columns: %s", paste(missing_required, collapse = ", ")))
  }

  panel <- raw_data %>%
    to_long_allocations() %>%
    join_region() %>%
    build_need_adjusted() %>%
    dplyr::mutate(Constituency = as.character(Constituency))

  list(
    raw = raw_data,
    data = panel,
    years = sort(unique(panel$Year)),
    counties = sort(unique(panel$County)),
    regions = sort(unique(panel$Region)),
    quality_summary = build_quality_summary(panel),
    join_audit = build_join_audit(panel),
    indicator_dictionary = indicator_dictionary
  )
}

load_county_boundaries <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Boundary file not found: %s", path))
  }

  sf::st_read(path, quiet = TRUE) %>%
    dplyr::transmute(
      County = shapeName,
      County_norm = normalize_county_name(shapeName),
      geometry = geometry
    )
}

apply_filters <- function(df, filters) {
  out <- df %>%
    dplyr::filter(Year <= filters$year)

  if (!identical(filters$region, "All")) {
    out <- out %>% dplyr::filter(Region == filters$region)
  }
  if (!identical(filters$county, "All")) {
    out <- out %>% dplyr::filter(County == filters$county)
  }
  if (!identical(filters$constituency, "All")) {
    out <- out %>% dplyr::filter(Constituency == filters$constituency)
  }

  validate(need(nrow(out) > 0, "No data after filters. Adjust region/county/constituency selection."))
  out
}

compute_peer_benchmark <- function(df, filters) {
  peer_pool <- df %>% dplyr::filter(Year == filters$year)

  if (!identical(filters$region, "All")) {
    peer_pool <- peer_pool %>% dplyr::filter(Region == filters$region)
  }

  scope <- match.arg(filters$benchmark_level, c("Region", "County", "Constituency"))
  key_col <- dplyr::case_when(
    scope == "Region" ~ "Region",
    scope == "County" ~ "County",
    TRUE ~ "Constituency"
  )

  agg <- peer_pool %>%
    dplyr::group_by(peer_name = .data[[key_col]]) %>%
    dplyr::summarise(
      Allocation = sum(Allocation, na.rm = TRUE),
      VOTERS = sum(VOTERS, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Allocation_per_1000_Voters = dplyr::if_else(VOTERS > 0, (Allocation / VOTERS) * 1000, NA_real_)
    )

  alloc_total <- sum(agg$Allocation, na.rm = TRUE)
  voter_total <- sum(agg$VOTERS, na.rm = TRUE)
  expected <- if (voter_total > 0) alloc_total * (agg$VOTERS / voter_total) else rep(NA_real_, nrow(agg))

  agg %>%
    dplyr::mutate(
      expected_allocation = expected,
      Need_Adjusted_Ratio = dplyr::if_else(expected_allocation > 0, Allocation / expected_allocation, NA_real_),
      Percentile = dplyr::percent_rank(Need_Adjusted_Ratio) * 100
    ) %>%
    dplyr::arrange(dplyr::desc(Need_Adjusted_Ratio))
}
