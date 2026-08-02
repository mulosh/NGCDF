# NG-CDF Dashboard (Publication-Quality Build)

This Shiny dashboard analyzes NG-CDF allocations across all Kenya counties/constituencies and mapped regions, with boundary choropleths, per-capita and need-adjusted indicators, peer benchmarks, trend analysis, and uncertainty-aware reporting language.

## Contents

- `app.R`: Shiny entrypoint.
- `R/`: Modular data/metric/filter components.
- `data/kenya_counties.geojson`: County boundary file for choropleths.
- `data_dictionary.csv`: Indicator definitions, denominators, and quality notes.
- `scripts/refresh_data.R`: Reproducible data-refresh protocol.
- `scripts/performance_check.R`: National-scale performance checks.
- `tests/testthat/`: Automated tests for data processing and indicators.
- `PUBLICATION_REPORT.qmd`: Methods, limitations, uncertainty, provenance, and references.
- `usability_test_protocol.md` + `usability_decision_log.csv`: Policy-user test protocol and decision-impact log.

## Indicator policy

1. `Allocation`: annual fund values.
2. `Allocation_per_1000_Voters`: per-capita proxy.
3. `Need_Adjusted_Ratio`: observed allocation vs voter-share expected baseline.

These are descriptive indicators for equity monitoring and oversight. They do **not** establish causality.

## Geographic joins

- Join key: normalized county names (`County_norm`) from allocation data and GeoJSON boundaries.
- Join diagnostics are exposed in the **Data quality & methods** tab.
- Boundary provenance: geoBoundaries ADM1 (Kenya Counties), public domain.

## Reproducible deployment guide

1. Install R (>= 4.2), then run:
   - `install.packages(c("shiny","shinythemes","tidyverse","readxl","scales","DT","leaflet","sf","jsonlite","testthat"))`
2. Start the app from this folder:
   - `Rscript -e "shiny::runApp('.', host='0.0.0.0', port=3838)"`
3. Run tests:
   - `Rscript tests/testthat.R`
4. Run performance check:
   - `Rscript scripts/performance_check.R`

## Data refresh protocol

Run:

`Rscript scripts/refresh_data.R --input /path/to/new_workbook.xlsx --sheet NEW_NGCDF_DATA_28-JAN_2026`

This updates the workbook in-place, reruns tests, and reruns performance checks for publication readiness.
