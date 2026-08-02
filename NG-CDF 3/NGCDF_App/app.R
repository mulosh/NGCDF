suppressPackageStartupMessages({
  library(shiny)
  library(shinythemes)
  library(tidyverse)
  library(readxl)
  library(scales)
  library(DT)
  library(leaflet)
  library(sf)
  library(jsonlite)
})

source("R/config.R")
source("R/data_prep.R")
source("R/mod_filters.R")

data_bundle <- build_ngcdf_dataset(
  file_name = "NEW_NGCDF_DATA_28-JAN_2026.xlsx",
  sheet_name = "NEW_NGCDF_DATA_28-JAN_2026"
)
county_boundaries <- load_county_boundaries("data/kenya_counties.geojson")

ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Kenya NG-CDF Allocation Dashboard (Publication Build)"),
  sidebarLayout(
    sidebarPanel(
      mod_filters_ui("filters"),
      hr(),
      downloadButton("downloadData", "Download filtered dataset"),
      downloadButton("downloadMetadata", "Download metadata JSON"),
      width = 3
    ),
    mainPanel(
      fluidRow(
        column(4, wellPanel(h4("Total allocation"), h3(textOutput("total_budget")))),
        column(4, wellPanel(h4("Median per constituency"), h3(textOutput("median_alloc")))),
        column(4, wellPanel(h4("Records in view"), h3(textOutput("record_count"))))
      ),
      tabsetPanel(
        tabPanel(
          "Time trends",
          plotOutput("trendPlot", height = 430),
          br(),
          verbatimTextOutput("uncertaintyText")
        ),
        tabPanel(
          "Boundary choropleth",
          leafletOutput("choroplethMap", height = 550)
        ),
        tabPanel(
          "Peer benchmarks",
          plotOutput("peerPlot", height = 500),
          DTOutput("peerTable")
        ),
        tabPanel(
          "Data quality & methods",
          h4("Indicator definitions"),
          DTOutput("indicatorTable"),
          h4("Data-quality diagnostics"),
          DTOutput("qualityTable"),
          h4("Geographic join diagnostics"),
          DTOutput("joinAuditTable")
        ),
        tabPanel("Dataset view", DTOutput("summaryTable"))
      )
    )
  )
)

server <- function(input, output, session) {
  filters <- mod_filters_server("filters", data_reactive = reactive(data_bundle$data))

  filtered_data <- reactive({
    apply_filters(data_bundle$data, filters())
  })

  output$total_budget <- renderText({
    val <- sum(filtered_data()$Allocation, na.rm = TRUE)
    label_comma(prefix = "Ksh ")(val)
  })

  output$median_alloc <- renderText({
    val <- median(filtered_data()$Allocation, na.rm = TRUE)
    label_comma(prefix = "Ksh ")(val)
  })

  output$record_count <- renderText({
    format(nrow(filtered_data()), big.mark = ",")
  })

  output$trendPlot <- renderPlot({
    trend_df <- filtered_data() %>%
      group_by(Year) %>%
      summarise(Total_Allocation = sum(Allocation, na.rm = TRUE), .groups = "drop")

    validate(need(nrow(trend_df) > 1, "Select a broader scope to display trends."))

    ggplot(trend_df, aes(x = Year, y = Total_Allocation)) +
      geom_line(linewidth = 1.1, color = "#1f78b4") +
      geom_point(size = 2.3, color = "#0b3954") +
      geom_smooth(method = "loess", se = TRUE, color = "#6a4c93", fill = "#d6c7ff", alpha = 0.35) +
      scale_y_continuous(labels = label_comma(prefix = "Ksh ")) +
      scale_x_continuous(breaks = pretty(trend_df$Year, n = 7)) +
      labs(
        title = "Allocation trends over time",
        subtitle = "Ribbon shows model-based uncertainty band around smoothed trend (descriptive, not causal).",
        x = "Financial year",
        y = "Total allocation"
      ) +
      theme_minimal(base_size = 13)
  })

  output$uncertaintyText <- renderText({
    corr_df <- filtered_data() %>% filter(!is.na(VOTERS), VOTERS > 0, !is.na(Allocation))
    if (nrow(corr_df) < 4) {
      return("Insufficient records for uncertainty quantification in allocation-voter association.")
    }
    test <- cor.test(corr_df$VOTERS, corr_df$Allocation)
    sprintf(
      paste(
        "Association only (no causal inference): Pearson r = %.3f, 95%% CI [%.3f, %.3f], p-value = %.4f.",
        "Observed relationships can reflect policy rules, reporting artifacts, and omitted factors."
      ),
      unname(test$estimate),
      test$conf.int[1],
      test$conf.int[2],
      test$p.value
    )
  })

  output$choroplethMap <- renderLeaflet({
    yearly <- filtered_data() %>%
      filter(Year == filters()$year) %>%
      group_by(County_norm) %>%
      summarise(
        Allocation = sum(Allocation, na.rm = TRUE),
        VOTERS = sum(VOTERS, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        Allocation_per_1000_Voters = if_else(VOTERS > 0, (Allocation / VOTERS) * 1000, NA_real_)
      )

    map_df <- county_boundaries %>%
      left_join(yearly, by = "County_norm")

    metric <- filters()$map_metric
    values <- map_df[[metric]]
    validate(need(any(!is.na(values)), "No county values available for the selected map metric and filters."))
    pal <- colorBin("YlOrRd", domain = values, bins = 6, na.color = "#f0f0f0")

    label_fmt <- function(x) {
      ifelse(is.na(x), "N/A", label_comma(prefix = "Ksh ")(x))
    }

    leaflet(map_df) %>%
      addProviderTiles("CartoDB.Positron") %>%
      addPolygons(
        fillColor = ~pal(.data[[metric]]),
        fillOpacity = 0.85,
        color = "#4d4d4d",
        weight = 0.7,
        smoothFactor = 0.5,
        label = ~sprintf(
          "%s<br/>Allocation: %s<br/>Per 1,000 voters: %s",
          County,
          label_fmt(Allocation),
          label_fmt(Allocation_per_1000_Voters)
        ) %>% lapply(htmltools::HTML),
        highlightOptions = highlightOptions(weight = 2, color = "#111", bringToFront = TRUE)
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = values,
        title = gsub("_", " ", metric),
        opacity = 0.9
      )
  })

  output$peerPlot <- renderPlot({
    benchmark <- compute_peer_benchmark(data_bundle$data, filters())
    validate(need(nrow(benchmark) > 0, "No benchmarkable peers for this filter set."))

    top10 <- benchmark %>%
      arrange(desc(Need_Adjusted_Ratio)) %>%
      slice_head(n = 10)

    ggplot(top10, aes(x = reorder(peer_name, Need_Adjusted_Ratio), y = Need_Adjusted_Ratio)) +
      geom_col(fill = "#2a9d8f", alpha = 0.9) +
      geom_hline(yintercept = 1, linetype = "dashed", color = "#b22222") +
      coord_flip() +
      labs(
        title = "Peer benchmark (top 10 by need-adjusted ratio)",
        subtitle = "Ratio > 1 means allocation is above voter-share expected baseline for selected year.",
        x = NULL,
        y = "Need-adjusted ratio"
      ) +
      theme_minimal(base_size = 12)
  })

  output$peerTable <- renderDT({
    benchmark <- compute_peer_benchmark(data_bundle$data, filters()) %>%
      mutate(
        Allocation = label_comma(prefix = "Ksh ")(Allocation),
        Allocation_per_1000_Voters = round(Allocation_per_1000_Voters, 2),
        Need_Adjusted_Ratio = round(Need_Adjusted_Ratio, 3),
        Percentile = round(Percentile, 1)
      )
    datatable(benchmark, options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })

  output$indicatorTable <- renderDT({
    datatable(
      data_bundle$indicator_dictionary,
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$qualityTable <- renderDT({
    datatable(data_bundle$quality_summary, options = list(dom = "t"), rownames = FALSE)
  })

  output$joinAuditTable <- renderDT({
    boundary_keys <- county_boundaries %>%
      sf::st_drop_geometry() %>%
      dplyr::distinct(County_norm)

    join_audit <- data_bundle$data %>%
      dplyr::distinct(County, County_norm, Region) %>%
      dplyr::left_join(boundary_keys, by = "County_norm", suffix = c("", "_boundary")) %>%
      dplyr::mutate(
        region_join_status = dplyr::if_else(Region == "Unmapped", "Unmapped region", "Joined"),
        boundary_join_status = dplyr::if_else(!is.na(County_norm_boundary), "Joined", "Boundary missing")
      ) %>%
      dplyr::select(County, Region, region_join_status, boundary_join_status) %>%
      dplyr::arrange(boundary_join_status, region_join_status, County)

    datatable(join_audit, options = list(dom = "t"), rownames = FALSE)
  })

  output$summaryTable <- renderDT({
    datatable(
      filtered_data() %>%
        mutate(
          Allocation = round(Allocation, 2),
          Allocation_per_1000_Voters = round(Allocation_per_1000_Voters, 2),
          Need_Adjusted_Ratio = round(Need_Adjusted_Ratio, 3)
        ),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$downloadData <- downloadHandler(
    filename = function() {
      paste0("ngcdf_filtered_extract_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )

  output$downloadMetadata <- downloadHandler(
    filename = function() {
      paste0("ngcdf_extract_metadata_", Sys.Date(), ".json")
    },
    content = function(file) {
      payload <- list(
        generated_at = as.character(Sys.time()),
        filters = filters(),
        indicators = data_bundle$indicator_dictionary
      )
      write_json(payload, file, pretty = TRUE, auto_unbox = TRUE, na = "null")
    }
  )
}

shinyApp(ui = ui, server = server)
