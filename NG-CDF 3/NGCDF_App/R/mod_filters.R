mod_filters_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sliderInput(ns("year"), "Year (latest included):", min = 2014, max = 2026, value = 2026, step = 1),
    selectInput(ns("region"), "Region:", choices = "All", selected = "All"),
    selectInput(ns("county"), "County:", choices = "All", selected = "All"),
    selectizeInput(ns("constituency"), "Constituency:", choices = "All", selected = "All"),
    selectInput(
      ns("map_metric"),
      "Map metric:",
      choices = c("Allocation", "Allocation_per_1000_Voters"),
      selected = "Allocation_per_1000_Voters"
    ),
    selectInput(
      ns("benchmark_level"),
      "Benchmark level:",
      choices = c("Region", "County", "Constituency"),
      selected = "County"
    )
  )
}

mod_filters_server <- function(id, data_reactive) {
  moduleServer(id, function(input, output, session) {
    observe({
      d <- data_reactive()
      updateSliderInput(
        session,
        "year",
        min = min(d$Year, na.rm = TRUE),
        max = max(d$Year, na.rm = TRUE),
        value = max(d$Year, na.rm = TRUE)
      )
      updateSelectInput(session, "region", choices = c("All", sort(unique(d$Region))), selected = "All")
      updateSelectInput(session, "county", choices = c("All", sort(unique(d$County))), selected = "All")
      updateSelectizeInput(
        session,
        "constituency",
        choices = c("All", sort(unique(d$Constituency))),
        selected = "All",
        server = TRUE
      )
    })

    observeEvent(input$region, {
      d <- data_reactive()
      if (!identical(input$region, "All")) {
        d <- d %>% dplyr::filter(Region == input$region)
      }
      updateSelectInput(session, "county", choices = c("All", sort(unique(d$County))), selected = "All")
      updateSelectizeInput(
        session,
        "constituency",
        choices = c("All", sort(unique(d$Constituency))),
        selected = "All",
        server = TRUE
      )
    }, ignoreInit = TRUE)

    observeEvent(input$county, {
      d <- data_reactive()
      if (!identical(input$region, "All")) {
        d <- d %>% dplyr::filter(Region == input$region)
      }
      if (!identical(input$county, "All")) {
        d <- d %>% dplyr::filter(County == input$county)
      }
      updateSelectizeInput(
        session,
        "constituency",
        choices = c("All", sort(unique(d$Constituency))),
        selected = "All",
        server = TRUE
      )
    }, ignoreInit = TRUE)

    reactive({
      list(
        year = input$year,
        region = input$region,
        county = input$county,
        constituency = input$constituency,
        map_metric = input$map_metric,
        benchmark_level = input$benchmark_level
      )
    })
  })
}
