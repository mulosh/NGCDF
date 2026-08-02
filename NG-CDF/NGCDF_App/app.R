librarlibrary(shiny)
library(tidyverse)
library(readxl)
library(scales)
library(DT)
library(shinythemes)
library(leaflet)
library(forecast)
library(quarto)
library(ggfortify)

# --- DATA PREPARATION ---
# Ensure this file is in your working directory
file_name <- "NEW_NGCDF_DATA_28-JAN_2026.xlsx"

# Initial load
raw_data <- read_excel(file_name, sheet = "NEW_NGCDF_DATA_28-JAN_2026")
names(raw_data) <- make.names(names(raw_data), unique = TRUE)

western_counties <- c("Kakamega", "Bungoma", "Busia", "Vihiga")

cdf_clean <- raw_data %>%
  filter(County %in% western_counties) %>%
  pivot_longer(cols = starts_with("X20"), names_to = "Year", values_to = "Allocation") %>%
  mutate(Year = as.numeric(gsub("[^0-9]", "", Year)),
         Allocation = as.numeric(Allocation)) %>%
  filter(!is.na(Allocation))

# --- UI ---
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Western Region NG-CDF Impact Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("county_select", "Select County:", choices = western_counties),
      selectizeInput("const_search", "Search Constituency:", choices = NULL),
      sliderInput("year_slider", "Select Year:", 
                  min = min(cdf_clean$Year), max = max(cdf_clean$Year),
                  value = max(cdf_clean$Year), step = 1),
      hr(),
      downloadButton("downloadData", "Download CSV"),
      downloadButton("downloadReport", "Download PDF Report")
    ),
    mainPanel(
      fluidRow(
        column(4, wellPanel(h4("Total Budget (Year)"), h3(textOutput("total_budget")))),
        column(4, wellPanel(h4("Avg. Per Constituency"), h3(textOutput("avg_alloc")))),
        column(4, wellPanel(h4("Constituencies"), h3(textOutput("const_count"))))
      ),
      tabsetPanel(
        tabPanel("Historical Trends", plotOutput("trendPlot")),
        tabPanel("Regional Analysis", plotOutput("countyBarPlot"), plotOutput("shareDonut")),
        tabPanel("Clustering", plotOutput("clusterPlot")),
        tabPanel("Correlation", plotOutput("correlationPlot"), br(), strong(textOutput("correlationText"))),
        tabPanel("Interactive Map", leafletOutput("map"), plotOutput("mapTrend")),
        tabPanel("Forecasting", plotOutput("forecastPlot"), p(textOutput("forecastText"))),
        tabPanel("Full Dataset", DTOutput("summaryTable"))
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  # Update searchable constituency list based on county
  observe({
    consts <- cdf_clean %>% filter(County == input$county_select) %>% pull(Constituency) %>% unique()
    updateSelectizeInput(session, 'const_search', choices = c("All" = "", consts), server = TRUE)
  })
  
  # Reactive: Specific Year Data
  filtered_data <- reactive({
    d <- cdf_clean %>% filter(County == input$county_select, Year == input$year_slider)
    if (input$const_search != "") d <- d %>% filter(Constituency == input$const_search)
    return(d)
  })
  
  # Reactive: Multi-Year Data for Trends
  trend_data <- reactive({
    d <- cdf_clean %>% filter(County == input$county_select)
    if (input$const_search != "") d <- d %>% filter(Constituency == input$const_search)
    return(d)
  })
  
  # Summary Stats
  output$total_budget <- renderText({
    val <- sum(filtered_data()$Allocation, na.rm=TRUE)
    label_comma(prefix = "Ksh ")(val)
  })
  
  output$avg_alloc <- renderText({
    val <- mean(filtered_data()$Allocation, na.rm=TRUE)
    label_comma(prefix = "Ksh ")(val)
  })
  
  output$const_count <- renderText({
    n_distinct(filtered_data()$Constituency)
  })
  
  # Trend Plot
  output$trendPlot <- renderPlot({
    req(nrow(trend_data()) > 0)
    ggplot(trend_data(), aes(x = Year, y = Allocation, color = Constituency, group = Constituency)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      scale_y_continuous(labels = label_comma(prefix = "Ksh ")) +
      theme_minimal() +
      labs(title = "Funding Trajectory", subtitle = "Historical allocation trends")
  })
  
  # County Bar Plot
  output$countyBarPlot <- renderPlot({
    plot_data <- cdf_clean %>% filter(Year == input$year_slider) %>% 
      group_by(County) %>% summarise(Total = sum(Allocation, na.rm=TRUE))
    ggplot(plot_data, aes(x = reorder(County, -Total), y = Total, fill = County)) +
      geom_col(show.legend = FALSE) + 
      scale_y_continuous(labels = label_comma(prefix = "Ksh ")) + 
      theme_minimal() + labs(x="County", y="Total Allocation")
  })
  
  # Donut Chart
  output$shareDonut <- renderPlot({
    dat <- cdf_clean %>% filter(Year == input$year_slider) %>% 
      group_by(County) %>% summarise(Total = sum(Allocation, na.rm=TRUE)) %>%
      mutate(fraction = Total/sum(Total), ymax = cumsum(fraction), ymin = c(0, head(ymax, -1)))
    ggplot(dat, aes(ymax=ymax, ymin=ymin, xmax=4, xmin=3, fill=County)) + 
      geom_rect() + coord_polar(theta="y") + xlim(c(2,4)) + theme_void() + labs(title="Regional Budget Share")
  })
  
  # Clustering Plot
  output$clusterPlot <- renderPlot({
    c_data <- cdf_clean %>% filter(County == input$county_select) %>% 
      group_by(Constituency) %>% summarise(Mean_Alloc = mean(Allocation, na.rm=TRUE), .groups="drop")
    set.seed(123)
    c_data$Cluster <- as.factor(kmeans(scale(c_data$Mean_Alloc), centers=3)$cluster)
    ggplot(c_data, aes(x=reorder(Constituency, Mean_Alloc), y=Mean_Alloc, color=Cluster)) + 
      geom_point(size=4) + coord_flip() + theme_minimal() + labs(title="Funding Profile Clusters", x="Constituency")
  })
  
  # Correlation Analysis
  output$correlationPlot <- renderPlot({
    corr_df <- raw_data %>% filter(County == input$county_select) %>%
      select(Constituency, VOTERS, X2026.0) %>%
      rename(Voters_Count=VOTERS, Alloc_2026=X2026.0) %>%
      mutate(across(c(Voters_Count, Alloc_2026), as.numeric)) %>%
      filter(!is.na(Voters_Count), !is.na(Alloc_2026))
    
    validate(need(nrow(corr_df) > 2, "Insufficient data for correlation"))
    
    test <- cor.test(corr_df$Voters_Count, corr_df$Alloc_2026)
    
    ggplot(corr_df, aes(x=Voters_Count, y=Alloc_2026)) + 
      geom_point(color="steelblue", size=3) + 
      geom_smooth(method="lm", color="black", linetype="dashed") + 
      theme_minimal() +
      labs(title="Voters vs 2026 Allocation", 
           subtitle=paste("Pearson r:", round(test$estimate, 2), "| P-value:", round(test$p.value, 4)))
  })
  
  output$correlationText <- renderText({
    "Interpretation: A p-value < 0.05 indicates a statistically significant relationship between voter count and funding."
  })
  
  # Table
  output$summaryTable <- renderDT({ 
    datatable(filtered_data(), options = list(pageLength = 10)) %>% formatCurrency('Allocation', "Ksh ") 
  })
  
  # CSV Download
  output$downloadData <- downloadHandler(
    filename = function() { paste0("NGCDF_Data_", input$county_select, "_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(filtered_data(), file, row.names=FALSE) }
  )
  
  # Static Map (Centered on Western)
  output$map <- renderLeaflet({
    leaflet() %>% addTiles() %>% setView(lng = 34.7675, lat = 0.4907, zoom = 8)
  })
  
  # Forecasting
  output$forecastPlot <- renderPlot({
    dat <- trend_data() %>% group_by(Year) %>% summarise(Total = sum(Allocation))
    req(nrow(dat) > 3)
    ts_data <- ts(dat$Total, start=min(dat$Year), frequency=1)
    autoplot(forecast(auto.arima(ts_data), h=2)) + theme_minimal() + labs(title="2-Year Funding Forecast")
  })
  
  output$forecastText <- renderText({
    "ARIMA models project future funding based on historical trends. Note: Projections are estimates."
  })
}

# --- RUN APP ---
shinyApp(ui = ui, server = server)
