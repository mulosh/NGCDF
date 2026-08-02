library(shiny)
library(tidyverse)
library(readxl)
library(scales)
library(DT)
library(shinythemes)

# --- 1. DATA PREPARATION ---
file_name <- "NEW_NGCDF_DATA_28-JAN_2026.xlsx"
raw_data <- read_excel(file_name, sheet = "NEW_NGCDF_DATA_28-JAN_2026")
names(raw_data) <- make.names(names(raw_data), unique = TRUE)

western_counties <- c("Kakamega", "Bungoma", "Busia", "Vihiga")

cdf_clean <- raw_data %>%
  filter(County %in% western_counties) %>%
  pivot_longer(cols = starts_with("X20"), names_to = "Year", values_to = "Allocation") %>%
  mutate(Year = as.numeric(gsub("[^0-9]", "", Year)),
         Allocation = as.numeric(Allocation)) %>%
  filter(!is.na(Allocation))

# --- 2. USER INTERFACE ---
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Western Region NG-CDF Impact Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("county_select", "1. Select County:", choices = western_counties),
      
      selectizeInput("const_search", "2. Search Constituency:", 
                     choices = NULL, options = list(placeholder = 'Type to search...')),
      
      hr(),
      # NEW: Year Slider for Regional Analysis
      sliderInput("year_slider", "3. Select Year for Regional Analysis:",
                  min = min(cdf_clean$Year), 
                  max = max(cdf_clean$Year),
                  value = max(cdf_clean$Year),
                  step = 1, sep = ""),
      
      hr(),
      downloadButton("downloadData", "Download CSV Report", class = "btn-success")
    ),
    
    mainPanel(
      # Summary Stats Boxes
      fluidRow(
        column(4, wellPanel(style = "background: #e3f2fd; text-align: center; border-radius: 10px;",
                            h4("Total Budget (Selected Year)"),
                            h3(textOutput("total_budget")))),
        column(4, wellPanel(style = "background: #f1f8e9; text-align: center; border-radius: 10px;",
                            h4("Avg. Per Constituency"),
                            h3(textOutput("avg_alloc")))),
        column(4, wellPanel(style = "background: #fff3e0; text-align: center; border-radius: 10px;",
                            h4("Constituencies"),
                            h3(textOutput("const_count"))))
      ),
      
      tabsetPanel(
        tabPanel("Historical Trends", 
                 plotOutput("trendPlot", height = "450px")),
        
        tabPanel("Regional Analysis", 
                 p(style="margin-top:10px;", em("These graphs update based on the Slider in the sidebar.")),
                 fluidRow(
                   column(6, plotOutput("countyBarPlot")),
                   column(6, plotOutput("shareDonut"))
                 )),
        
        tabPanel("Full Dataset", DTOutput("summaryTable"))
      )
    )
  )
)

# --- 3. SERVER LOGIC ---
server <- function(input, output, session) {
  
  # Populate search choices
  updateSelectizeInput(session, 'const_search', 
                       choices = unique(cdf_clean$Constituency), server = TRUE)
  
  # Reactive Data for Trends & Table (Filters by County/Search)
  filtered_data <- reactive({
    d <- cdf_clean
    if (input$const_search != "") {
      d <- d %>% filter(Constituency == input$const_search)
    } else {
      d <- d %>% filter(County == input$county_select)
    }
    return(d)
  })
  
  # --- SUMMARY STATS (Linked to Slider) ---
  output$total_budget <- renderText({
    val <- cdf_clean %>% filter(Year == input$year_slider) %>% summarise(s = sum(Allocation, na.rm=T))
    label_comma(prefix = "Ksh ")(val$s)
  })
  
  output$avg_alloc <- renderText({
    val <- cdf_clean %>% filter(Year == input$year_slider) %>% summarise(s = mean(Allocation, na.rm=T))
    label_comma(prefix = "Ksh ")(val$s)
  })
  
  output$const_count <- renderText({
    length(unique(filtered_data()$Constituency))
  })
  
  # --- PLOTS ---
  
  # 1. Trend Plot (Fixed with linewidth)
  output$trendPlot <- renderPlot({
    req(nrow(filtered_data()) > 0)
    ggplot(filtered_data(), aes(x = Year, y = Allocation, color = Constituency)) +
      geom_line(linewidth = 1.2) + 
      geom_point(size = 3) +
      scale_y_continuous(labels = label_comma(prefix = "Ksh ")) +
      theme_minimal() + 
      labs(title = "Funding Trajectory", subtitle = "Historical allocation trends")
  })
  
  # 2. Bar Plot (Linked to Slider)
  output$countyBarPlot <- renderPlot({
    plot_data <- cdf_clean %>% 
      filter(Year == input$year_slider) %>% 
      group_by(County) %>%
      summarise(Total = sum(Allocation, na.rm = TRUE))
    
    validate(need(nrow(plot_data) > 0, "No data found for this year."))
    
    ggplot(plot_data, aes(x = reorder(County, -Total), y = Total, fill = County)) +
      geom_col(show.legend = FALSE) + 
      scale_y_continuous(labels = label_comma(prefix = "Ksh ")) +
      theme_minimal() + 
      labs(title = paste("Total Budget in", input$year_slider))
  })
  
  # 3. Donut Plot (Linked to Slider)
  output$shareDonut <- renderPlot({
    dat <- cdf_clean %>% 
      filter(Year == input$year_slider) %>% 
      group_by(County) %>% 
      summarise(Total = sum(Allocation, na.rm = TRUE)) %>%
      mutate(fraction = Total / sum(Total), 
             ymax = cumsum(fraction), 
             ymin = c(0, head(ymax, n = -1)))
    
    validate(need(nrow(dat) > 0, ""))
    
    ggplot(dat, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = County)) +
      geom_rect() + coord_polar(theta = "y") + xlim(c(2, 4)) + 
      theme_void() + labs(title = "Regional Share %")
  })
  
  output$summaryTable <- renderDT({ 
    datatable(filtered_data()) %>% formatCurrency('Allocation', "Ksh ") 
  })
  
  output$downloadData <- downloadHandler(
    filename = function() { paste0("NGCDF_Analysis_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(filtered_data(), file, row.names = FALSE) }
  )
}

# --- 4. RUN ---
shinyApp(ui, server)