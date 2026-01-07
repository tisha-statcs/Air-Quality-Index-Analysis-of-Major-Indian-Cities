library(shiny)
library(ggplot2)
library(dplyr)
library(ggcorrplot)

parse_date_yyyy_mm_dd <- function(date_string) {
  if (is.na(date_string) || date_string == "") {
    return(NA)
  }
  parts <- strsplit(date_string, "-")[[1]]
  if (length(parts) != 3) {
    return(NA)
  }
  year <- as.numeric(parts[1])
  month <- as.numeric(parts[2])
  day <- as.numeric(parts[3])
  if (is.na(year) || is.na(month) || is.na(day)) {
    return(NA)
  }
  date_num <- year * 10000 + month * 100 + day
  return(date_num)
}

tryCatch({
  city_hour_raw <- read.csv("city_hour_clean.csv")
  station_day_processed <- read.csv("station_day_clean.csv")
}, error = function(e) {
  stop("FATAL ERROR: Could not load data files. \nMake sure 'city_hour_clean.csv' and 'station_day_clean.csv' are in the same folder as your app.R file. \nOriginal error: ", e$message)
})

city_hour_raw$DateNum <- sapply(city_hour_raw$Date, parse_date_yyyy_mm_dd)
city_day_processed <- city_hour_raw %>%
  group_by(City, DateNum) %>%
  summarise(
    Year = first(as.numeric(substr(Date, 1, 4))),
    Month = first(as.numeric(substr(Date, 6, 7))),
    PM2.5 = mean(PM2.5, na.rm = TRUE),
    PM10 = mean(PM10, na.rm = TRUE),
    NO = mean(NO, na.rm = TRUE),
    NO2 = mean(NO2, na.rm = TRUE),
    NOx = mean(NOx, na.rm = TRUE),
    NH3 = mean(NH3, na.rm = TRUE),
    CO = mean(CO, na.rm = TRUE),
    SO2 = mean(SO2, na.rm = TRUE),
    O3 = mean(O3, na.rm = TRUE),
    Benzene = mean(Benzene, na.rm = TRUE),
    Toluene = mean(Toluene, na.rm = TRUE),
    Xylene = mean(Xylene, na.rm = TRUE),
    AQI = mean(AQI, na.rm = TRUE),
    AQI_Bucket = first(AQI_Bucket),
    .groups = 'drop'
  )

city_year_processed <- city_day_processed %>%
  group_by(City, Year) %>%
  summarise(
    PM2.5 = mean(PM2.5, na.rm = TRUE),
    PM10 = mean(PM10, na.rm = TRUE),
    NO = mean(NO, na.rm = TRUE),
    NO2 = mean(NO2, na.rm = TRUE),
    NOx = mean(NOx, na.rm = TRUE),
    NH3 = mean(NH3, na.rm = TRUE),
    CO = mean(CO, na.rm = TRUE),
    SO2 = mean(SO2, na.rm = TRUE),
    O3 = mean(O3, na.rm = TRUE),
    Benzene = mean(Benzene, na.rm = TRUE),
    Toluene = mean(Toluene, na.rm = TRUE),
    Xylene = mean(Xylene, na.rm = TRUE),
    AQI = mean(AQI, na.rm = TRUE),
    .groups = 'drop'
  )

city_month_processed <- city_day_processed %>%
  group_by(City, Year, Month) %>%
  summarise(
    PM2.5 = mean(PM2.5, na.rm = TRUE),
    PM10 = mean(PM10, na.rm = TRUE),
    NO = mean(NO, na.rm = TRUE),
    NO2 = mean(NO2, na.rm = TRUE),
    NOx = mean(NOx, na.rm = TRUE),
    NH3 = mean(NH3, na.rm = TRUE),
    CO = mean(CO, na.rm = TRUE),
    SO2 = mean(SO2, na.rm = TRUE),
    O3 = mean(O3, na.rm = TRUE),
    Benzene = mean(Benzene, na.rm = TRUE),
    Toluene = mean(Toluene, na.rm = TRUE),
    Xylene = mean(Xylene, na.rm = TRUE),
    AQI = mean(AQI, na.rm = TRUE),
    .groups = 'drop'
  )

city_month_avg_all_years <- city_month_processed %>%
  group_by(City, Month) %>%
  summarise(
    PM2.5 = mean(PM2.5, na.rm = TRUE),
    PM10 = mean(PM10, na.rm = TRUE),
    NO = mean(NO, na.rm = TRUE),
    NO2 = mean(NO2, na.rm = TRUE),
    NOx = mean(NOx, na.rm = TRUE),
    NH3 = mean(NH3, na.rm = TRUE),
    CO = mean(CO, na.rm = TRUE),
    SO2 = mean(SO2, na.rm = TRUE),
    O3 = mean(O3, na.rm = TRUE),
    Benzene = mean(Benzene, na.rm = TRUE),
    Toluene = mean(Toluene, na.rm = TRUE),
    Xylene = mean(Xylene, na.rm = TRUE),
    AQI = mean(AQI, na.rm = TRUE),
    .groups = 'drop'
  )

all_city_choices_list <- unique(na.omit(city_day_processed$City))
all_city_choices_with_all <- c("All Cities", all_city_choices_list)
min_date_real_val <- as.Date(as.character(min(city_day_processed$DateNum, na.rm = TRUE)), format="%Y%m%d")
max_date_real_val <- as.Date(as.character(max(city_day_processed$DateNum, na.rm = TRUE)), format="%Y%m%d")
min_year_val <- min(city_year_processed$Year, na.rm = TRUE)
max_year_val <- max(city_year_processed$Year, na.rm = TRUE)
all_year_choices <- seq(min_year_val, max_year_val)


ui <- navbarPage("Indian Air Quality Analysis",
                 tabPanel("Monthly Trends (RQ 1)",
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("city_rq1", "Select City(s):",
                                          choices = all_city_choices_list,
                                          multiple = TRUE,
                                          selected = all_city_choices_list[1]),
                              selectInput("year_rq1", "Select Year(s):",
                                          choices = all_year_choices,
                                          multiple = TRUE,
                                          selected = max_year_val),
                              selectInput("pollutant_rq1", "Select Pollutant:",
                                          choices = c("PM2.5", "PM10", "NO2", "O3", "CO", "SO2", "AQI")),
                              checkboxInput("show_avg_rq1", "Show All-Year Average Line", value = FALSE)
                            ),
                            mainPanel(
                              plotOutput("city_trends_plot")
                            )
                          )
                 ),
                 
                 tabPanel("Diurnal Patterns (RQ 2)",
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("city_rq2", "Select City:", choices = all_city_choices_list),
                              selectInput("pollutant_rq2", "Select Pollutant:",
                                          choices = c("PM2.5", "PM10", "NO2", "O3", "CO", "SO2"))
                            ),
                            mainPanel(
                              plotOutput("diurnal_plot")
                            )
                          )
                 ),
                 
                 
                 tabPanel("Toxic Compounds (RQ 3)",
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("x_axis_rq4", "Select X-Axis:",
                                          choices = c("CO", "NOx", "PM2.5"), selected = "CO"),
                              selectInput("y_axis_rq4", "Select Y-Axis:",
                                          choices = c("Benzene", "Toluene", "Xylene"), selected = "Benzene"),
                              selectInput("city_rq4", "Select City (or All):", choices = all_city_choices_with_all)
                            ),
                            mainPanel(
                              plotOutput("toxic_plot")
                            )
                          )
                 ),
                 
                 tabPanel("AQI Evolution (RQ 4)",
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("city_rq5", "Select City:", choices = all_city_choices_list)
                            ),
                            mainPanel(
                              plotOutput("aqi_evolution_plot")
                            )
                          )
                 ),
                 
                 tabPanel("About",
                          verbatimTextOutput("about_text")
                 )
)


server <- function(input, output, session) {
  
  city_day_data <- reactive({
    return(city_day_processed)
  })
  
  city_year_data <- reactive({
    return(city_year_processed)
  })
  
  city_month_data <- reactive({
    return(city_month_processed)
  })
  
  city_month_avg_data <- reactive({
    return(city_month_avg_all_years)
  })
  
  station_day_data <- reactive({
    return(station_day_processed)
  })
  
  city_hour_data <- reactive({
    return(city_hour_raw)
  })
  
  
  output$city_trends_plot <- renderPlot({
    city_month <- city_month_data()
    city_month_avg <- city_month_avg_data()
    
    validate(
      need(input$city_rq1, "Please select at least one city."),
      need(
        length(input$year_rq1) > 0 || input$show_avg_rq1 == TRUE,
        "Please select at least one year and/or check 'Show All-Year Average'."
      )
    )
    
    selected_years <- as.character(input$year_rq1)
    
    year_linetypes <- rep(c("solid", "longdash", "dotted", "dotdash", "twodash"), length.out = length(selected_years))
    names(year_linetypes) <- selected_years
    
    year_shapes <- rep(c(16, 17, 18, 15, 0, 1, 2), length.out = length(selected_years))
    names(year_shapes) <- selected_years
    
    if (input$show_avg_rq1) {
      year_linetypes["All-Year Average"] <- "dashed"
      year_shapes["All-Year Average"] <- 4
    }
    
    
    plot_title <- paste("Monthly Average", input$pollutant_rq1, "Trends")
    
    base_plot <- ggplot(mapping = aes(x = Month, y = .data[[input$pollutant_rq1]])) +
      labs(title = plot_title,
           x = "Month",
           y = paste("Monthly Average", input$pollutant_rq1),
           color = "City", linetype = "Year / Trend", shape = "Year / Trend") +
      scale_x_continuous(breaks = seq(1, 12, 1)) +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    if (length(input$year_rq1) > 0) {
      filtered_data <- city_month %>%
        filter(City %in% input$city_rq1 &
                 Year %in% as.numeric(input$year_rq1))
      
      if (nrow(filtered_data) > 0) {
        base_plot <- base_plot +
          geom_line(data = filtered_data,
                    aes(color = City,
                        linetype = as.factor(Year),
                        group = interaction(City, Year)),
                    size = 1.2) +
          geom_point(data = filtered_data,
                     aes(color = City,
                         shape = as.factor(Year),
                         group = interaction(City, Year)),
                     size = 2.5)
      }
    }
    
    if (input$show_avg_rq1) {
      avg_data <- city_month_avg %>%
        filter(City %in% input$city_rq1)
      
      if (nrow(avg_data) > 0) {
        
        base_plot <- base_plot +
          geom_line(data = avg_data,
                    aes(color = City,
                        group = City,
                        linetype = "All-Year Average"),
                    size = 1.5) +
          geom_point(data = avg_data,
                     aes(color = City,
                         group = City,
                         shape = "All-Year Average"),
                     size = 3)
      }
    }
    
    if (length(base_plot$layers) == 0) {
      return(
        ggplot() +
          labs(title = "No data available for selected city/year combination(s)") +
          theme_minimal()
      )
    }
    
    base_plot <- base_plot +
      scale_linetype_manual(values = year_linetypes) +
      scale_shape_manual(values = year_shapes)
    
    base_plot
  })
  
  output$diurnal_plot <- renderPlot({
    city_hour <- city_hour_data()
    
    diurnal_data <- city_hour %>%
      filter(City == input$city_rq2) %>%
      group_by(Hour) %>%
      summarise(Avg_Pollutant = mean(.data[[input$pollutant_rq2]], na.rm = TRUE), .groups = 'drop')
    
    ggplot(diurnal_data, aes(x = Hour, y = Avg_Pollutant)) +
      geom_line(color = "red", size = 1.5) +
      geom_point(color = "red", size = 3) +
      labs(title = paste("Average Diurnal Pattern for", input$pollutant_rq2, "in", input$city_rq2),
           x = "Hour of the Day (0-23)",
           y = paste("Average", input$pollutant_rq2)) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      theme_minimal()
  })
  
  
  output$toxic_plot <- renderPlot({
    city_month <- city_month_data()
    
    if(input$city_rq4 == "All Cities") {
      plot_data <- city_month
    } else {
      plot_data <- city_month %>% filter(City == input$city_rq4)
    }
    
    ggplot(plot_data, aes(x = .data[[input$x_axis_rq4]], y = .data[[input$y_axis_rq4]])) +
      geom_point(aes(color = City), alpha = 0.5) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(title = paste("Monthly Average", input$y_axis_rq4, "vs.", input$x_axis_rq4),
           x = input$x_axis_rq4, y = input$y_axis_rq4) +
      theme_minimal()
  })
  
  output$aqi_evolution_plot <- renderPlot({
    city_day <- city_day_data()
    
    aqi_data <- city_day %>%
      filter(City == input$city_rq5) %>%
      group_by(Year, AQI_Bucket) %>%
      summarise(Count = n(), .groups = 'drop') %>%
      filter(!is.na(AQI_Bucket))
    
    aqi_levels <- c("Good", "Satisfactory", "Moderate", "Poor", "Very Poor", "Severe")
    aqi_data$AQI_Bucket <- factor(aqi_data$AQI_Bucket, levels = aqi_levels)
    
    ggplot(aqi_data, aes(x = as.factor(Year), y = Count, fill = AQI_Bucket)) +
      geom_bar(stat = "identity", position = "fill") +
      scale_y_continuous(labels = scales::percent) +
      labs(title = paste("Evolution of AQI Categories in", input$city_rq5),
           x = "Year", y = "Percentage of Days") +
      scale_fill_brewer(palette = "RdYlGn", direction = -1) +
      theme_minimal()
  })
  
  
  output$about_text <- renderText({
    output$about_text <- renderText({
      "About: Dataset Information and Methodology\n
      --------------------------------------------------\n
      I. DATASET INFORMATION
      --------------------------------------------------\n
      This app analyzes air quality data from major Indian cities.
      
      Data Source: Indian Cities AQI (2015 - 2024) Kaggle
      Data Link: https://www.kaggle.com/datasets/ankushpanday1/air-quality-data-in-india-2015-2024
      Date Range: [e.g., 2015 - 2025] \n
      --------------------------------------------------\n
      II. METHODOLOGY
      --------------------------------------------------\n
      1. Data Pre-processing:
          - Raw hourly data, Daily, Station_Daily and Station-monthly datasets were loaded from the CSV files.
          - Date columns were parsed into a consistent numeric format.
          - Hourly data was aggregated into daily, monthly, and yearly averages
            to facilitate different levels of analysis.
      
      2. Exploratory Data Analysis (EDA):
          The analysis is structured around the 5 key research questions (RQs)
          presented in the application tabs:
      
          - (RQ 1) Monthly Trends: Comparing seasonal pollutant trends over time.
          - (RQ 2) Diurnal Patterns: Analyzing the average 24-hour pollution cycle.
          - (RQ 3) Toxic Compounds: Investigating links between BTX and traffic pollutants.
          - (RQ 4) AQI Evolution: Tracking changes in AQI categories over the years.\n
      --------------------------------------------------\n
      III. TOOLS USED
      --------------------------------------------------\n
      - R (Language for Statistical Computing)
      - Key Packages: shiny, ggplot2, dplyr
      "
    })
  })
}

shinyApp(ui = ui, server = server)