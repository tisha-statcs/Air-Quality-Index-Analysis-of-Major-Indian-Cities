library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)

city_day <- read.csv("city_day_clean.csv")
city_hour <- read.csv("city_hour_clean.csv")
station_day <- read.csv("station_day_clean.csv")
station_hour <- read.csv("station_hour_clean.csv")

#Convert Month + Year → Date 
city_day <- city_day %>%
  mutate(
    Month_Num = match(Month, month.name),
    Date = as.Date(paste(Year, Month_Num, "01", sep = "-"))
  )

#early average PM2.5 per city
yearly_pm25 <- city_day %>%
  group_by(Year, City) %>%
  summarise(Avg_PM25 = mean(PM2.5, na.rm = TRUE), .groups = "drop")

#Plot 
ggplot(yearly_pm25, aes(x = Year, y = Avg_PM25, color = City, group = City)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  geom_smooth(se = FALSE, linetype = "dashed", linewidth = 0.8) +
  scale_x_continuous(breaks = seq(min(yearly_pm25$Year), max(yearly_pm25$Year), by = 1)) +  # Only whole years
  theme_minimal() +
  labs(
    title = "Yearly Average PM2.5 Across Cities (2015–2024)",
    x = "Year",
    y = "PM2.5 (µg/m³)"
  )

# Which month has the worst pollution? 
monthly_trend <- city_day %>%
  mutate(Month = factor(Month, levels = month.name)) %>%
  group_by(Month, City) %>%
  summarise(Avg_PM25 = mean(PM2.5, na.rm = TRUE), .groups = "drop")

ggplot(monthly_trend, aes(x = Month, y = Avg_PM25, color = City, group = City)) +
  geom_line(size = 1.2) +
  theme_minimal() +
  labs(title = "Monthly Average PM2.5 Across Cities",
       x = "Month", y = "PM2.5 (µg/m³)")


#correlation
pollutants <- city_day %>%
  select(PM2.5, PM10, NO, NO2, NOx, NH3, CO, SO2, O3) %>%
  na.omit()

corr_matrix <- round(cor(pollutants), 2)
melted_corr <- melt(corr_matrix)

ggplot(melted_corr, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = value), size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), name = "Correlation") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    panel.grid = element_blank()
  ) +
  labs(
    title = "Correlation Heatmap of Pollutants",
    x = NULL,
    y = NULL
  )

