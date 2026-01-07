library(tidyverse) 
library(lubridate) 

AQI_BUCKET_LEVELS <- c("Good", 
                       "Satisfactory", 
                       "Moderate", 
                       "Poor", 
                       "Very Poor", 
                       "Severe")

# Force Datetime as a character string 
city_day_raw <- read_csv(
  "city_day.csv",
  col_types = cols(Datetime = col_character())
)

city_day_clean <- city_day_raw %>%
  # Convert Datetime string to Date object
  mutate(Datetime = as.Date(Datetime, format = "%Y-%m-%d")) %>%
  
  # Extract time components
  mutate(
    Year = year(Datetime),
    Month = month(Datetime, label = TRUE, abbr = FALSE),
    DayOfWeek = wday(Datetime, label = TRUE, abbr = FALSE)
  ) %>%
  relocate(Year, Month, DayOfWeek, .after = Datetime) %>%
  
  # Convert AQI_Bucket to an ordered factor
  mutate(AQI_Bucket = factor(AQI_Bucket, 
                             levels = AQI_BUCKET_LEVELS, 
                             ordered = TRUE)) %>%
  
  # Group by city to fill NAs
  group_by(City) %>%
  fill(PM2.5:Xylene, .direction = "downup") %>%
  ungroup() %>%
  
  
  select(-Datetime)

# Save the cleaned data
write_csv(city_day_clean, "city_day_clean.csv")
print(head(city_day_clean))

# Datetime to be read as a character string
city_hour_raw <- read_csv(
  "city_hour.csv",
  col_types = cols(Datetime = col_character())
)

city_hour_clean <- city_hour_raw %>%
  # convert Datetime string to POSIXct using the exact format
  mutate(Datetime = as.POSIXct(Datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
  
  # Extract time components
  mutate(
    Date = as.Date(Datetime),
    Time = format(Datetime, "%H:%M:%S"), # Add Time column
    Hour = hour(Datetime)
  ) %>%
  relocate(Date, Time, Hour, .after = Datetime) %>%
  
  # Convert AQI_Bucket to an ordered factor
  mutate(AQI_Bucket = factor(AQI_Bucket, 
                             levels = AQI_BUCKET_LEVELS, 
                             ordered = TRUE)) %>%
  
  # Group by city to fill NAs
  group_by(City) %>%
  fill(PM2.5:Xylene, .direction = "downup") %>%
  ungroup() %>%
  
  
  select(-Datetime)


write_csv(city_hour_clean, "city_hour_clean.csv")

print(head(city_hour_clean))


# Datetime to be read as a character string first
station_day_raw <- read_csv(
  "station_day.csv",
  col_types = cols(Datetime = col_character())
)

station_day_clean <- station_day_raw %>%
  # Convert Datetime string to Date object
  mutate(Datetime = as.Date(Datetime, format = "%Y-%m-%d")) %>%
  
  # Extract time components
  mutate(
    Year = year(Datetime),
    Month = month(Datetime, label = TRUE, abbr = FALSE),
    DayOfWeek = wday(Datetime, label = TRUE, abbr = FALSE)
  ) %>%
  relocate(Year, Month, DayOfWeek, .after = Datetime) %>%
  
  # Convert AQI_Bucket to an ordered factor
  mutate(AQI_Bucket = factor(AQI_Bucket, 
                             levels = AQI_BUCKET_LEVELS, 
                             ordered = TRUE)) %>%
  
  # Group by City AND Station to fill NAs
  group_by(City, Station) %>%
  fill(PM2.5:Xylene, .direction = "downup") %>%
  ungroup() %>%
  
  
  select(-Datetime)

# Save the cleaned data
write_csv(station_day_clean, "station_day_clean.csv")
print(head(station_day_clean))


# Datetime to be read as a character string first
station_hour_raw <- read_csv(
  "station_hour.csv",
  col_types = cols(Datetime = col_character())
)

station_hour_clean <- station_hour_raw %>%
  # convert Datetime string to POSIXct using the exact format
  mutate(Datetime = as.POSIXct(Datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
  
  # Extract time components
  mutate(
    Date = as.Date(Datetime),
    Time = format(Datetime, "%H:%M:%S"), # Add Time column
    Hour = hour(Datetime)
  ) %>%
  relocate(Date, Time, Hour, .after = Datetime) %>%
  
  # Convert AQI_Bucket to an ordered factor
  mutate(AQI_Bucket = factor(AQI_Bucket, 
                             levels = AQI_BUCKET_LEVELS, 
                             ordered = TRUE)) %>%
  
  # Group by City AND Station
  group_by(City, Station) %>%
  fill(PM2.5:Xylene, .direction = "downup") %>%
  ungroup() %>%
  
  
  select(-Datetime)

# Save the cleaned data
write_csv(station_hour_clean, "station_hour_clean.csv")
print(head(station_hour_clean))
