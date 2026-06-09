library(tidyverse)

data <- read_csv('hotel_bookings.csv')

first_date <- min(data$checkin_date)
last_date <- max(data$checkout_date) - 1
date_list <- seq(first_date, last_date, by = "day")
df_dates <- as.data.frame(date_list)

df <- data %>% 
    filter(is_canceled == 0) 

solution <- df_dates %>% left_join(
    df,
    by = join_by(between(date_list, checkin_date, checkout_date, bounds='(]'))
) %>% 
    mutate(period = lubridate::floor_date(date_list, unit = "month")) %>% 
    group_by(date_list, period) %>% 
    summarise(
        occupancy = n(),
        rooms_available = 200
    ) %>%
    group_by(period) %>% 
    summarise(
        occupancy = sum(occupancy),
        rooms_available = sum(rooms_available),
        occupancy_rate = floor(occupancy / rooms_available * 100.)
    ) %>% 
    arrange(period) %>% 
    filter(period == as.Date('2016-07-01')) %>% 
    select(occupancy_rate)
solution$occupancy_rate
