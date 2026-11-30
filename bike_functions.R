#* Basic function script file (ability to create new data-frame)
#* 
#* 
#* 
#* 
#* 
#* 
#* #' @description
#' Function generating station inventories and bike availability
#' based on start & end-time pairs in the raw_bike data frame
#' @param data data frame, consisting of start_station,
#' end_station, start_time, end_time
#' @param window_start character, a ymd_hms structured time in character quotes
#' @param window_end character, a ymd_hms structured time in character quotes
#'
#' 
#' @return data frame with origin, destination, hour, observed rate, 
#' availability, rate
#' estimate_arrival_rates <- function(bike_df, window_start, window_end) {


# convert window_start & window_end to a full number of days
# NB: check that 24H separation condition is observed 
days <- as.numeric(difftime(window_end, window_start, 
                            units = "days")) 

total_hours <- as.numeric(difftime(window_end, window_start, 
                                   units = "hours"))
remainder_point <- (total_hours %% 24)

total_seconds <- as.numeric(difftime(window_end, window_start, 
                                     units = "secs"))
# building the individual columns
# origin - df of all start_stations w/times and inventory changes
origin <- bike_df %>%
  mutate(station = as.character(start_station),
         time = start_time,
         inventory_change = -1,
         event_type = "C") %>%
  select(station, time, inventory_change, event_type)

# NB: does this just fix the inventory change at 1 or -1?
# destination -df of all start_stations w/times and inventory changes
destination <- bike_df %>%
  mutate(station = as.character(end_station),
         time = end_time,
         inventory_change = 1,
         event_type = "R") %>%
  select(station, time, inventory_change, event_type)

trip_times <- bind_rows(origin, destination) %>%
  filter(time >= window_start, time < window_end) %>%
  arrange(station, time, desc(inventory_change))

# Finding the hours that are available within the start window
hours <- seq(window_start, window_end, by = "hour")

# Finding the unique start & end stations
stations <- unique(c(
  as.character(bike_df$start_station),
  as.character(bike_df$end_station)
))

# Create dataframe where the length of stations and hours are the same
station_boundaries <- data.frame(
  station = rep(stations, each = length(hours)),
  time = rep(hours, times = length(stations)),
  inventory_change = 0
)

#* Combine the origin/dest (trip times) and the station list by ROW
#* Bind via each station/time definition
#* Group by station, make the next time an inventory station
#* NB: Should this be a for loop?
inventory_timeline <- bind_rows(trip_times, station_boundaries) %>%
  select(station, time, inventory_change) %>%
  arrange(station, time, desc(inventory_change)) %>%
  group_by(station) %>%
  mutate(
    cumulative_change = cumsum(inventory_change),
    initial_inventory = max(0, - min(cumulative_change), na.rm = TRUE),
    inventory = initial_inventory + cumulative_change,
    next_time = lead(time)) %>%
  filter(!is.na(next_time)) %>%
  mutate(
    duration = as.numeric(difftime(next_time, time,
                                   units = "hours"))) %>%
  ungroup()
#* Builds station availability based on the station dynamic
#* Basically uses lead() to move time by time, then calculates the difference between the last time and the next time, then summs
availability_station <- inventory_timeline %>%
  arrange(station, time) %>%
  group_by(station) %>%
  mutate(
    next_time = lead(time),
    hour = lubridate::hour(time), 
    duration = as.numeric(difftime(next_time, 
                                   time)),
    unavailable_time = if_else(inventory == 0, 
                               duration, 0)) %>%
  group_by(station, hour) |> 
  summarize(total_unavailable = sum(
    unavailable_time, na.rm = TRUE)) %>%
  ungroup() |> 
  group_by(hour) |> 
  mutate(
    total_time = case_when(
      hour < as.integer(remainder_point) ~ (as.integer(days) * 3600) + 3600,
      hour == as.integer(remainder_point) ~ (as.integer(days) * 3600) + (total_seconds %% 3600),
      hour > as.integer(remainder_point) ~ as.integer(days) * 3600                       
    ),
    availability = (1 - (total_unavailable / total_time))
  ) |> 
  rename(origin = "station")

observed_trips <- bike_df %>%
  filter(start_time >= window_start,
         start_time < window_end) %>%
  mutate(origin = as.character(start_station),
         destination = as.character(end_station),
         hour = lubridate::hour(start_time)) %>%
  group_by(origin, destination, hour) |> 
  count(origin, destination, hour, name = "trips")


station_pairs <- bike_df %>%
  filter(start_time >= window_start,
         start_time < window_end) %>%
  transmute(origin = as.character(start_station),
            destination = as.character(end_station)) %>%
  distinct()

station_hours <- station_pairs_example %>%
  slice(rep(1:nrow(station_pairs_example), each = 24)) %>%
  mutate(hour = rep(0:23, times = nrow(station_pairs_example)))

arrival_rates_df <- left_join(station_hours, availability_station) |> 
  left_join(observed_trips_example) |> 
  mutate(trips = replace_na(trips, 0L),
         observed_rate = (trips / days),
         rate = if_else(!is.na(availability) & availability > 0,
                        observed_rate / availability, 
                        NA)) |> 
  select(origin,
         destination,
         hour,
         observed_rate,
         availability,
         rate) %>%
  arrange(origin, destination, hour)

return(arrival_rates_df)

}
#* 
#' @description
#' Function that takes a table with origin, destination
#' observed rates, actual rates, and availability as input
#' as returns a table of simulated arrivals based on the rates
#' that were observed at each specific position
#' 
#' 
#' @param rate_table_raw dataframe requiring the following columns
#' origin: character vector of origin station names
#' destination: character vector of destination station names
#' hour: numeric vector of hour numbers (0-23) representing 1-hr
#' blocks in the day
#' rate: numeric vector of rate values
#' @param start_time character time in ymd_hms format
#' @param end_time character time in ymd_hms format
#' @return arrival_table, a table consisting of:
#' origin: character vector of origin station names
#' destination: character vector of destination station names
#' u: arrival times corresponding to each station  



simulate_arrivals <- function(rate_table_raw, start_time, end_time){
  
  rate_table <- rate_table_raw[!is.na(rate_table_raw$rate), ]
  start_time <- as.POSIXct(start_time, format = "%Y-%m-%d %H:%M:%S")
  end_time <- as.POSIXct(end_time, format = "%Y-%m-%d %H:%M:%S")
  
  # iterate across the origin-destination pairs
  # need to find for an individual pair
  # make the unique origin-destination pairs
  origin_destination_pairs <- rate_table |> 
    distinct(origin, destination)
  
  arrival_table <- data.frame(
    origin <- rep(0, nrow(origin_destination_pairs)),
    destination <- rep(0, nrow(origin_destination_pairs)),
    u <- rep(0, nrow(origin_destination_pairs))
  )
  candidate_times <- rep(ymd_hms("2022-02-15 07:00:00"), nrow(origin_destination_pairs))
  candidate_time <- start_time
  candidate_time_attempt <- start_time
  
  
  # preparing the candidate_times vector and candidate_time object
  # candidate_time: object repeated within the while_loop until 
  # waiting_time > end_time
  # candidate_times: vector of candidate_times that will be iterated 
  # upon for each origin-destination pair
  # do this outside of the for loop or you get an object not found 
  
  
  for(pair in 1:nrow(origin_destination_pairs)){
    # figure out what origin/destination pair we're on
    pair_origin <- origin_destination_pairs$origin[pair]
    pair_destination <- origin_destination_pairs$destination[pair]
    # filter table to selected origin/destination, 
    # find max rate within this table
    filtered_rate_table <- rate_table |> 
      filter(origin == pair_origin,
             destination == pair_destination)
    mst <- max(filtered_rate_table$rate)
    
    if(mst != 0 & is.na(mst) == F){
      waiting_time <- (rexp(n = 1, rate = mst))
      candidate_time_attempt <- (start_time + 
                                   lubridate::seconds(waiting_time * 3600))
      if(as.numeric(difftime(end_time, candidate_time_attempt)) <= 0)
      {
        next
      }
      else{
        candidate_time <- candidate_time_attempt
        candidate_times[pair] <- candidate_time
      }
      
    }
    
    else{
      next
    }
    
    
  }
  
  candidate_table <- data.frame(
    candidate_times <- candidate_times,
    origin <- origin_destination_pairs$origin,
    destination <- origin_destination_pairs$destination
  )
  
  
  for(u in candidate_times){
    time_hour <- suppressWarnings(lubridate::hour(u))
    print(time_hour)
    filtered_rate_table <- rate_table |> 
      filter(origin == pair_origin,
             destination == pair_destination)
    
    hourly_rate_table <- filtered_rate_table |>
      filter(
        hour == time_hour
      )
    hourly_rate <- hourly_rate_table$rate[hourly_rate_table$hour == time_hour]
    mst <- max(filtered_rate_table$rate, na.rm = TRUE) 
    if(mst != 0){
      acceptance_probability <- (hourly_rate / mst)
      big_u <- runif(n = 1, min = 0, max = 1)
      
    }
    else{
      next
    }
    if(big_u > acceptance_probability){
      arrival_table[nrow(arrival_table) + 1, ]  <- c(candidate_table$origin[u],         candidate_table$destination[u], u)
    }
    else{
      next
    }
    
  }
  
  return(candidate_table)
  
}


arrival_table <- simulate_arrivals(arrival_rates_df, "2022-02-15 07:00:00", "2022-02-15 11:00:00")
