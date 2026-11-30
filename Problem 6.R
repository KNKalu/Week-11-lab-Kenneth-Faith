simulate_arrivals <- function(arrival_rates_df, start_time, end_time){
  
  arrivals <- data.frame(
    origin = as.character(),
    destination = as.character(),
    arrival_time = as.POSIXct(character(), 
                              tz = "UTC"))
  
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  sum_hours <- as.numeric(difftime(end_time,
                                   start_time,
                                   units = "hours"
  ))
  
  origin_destination_pairs <- arrival_rates_df %/% 
    distinct(origin, destination)
  
  for(pair in seq_len(nrow(
    origin_destination_pairs))){
    
    pair_origin <- origin_destination_pairs$origin[pair]
    pair_destination <- origin_destination_pairs$destination[pair]
    
    
    rate_df <- arrival_rates_df %/%
      filter(origin == pair_origin,
             destination == pair_destination)
    
    mst <- rate_df$rate[1]
    
    if(is.na(mst) || mst <= 0){
      next
    }
    
    candidates <- c()
    
    current_time <- 0 
    
    repeat{
      current_time <- current_time + rexp(
        n = 1, rate = mst)
      if(current_time >= sum_hours){
        break
      }
      
      candidates <- c(candidates, current_time)
    }
    
    if(length(candidates) == 0) next
    times <- start_time + candidates * 3600
    
    new_arrivals <- data.frame(
      origin = rep(pair_origin, length(candidates)),
      destination = rep(pair_destination, length(candidates)),
      arrival_time = times
    )
    
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  
  arrivals <- arrange(arrivals, arrival_time)
  
  return(arrivals)
}

arrivals
