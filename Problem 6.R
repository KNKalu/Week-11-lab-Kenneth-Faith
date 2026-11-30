

simulate_arrivals <- function(rate_table, start_time, end_time){
  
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
    
    
    if(mst != 0){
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
    
    #* this will just keep rotating across the pairs
    #* because candidate time doesn't reset 
    #* next iteration, loop back and down 
  }
  
  candidate_table <- data.frame(
    candidate_times <- candidate_times,
    origin <- rate_table$origin,
    destination <- rate_table$destination
  )
  
  
  for(u in candidate_times){
    suppressWarnings(time_hour <- lubridate::hour(u))
    filtered_rate_table <- rate_table |> 
      filter(origin == pair_origin,
             destination == pair_destination)
    
    hourly_rate_table <- filtered_rate_table |>
      filter(
        hour == time_hour
      )
    
    hourly_rate <- hourly_rate_table$rate[hourly_rate_table$hour == time_hour]
    print(hourly_rate)
    mst <- max(filtered_rate_table$rate) 
    acceptance_probability <- (hourly_rate / mst)
    big_u <- runif(n = 1, min = 0, max = 1)
    if(big_u > acceptance_probability){
      arrival_table[nrow(arrival_table) + 1, ]  <- c(candidate_table$origin[u],
                                                     candidate_table$destination[u],
                                                     u)
    }
    else{
      next
    }
    
  }
  
  
  return(filtered_rate_table)
  
}