library(dplyr)
library(tidyr)
library(tibble)
library(lubridate)

#ESTIMATE ARRIVALS

#' Estimate hourly request rates from bike-share trip data
#'
#' @param data cleaned data frame with columns
#'   `start_station` and `end_station` and `start_time` and
#'   `end_time`. a start station of "R" adds a bike to the
#'   end station; an end station of "R" removes a bike from the start
#'   station. rows before the window are used only to set the starting
#'   inventory.
#' @param window_start,window_end dates giving the
#'   observation window [window_start, window_end), a whole number of days.
#' @return tibble with one row per observed origin-destination pair and
#'   hour 0-23: `origin`, `destination`, `hour`, `observed_rate`
#'   (departures per day in that hour), `availability` (fraction of that
#'   hour's observation time with at least one bike at the origin), and
#'   `rate` = observed_rate / availability (NA when availability is 0).
#' @examples
#' estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # 1. CHECK INPUTS
  needed <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(needed %in% names(data))) {
    stop("`data` must have columns: ", paste(needed, collapse = ", "))
  }
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("stations must be character and times POSIXct")
  }
  trips <- data %>% mutate(row = row_number())
  if (anyNA(trips[needed])) {
    stop("stations and times must not be missing")
  }
  if (any(trips$end_time < trips$start_time)) {
    stop("each end_time must be at or after its start_time")
  }
  
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end <- as.POSIXct(window_end, tz = "UTC")
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  if (is.na(n_days) || n_days < 1 || n_days != round(n_days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("the window must start on the hour and cover a whole number of days")
  }
  
  # EVENT TABLE (FROM WEEK 10)
  # priority orders events with same time:
  # 1 = re-balancing addition, 2 = customer departure,
  # 3 = customer arrival, 4 = re-balancing removal
  customers <- trips %>% filter(start_station != "R", end_station != "R")
  added <- trips %>% filter(start_station == "R")
  removed <- trips %>% filter(end_station == "R")
  
  events <- bind_rows(
    tibble(station = added$end_station, time = added$end_time,
           change = 1, priority = 1, row = added$row),
    tibble(station = customers$start_station, time = customers$start_time,
           change = -1, priority = 2, row = customers$row),
    tibble(station = customers$end_station, time = customers$end_time,
           change = 1, priority = 3, row = customers$row),
    tibble(station = removed$start_station, time = removed$start_time,
           change = -1, priority = 4, row = removed$row)
  )
  
  # 3. HOUR MARKERS
  # added a "no change" event at every hour mark (and at window end) for
  # every station
  # then, the gap between 2 consecutive events at a station is always in
  # a single hour!
  hour_marks <- seq(window_start, window_end, by = "hour")
  markers <- expand_grid(station = unique(events$station),
                         time = hour_marks) %>%
    mutate(change = 0, priority = 5, row = 0)
  
  # 4. INVENTORY AFTER EVERY EVENT (WEEK 10) 
  # every station starts at 0
  # next_time = when station next event happens 
  inventory <- bind_rows(events, markers) %>%
    arrange(time, priority, row) %>%
    group_by(station) %>%
    mutate(count = cumsum(change),
           next_time = lead(time)) %>%
    ungroup()
  
  if (any(inventory$count < 0)) {
    warning("some station counts are negative (a bike left an empty ",
            "station); those periods count as unavailable")
  }
  
  # 5. AVAILABILITY
  # calculates share of each hour with at least one bike
  # count stays the same from `time` until `next_time`
  availability <- inventory %>%
    filter(time >= window_start, time < window_end, !is.na(next_time)) %>%
    mutate(hour = hour(time),
           seconds = as.numeric(difftime(next_time, time, units = "secs")),
           seconds_with_bike = ifelse(count > 0, seconds, 0)) %>%
    group_by(origin = station, hour) %>%
    summarise(availability = sum(seconds_with_bike) / (n_days * 3600),
              .groups = "drop")
  
  # 6. OBSERVED DEPARTURES PER DAY
  observed <- customers %>%
    filter(start_time >= window_start, start_time < window_end) %>%
    mutate(hour = hour(start_time)) %>%
    count(origin = start_station, destination = end_station, hour) %>%
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) %>%
    mutate(observed_rate = n / n_days)
  
  # 7. ADJUST FOR AVAILABILITY
  observed %>%
    left_join(availability, by = c("origin", "hour")) %>%
    mutate(rate = ifelse(availability > 0,
                         observed_rate / availability, NA)) %>%
    select(origin, destination, hour, observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
}

#NHPP SIMULATION (THINNING)

#' Simulate bike-share requests from hourly rates using thinning
#'
#' @param rates data frame with columns `origin`, `destination`, `hour`
#'   (0-23), and `rate` (requests per hour). NA rates and missing hours count as 0
#' @param start_time,end_time date-times giving window [start_time, end_time)
#' @return tibble with columns `origin`, `destination`, and
#'   `arrival_time`, sorted by time (zero rows if no arrivals)
#' @examples
#' toy <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)
#' simulate_arrivals(toy, "2022-03-01", "2022-03-02")
simulate_arrivals <- function(rates, start_time, end_time) {
  
  # 0. CHECK INPUTS
  needed <- c("origin", "destination", "hour", "rate")
  if (!all(needed %in% names(rates))) {
    stop("`rates` must have columns: ", paste(needed, collapse = ", "))
  }
  if (any(rates$rate < 0, na.rm = TRUE)) stop("rates cannot be negative")
  if (!all(rates$hour %in% 0:23)) stop("`hour` must be between 0 and 23")
  
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (is.na(total_hours) || total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  
  # PREPARE EMPTY TABLE
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  
  pairs <- distinct(rates, origin, destination)
  for (k in seq_len(nrow(pairs))) {
    pair <- rates %>%
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    
    # the pair's 24 hourly rates (position 1 = hour 0, ..., 24 = hour 23)
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    hourly[is.na(hourly)] <- 0
    M <- max(hourly)
    if (M == 0) next # means there were no arrivals for this pair
    
    # candidates from a constant-rate process with rate M: add exponential
    # waiting times (in hours) until we pass the end of the window
    candidates <- c()
    t <- 0
    repeat {
      t <- t + rexp(1, rate = M)
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    if (length(candidates) == 0) next
    times <- start_time + candidates * 3600   # hours -> seconds
    
    # thinning: keep a candidate in hour h with probability hourly[h] / M
    accept_prob <- hourly[hour(times) + 1] / M
    keep <- runif(length(times)) < accept_prob
    
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  
  arrange(arrivals, arrival_time)
}

#' Simulate independent days of requests
#'
#' Day d covers [day0 + d - 1, day0 + d). returned list is reused for every
#' placement so placements are compared on identical demand
#'
#' @param rates data frame with origin, destination, hour, rate (NAs treated as 0 
#' by simulate_arrivals)
#' @param n_days number of days
#' @param day0 first day
#' @return list of length n_days of request tibbles
simulate_days <- function(rates, n_days, day0 = "2022-03-01") {
  #check the inputs
  if (n_days < 1 || n_days != round(n_days)) stop("n_days must be positive integer")
  #convert date into date-time at midnight
  day0 <- as.POSIXct(day0, tz = "UTC")
  #loop over the number of days
  lapply(seq_len(n_days), function(d) {
    #determine when day d starts
    start <- day0 + (d - 1) * 86400
    #simulate requests between the start of one day and the start of the next day
    simulate_arrivals(rates, start, start + 86400)
  })
}

#PLACEMENT FUNCTIONS

#' Even placement: same number of bikes at each station
#' 
#' @param stations character vector of station labels
#' @param fleet_size total number of bikes
#' @return integer vector that sums to fleet_size
make_placement_even <- function(stations, fleet_size) {
  #ensure stations are characters and unique, then sort alphabetically
  stations <- sort(unique(as.character(stations)))
  #count number of stations
  n <- length(stations)
  #divide fleet size by number of stations so each station gets 
  #same whole number of bikes
  bikes <- rep(fleet_size %/% n, n)
  #determine the number of leftover bikes
  extra <- fleet_size %% n
  #give each leftover bike to one station
  bikes[seq_len(extra)] <- bikes[seq_len(extra)] + 1
  #make number of bikes whole numbers, attach station names
  setNames(as.integer(bikes), stations)
}

#' Placement based on demand: bikes proportional to number of departures per day 
#' at each station
#' 
#' @param rates data frame with columns origin, destination, hour and rate_filled
#' @param stations station labels
#' @param fleet_size total number of bikes
#' @return integer vector that sums to fleet_size
make_placement_demand <- function(rates, stations, fleet_size) {
  #ensure stations are characters and unique, then sort alphabetically
  stations <- sort(unique(as.character(stations)))
  #find expected departures for each station per day
  departures <- rates %>%
    #create column r that makes NAs zero and copies over rate_filled info
    mutate(r = ifelse(is.na(rate_filled), 0, rate_filled)) %>%
    #group by the origin station and add the rates
    group_by(origin) %>%
    summarise(total = sum(r), .groups = "drop")
  #determine demand weight for each station
  #match the station to the origin
  weight <- departures$total[match(stations, departures$origin)]
  weight[is.na(weight)] <- 0
  #stop if the sum of weight is equal to zero
  if (sum(weight) <= 0) stop("no demand")
  #determine number of bikes by multiplying share of total demand by fleet size
  exact <- weight/sum(weight) * fleet_size
  #round the number of bikes to a whole number
  bikes <- floor(exact)
  #determine number of bikes that are unplaced
  left <- fleet_size - sum(bikes)
  #if there are unplaced bikes...
  if (left > 0) {
    #rank the stations by the fraction of bikes that were lost due to rounding
    #then keep the first 'left' stations
    add <- order(exact-bikes, decreasing = TRUE)[seq_len(left)]
    #add one bike to each station that is chosen
    bikes[add] <- bikes[add]+1
  }
  #make number of bikes whole numbers, attach station names
  setNames(as.integer(bikes), stations)
}

#EVALUATIONS

#' Run one day of requests through a placement
#'
#' Request is served if its origin has at least one bike
#' Request at empty origin is unserved and nothing moves
#'
#' @param placement integer vector, bikes at each station at beginning of day
#' @param requests data frame with columns origin, destination, arrival_time
#' @return list(served, unserved, total, final_inventory)

#placement is the number of bikes at each station at the beginning of day
#requests is requests that day
evaluate_placement <- function(placement, requests) {
  #make a copy of the bikes at the start
  inventory <- placement
  #start count for requests that receive a bike
  served <- 0
  #loop over the requests
  for (i in seq_len(nrow(requests))) {
    #if a bike is available at the origin
    if (inventory[requests$origin[i]] > 0) {
      #the bike leaves the origin
      inventory[requests$origin[i]] <- inventory[requests$origin[i]] - 1
      #the bike arrives at the destination
      inventory[requests$destination[i]] <- inventory[requests$destination[i]] + 1
      #count the request as being served
      served <- served + 1
    }
  }
  list(served = served,
       #unserved is number of requests minus those that are served
       unserved = nrow(requests) - served,
       #total requests
       total = nrow(requests),
       #how many bikes are at each station at the end of the day
       final_inventory = inventory)
}

#' Evaluate multiple placements on the same simulated days
#' 
#' @param placements list of placements
#' @param days list of request tibbles from simulate_days()
#' @return tibble with columns day, placement, served, unserved, total
compare_placements <- function(placements, days) {
  #create empty list with one slot for each combination of placement type and day
  results <- vector("list", length(placements) * length(days))
  #each slot begins at zero
  slot <- 0
  #loop over each day
  for (day in seq_along(days)) {
    #loop over the placements
    for (name in names(placements)) {
      #run one placement on one day
      #use evaluate_placement function to return served, unserved, total, and
      #final_inventory for each placement on one day
      outcome <- evaluate_placement(placements[[name]], days[[day]])
      #move to next empty slot
      slot <- slot + 1
      #create a table for this day and placement combination
      results[[slot]] <- tibble(day = day, 
                                placement = name, 
                                served = outcome$served,
                                unserved = outcome$unserved, 
                                total = outcome$total)
    }
  }
  #stack the table rows into one table
  bind_rows(results)
}


#' Summarize a comparison of two placements
#'
#' @param comparison output of compare_placements(), table with columns day, 
#' placement, served, unserved, total
#' @param conf_level confidence level
#' @return list(per_placement = mean/sd/CI of served per day,
#'              paired = mean paired difference (second - first), CI, t-test p)
summarize_comparison <- function(comparison, conf_level) {
  per_placement <- comparison %>%
    #split the table into one group per placement
    group_by(placement) %>%
    #determine number of simulated days for each group
    summarise(days = n(),
              #determine average number of requests served per day
              mean_served = mean(served),
              sd_served = sd(served),
              #determine average number of unserved requests per day
              mean_unserved = mean(unserved),
              #determine average total requests per day
              mean_total = mean(total),
              #determine percentage of requests served per day
              percent_served = 100 * sum(served) / sum(total),
              #calculate confidence interval for the average served per day
              ci_low = t.test(served, conf.level = conf_level)$conf.int[1],
              ci_high = t.test(served, conf.level = conf_level)$conf.int[2],
              .groups = "drop")
  
  #create a table for each placement
  even_results <- comparison %>% filter(placement == "even") %>% arrange(day)
  demand_results <- comparison %>% filter(placement == "demand") %>% arrange(day)
  #run a paired t-test
  #can run a paired test because both placements have same number of requests per day
  test <- t.test(demand_results$served, even_results$served, 
                 paired = TRUE, conf.level = conf_level)
  #create a table of the results
  paired_difference <- tibble(comparison = "demand" - "even",
                              #average number of extra requests that demand placement serves
                              mean_diff = mean(demand_results$served-even_results$served),
                              #calculate confidence interval for the average difference
                              ci_low = test$conf.int[1],
                              ci_high = test$conf.int[2],
                              p_value = test$p.value,
                              #determine share of days where demand placement serves more than even
                              proportion_days_demand_better = 
                                mean(demand_results$served > even_results$served))
  #combine tables
  list(per_placement = per_placement, paired = paired_difference)
}