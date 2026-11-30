# WEEK 11 FUNCTION

#' Estimate hourly request rates from bike-share trip data
#'
#' @param data A cleaned data frame with columns
#'   `start_station` and `end_station` (character) and `start_time` and
#'   `end_time` (POSIXct, "UTC"). A start station of "R" adds a bike to the
#'   end station; an end station of "R" removes a bike from the start
#'   station. Rows before the window are used only to set the starting
#'   inventory.
#' @param window_start,window_end Dates such as "2022-02-16" giving the
#'   observation window [window_start, window_end), a whole number of days.
#' @return A tibble with one row per observed origin-destination pair and
#'   hour 0-23: `origin`, `destination`, `hour`, `observed_rate`
#'   (departures per day in that hour), `availability` (fraction of that
#'   hour's observation time with at least one bike at the origin), and
#'   `rate` = observed_rate / availability (NA when availability is 0).
#' @examples
#' # after cleaning the data as in Step 0:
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
    stop("stations must be character and times POSIXct. clean data first")
  }
  trips <- data |> mutate(row = row_number())    # keep original row order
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
  
  # 6. OBSERVED DEPARTURES PER DAY (all 24 hours) 
  observed <- customers %>%
    filter(start_time >= window_start, start_time < window_end) %>%
    mutate(hour = hour(start_time)) %>%
    count(origin = start_station, destination = end_station, hour) %>%
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) %>%A
    mutate(observed_rate = n / n_days)
  
  # 7. ADJUST FOR AVAILABILITY
  observed %>%
    left_join(availability, by = c("origin", "hour")) %>%
    mutate(rate = ifelse(availability > 0,
                         observed_rate / availability, NA)) %>%
    select(origin, destination, hour, observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
}