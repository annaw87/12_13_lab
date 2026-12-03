source("~/Documents/STAT 1560/Lab/12_13_lab/corrected_bike_functions.R")

set.seed(1560)

#RATE ESTIMATION TEST
#Example: Two days. A begins with 2 bikes. 
#Trips from A to B on the first day at 08:00 and 08:30; no trips on second day.
#At hour 8, the bike is available for 30 min, or 1800 seconds, on the first day, 
#and 0 seconds on the second day.
#Availability = the fraction of time that a station had at least one bike during a certain hour
#Availability = 1800/7200 = 0.25
#Observed rate = number of customer departures during hour h divided by the number of observation days
#Observed rate = 2 / 2 = 1
#Rate = observed rate / availability = 1/0.25 = 4

#build a trip table so that A begins with 2 bikes at the start of the window
trips <- tibble(start_station = c("R","R","A","A"),
                end_station = c("A","A","B","B"),
                start_time = as.POSIXct(c("2022-02-28 23:00:00", "2022-02-28 23:00:00",
                                          "2022-03-01 08:00:00", "2022-03-01 08:30:00"), 
                                        tz = "UTC"),
                end_time   = as.POSIXct(c("2022-02-28 23:00:00", "2022-02-28 23:00:00",
                                          "2022-03-01 08:10:00", "2022-03-01 08:40:00"), 
                                        tz = "UTC"))

#run estimator on the trip info, with a window from March 1 up to March 3 (but does not include)
r <- estimate_arrival_rates(trips, "2022-03-01", "2022-03-03") %>%
  #keep only the row for trips from A to B in hour 8
  filter(origin == "A", destination == "B", hour == 8)

#stop if any of the following is false
stopifnot(
  #ensure that the availability calculated equals the hand calculated value of 0.25
  isTRUE(all.equal(r$availability, 0.25)),
  #ensure that the rate calculated equals the hand calculated value of 4
  isTRUE(all.equal(r$rate, 4)))