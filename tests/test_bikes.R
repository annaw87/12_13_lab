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

#ARRIVAL SIMULATION TEST
#build a rates table for the station pair from A to B, has one row for each hour
rate_table <- function(rate) tibble(origin = "A", destination = "B", hour = 0:23, rate = rate)

#check that zero rates give no requests
#simulate one day, with a rate of 0 in every hour
#ensure that the number of rows of requests is zero
stopifnot(nrow(simulate_arrivals(rate_table(0), "2022-03-01","2022-03-02")) == 0)

#check that simulated times, stations, and acceptance probabilities are valid
#check that requests are only in the one hour with a positive rate, with valid stations
#build 24 rates: five 0s, then 50, then eighteen 0s (only hour 5 has demand)
#store the requests
s <- simulate_arrivals(rate_table(c(rep(0,5), 50, rep(0,18))), "2022-03-01","2022-03-02")
stopifnot(
  #check that at least one request is made (in hour 5)
  nrow(s) > 0, 
  #check that every request's arrival time is in hour 5
  all(hour(s$arrival_time) == 5), 
  #check that every request goes from A to B
  all(s$origin == "A"), 
  all(s$destination == "B"))

#check that average count matches expected count
#mean daily count should be close to the expected (2 per hour * 24 hrs = 48)
#simulate a full day 300 times with a rate of 2 per hour
#nrow is the request count for one day
counts <- replicate(300,nrow(simulate_arrivals(rate_table(2), "2022-03-01","2022-03-02")))
#expected count is 2 per hour * 24 hrs = 48
#abs(mean(counts) - 48) is how far the expected count is from 48
#sd(counts)/sqrt(300) is the standard error
#this test will pass if the gap is under 3 standard errors
stopifnot(abs(mean(counts) - 48) < 3 * sd(counts)/sqrt(300))

#PLACEMENT EVALUATION TEST

#Placement evaluation: Trace a few requests by hand, including an empty origin 
#and a same-station trip. Check that inventories stay nonnegative, bikes are conserved, 
#and served plus unserved equals total requests.












