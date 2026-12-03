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

#hand tracing example
#at start, A has 1, B has 0
#A --> B (served)
#A --> B (unserved bc A empty)
#B --> B (served bc same station)
#B --> A (served)
#B --> A (unserved bc B empty)
#at end, 3 served, 2 unserved, A has 1, B has 0

#create the requests from the hand trace
req <- tibble(origin = c("A","A","B","B","B"),
              destination = c("B","B","B","A","A"),
              #arrival time begins at midnight on March 1 and adds 60 * 1:5 seconds
              #so that the requests are one minute apart
              arrival_time = as.POSIXct("2022-03-01", tz = "UTC") + 60 * 1:5)
#run function with A = 1 and B = 0 at start
ev <- evaluate_placement(c(A = 1, B = 0), req)
#check that the function agrees with the hand trace
stopifnot(ev$served == 3, ev$unserved == 2, all(ev$final_inventory == c(A = 1, B = 0)))


#check that inventories stay nonnegative, bikes are conserved, and served plus unserved equals total requests
#simulate a day of requests in both directions
#rate_table(2) is a demand of 2 from A --> B
#the second table is a demand of 2 from B --> A
day <- simulate_arrivals(bind_rows(rate_table(2),
                                   rate_table(2) %>%
                                     rename(origin = destination, destination = origin)),
                         "2022-03-01", "2022-03-02")
#run the placement of 5 bikes at A and 5 bikes at B during this simulated day
e <- evaluate_placement(c(A = 5, B = 5), day)
#
stopifnot(
  #check that served plus unserved equals total requests
  e$served + e$unserved == nrow(day), 
  #check that there are 10 bikes at the end (bikes conserved)
  sum(e$final_inventory) == 10, 
  #check that no station has negative number of bikes
  all(e$final_inventory >= 0))

