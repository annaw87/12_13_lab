library(ggplot2)

source("~/Documents/STAT 1560/Lab/12_13_lab/corrected_bike_functions.R")

# SETTINGS
settings <- list(
  data_path = "~/Documents/STAT 1560/Lab/12_13_lab/data/sample_bike.csv",
  #window [start, end)
  window_start = "2022-02-16",             
  window_end = "2022-02-22",
  #total bikes
  fleet_size = 200,
  #number of simulated days
  n_days = 100,
  seed = 1560,
  conf_level = 0.95
)

set.seed(settings$seed)

#CLEANING THE BIKE DATA
#read in the bike data
bikes_raw <- read.csv(settings$data_path)

# clean data
bikes <- bikes_raw %>%
  select(-X) %>% # drop saved row index
  mutate(start_station = as.character(start_station),
         end_station   = as.character(end_station),
         start_time    = ymd_hms(start_time, tz = "UTC"),
         end_time      = ymd_hms(end_time, tz = "UTC"))

#check inputs
stopifnot(
  # check every value was read
  !anyNA(bikes), 
  # check no trip ends early
  all(bikes$end_time >= bikes$start_time),
  !any(bikes$start_station == "R" & bikes$end_station == "R")
)
str(bikes)

#ESTIMATING RATES
rates <- estimate_arrival_rates(bikes, settings$window_start, settings$window_end)
head(rates)
stopifnot(all(rates$availability >= 0 & rates$availability <= 1))

#create list of stations
stations <- sort(unique(c(rates$origin, rates$destination)))

#ADDRESSING NA RATES
#if NA rate, then the bike availability was zero. 
#this does not mean that there is no demand.
#to estimate demand for station pair and time, i assign NA values the mean of 
#the pair's hourly rates
#if there is no hour observed at all, the rate is given zero

rates_filled <- rates %>%
  #group data by unique combinations of origin and destination stations
  group_by(origin, destination) %>%
  #create pair average column
  #if all rates missing, assign zero; otherwise, calculate the average of the rates
  mutate(pair_average = if (all(is.na(rate))) 0 else mean(rate, na.rm = TRUE),
         #if the individual rate is missing, replace with pair_average; 
         #otherwise, keep the original rate
         rate_filled = ifelse(is.na(rate), pair_average, rate)) %>%
  ungroup() %>%
  #remove pair_average column
  select(-pair_average)
#check that there are no NA values in rate_filled
stopifnot(!anyNA(rates_filled$rate_filled))


#PLACEMENTS
#store results from make_placement_even and make_placement_demand
placements <- list(even   = make_placement_even(stations, settings$fleet_size),
                   demand = make_placement_demand(rates_filled, stations, settings$fleet_size)
)
#stop if total number of bikes assigned under each placement does not 
#equal the total fleet size
stopifnot(all(sapply(placements, sum) == settings$fleet_size))

#create table with station names and number of bikes assigned to each 
#station under each placement
placement_table <- tibble(station = stations,
                          #column with number of bikes assigned to each station
                          even = placements$even[stations],
                          #column with number of bikes assigned to each station
                          demand = placements$demand[stations]) %>%
  arrange(desc(demand))

#save the placement_table as a csv in the results folder
write.csv(placement_table, 
          "~/Documents/STAT 1560/Lab/12_13_lab/results/placements.csv", 
          row.names = FALSE)

#SIMULATE DAYS

#make a copy of rates_filled that will be used for simulation
sim_rates <- rates_filled %>%
  #rename rate_filled to rate
  select(origin, destination, hour, rate = rate_filled)

#small example: run one simulated day through functions
#simulate one day of requests, taking in hourly rates
one_day <- replicate(1, simulate_arrivals(sim_rates, "2022-03-01", "2022-03-02"),
                     simplify = FALSE)             #returns list with table of 
                                                   #requests per day, with origin, 
                                                   #destination, arrival_time
#run each placement through the one day
one_day_comparison <- compare_placements(placements, one_day) #returns a table 
                                                              #with a row for each 
                                                              #placement, with served, 
                                                              #unserved, total
#display
one_day_comparison

#large example: run multiple simulated days
#simulate the requests, taking in hourly rates and number of days
sim_days <- replicate(settings$n_days,simulate_arrivals(sim_rates, "2022-03-01","2022-03-02"),
                  simplify = FALSE)                #returns list with table of 
                                                   #requests per day, with origin, 
                                                   #destination, arrival_time
#run each placement through each simulated day
comparison <- compare_placements(placements, sim_days) #returns a table with a row 
                                                   #for each day and placement, 
                                                   #with served, unserved, total

#SUMMARIZE FINDINGS
#run summary function on comparison table
summary_findings <- summarize_comparison(comparison, settings$conf_level)
print(summary_findings)
#save the per-placement table as csv file in results folder
write.csv(summary_findings$per_placement, 
          "~/Documents/STAT 1560/Lab/12_13_lab/results/summary_per_placement.csv", 
          row.names = FALSE)
#save the paired table as csv file in results folder
write.csv(summary_findings$paired, 
          "~/Documents/STAT 1560/Lab/12_13_lab/results/paired_difference.csv", 
          row.names = FALSE)

#assign placement names on x-axis and mean served per day on y axis 
p <- ggplot(summary_findings$per_placement, aes(placement, mean_served)) + 
  #create one bar for each placement
  geom_col() + 
  #create error bars for each placement showing the confidence intervals
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high)) + 
  labs(x = "Placement", y = "Mean requests served per day")

#save graph to results folder
ggsave("~/Documents/STAT 1560/Lab/12_13_lab/results/served_per_placement.png", p)
