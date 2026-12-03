<<<<<<< HEAD
#Bike-Share Placement

The goal of this repository is as follows: Given a fixed bike fleet size, 
determine how many bikes should be placed at each station at the beginning of the day. 
Demand is determined by a non-homogeneous Poisson process, a counting process with a 
time-varying arrival rate. Counts in disjoint time intervals are independent, and the 
number of arrivals in an interval has a Poisson distribution. The expected number of 
arrivals depends on the rate throughout the interval. Requests are modeled for each 
origin-destination pair, with the assumption that the rate is constant within each 
hour of the day and that the pattern repeats each day.

##Organizational and Data Information 
The file `corrected_bike_functions.R` contains all of the functions needed for analysis. 
The file `test/test_bikes.R` contains the function tests. 
The file `run_analysis.R` contains the analysis, where the functions are used to evaluate placements. 
This file sends results to the `results/` folder, which contains tables and figures. 
The `data/` folder contains the raw csv data. This folder is in .gitignore.

##Required Packages 
The packages required to run the functions, tests, and analysis are dplyr, tidyr, 
tibble, lubridate, ggplot2.

##Instructions for Running Tests and Analysis 
First, run the test_bikes.R file to ensure that the bike functions work properly. 
Next, run the run_analysis.R file to evaluate the data and placements.

##Purpose of the Functions 
1. `estimate_arrival_rates` determines hourly rates per station pair, adjusted for 
bike availability.
=======
# Bike-Share Placement
The goal of this repository is as follows:
Given a fixed bike fleet size, determine how many bikes should be placed at each 
station at the beginning of the day. Demand is determined by a non-homogeneous 
Poisson process, a counting process with a time-varying arrival rate. Counts in 
disjoint time intervals are independent, and the number of arrivals in an interval 
has a Poisson distribution. The expected number of arrivals depends on the rate 
throughout the interval.Requests are modeled for each origin-destination pair, 
with the assumption that the rate is constant within each hour of the day and 
that the pattern repeats each day. 

## Organizational and Data Information
`corrected_bike_functions.R` contains all of the functions needed for analysis. 
`tests/test_bikes.R` contains the function tests.
`run_analysis.R` contains the analysis, where the functions are used to evaluate 
placements. This file sends results to the `results/` folder, which contains tables and figures.
The `data/` folder contains the raw csv data. This folder is in .gitignore.

## Required Packages
The packages required to run the functions, tests, and analysis are 
`dplyr`, `tidyr`, `tibble`, `lubridate`, `ggplot2`.

## Instructions for Running Tests and Analysis
1. Run the tests/test_bikes.R file to ensure that the bike functions work properly. 
2. Run the `run_analysis.R` file to evaluate the placements. 
The  `settings` list at the beginning of the file contains variables that can be 
changed, such as fleet size, number of simulated days, and seed. 

## Purpose of the Functions/Methods
1. Run the file `run_analysis.R ` which cleans the data and then calls the functions 
below.
2. `estimate_arrival_rates` determines hourly rates per station pair, adjusted for 
bike availability.
3. NA rates mean that the origin station did not have a bike in that hour. This 
does not mean that there was no demand. `run_analysis.R` replaces NA with the mean 
of the station pair's observed hourly rates (or 0 if the station pair has no 
observed hours).
4. To simulate demand, `simulate_days` generates independent days of requests 
from the hourly rates. Each of these days is simulated by  `simulate_arrivals`. 
The same simulated days are used for every placement.
5. To create two placements of the same bike fleet, use two functions. The 
`make_placement_even` function will allocate the same number of bikes to each station. 
The `make_placement_demand` function will allocate more bikes at stations that have 
more expected departures/demand per day.
6. To evaluate these placements, use the function  `evaluate_placement` which will 
run one day of requests through a single placement. If the origin station has a bike, 
then the request will be served and the bike will move immediately to the destination. 
If the origin station is empty, then the request will be unserved.
7. The `compare_placements` function will repeat this for every placement and every 
simulated day, using the same requests for the placements.
8. Use the `summarize_comparison` function to find the mean number of requests that 
are served per day, with a confidence interval of 95%. This function will also provide 
information on the paired difference between the two placements. Note that the confidence 
intervals describe simulation uncertainty for the fitted model.
>>>>>>> 953694925e3b3dcd93aa33e68cc35475f2bca88c