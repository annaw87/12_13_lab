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
