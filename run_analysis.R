#PACKAGES
library(dplyr)
library(tidyr)
library(tibble)
library(lubridate)
library(tidyverse)
library(testthat)
library(ggplot2)

source("~/Documents/STAT 1560/Lab/12_13_lab/corrected_bike_functions.R")

#CLEANING THE BIKE DATA
#read in the bike data
bikes_raw <- read.csv("~/Documents/STAT 1560/Data/sample_bike.csv")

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
rates <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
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