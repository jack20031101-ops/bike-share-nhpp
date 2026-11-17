# bike_functions.R
# Functions to estimate and simulate bike-share requests with a
# non-homogeneous Poisson process (NHPP).

library(tidyverse)

#' Estimate hourly NHPP arrival rates for bike-share requests
#'
#' @param data data frame of trips with start_station, end_station,
#' start_time and end_time
#' @param window_start start of the observation window (included)
#' @param window_end end of the observation window (excluded)
#' @return tibble with columns origin, destination, hour, observed_rate,
#' availability and rate
estimate_arrival_rates <- function(data, window_start, window_end) {
  # TODO: build event table, reconstruct inventory, measure availability,
  # count departures, and compute rate = observed_rate / availability
  stop("not implemented yet")
}

#' Simulate bike-share requests from an NHPP using thinning
#'
#' @param rates rate table from estimate_arrival_rates()
#' @param start_time start of the simulation (included)
#' @param end_time end of the simulation (excluded)
#' @return tibble with columns origin, destination and arrival_time
simulate_arrivals <- function(rates, start_time, end_time) {
  # TODO: for each pair, generate candidates with the maximum rate and
  # keep each with probability rate(hour) / maximum rate
  stop("not implemented yet")
}
