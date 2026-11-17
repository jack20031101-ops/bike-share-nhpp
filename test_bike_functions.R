# test_bike_functions.R
# Checks for estimate_arrival_rates() and simulate_arrivals() on small
# examples with answers that can be calculated by hand.

library(tidyverse)
library(testthat)
source("bike_functions.R")

# ---- estimate_arrival_rates() ----

# Example 1: two-day window; A has bikes 08:00-09:00 on day 1 only and one
# departure A -> B at 08:30. Hour 8: observed 1/2 = 0.5, availability
# 3600/7200 = 0.5, rate 1. All other hours: availability 0, rate NA.
tiny1 <- tibble(
  start_station = c("R", "R", "A", "A"),
  end_station   = c("A", "A", "B", "R"),
  start_time = ymd_hms(c("2022-03-01 08:00:00", "2022-03-01 08:00:00",
                         "2022-03-01 08:30:00", "2022-03-01 09:00:00"),
                       tz = "UTC"),
  end_time   = ymd_hms(c("2022-03-01 08:00:00", "2022-03-01 08:00:00",
                         "2022-03-01 08:40:00", "2022-03-01 09:00:00"),
                       tz = "UTC")
)
tiny1_rates <- estimate_arrival_rates(
  tiny1,
  ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
  ymd_hms("2022-03-03 00:00:00", tz = "UTC")
)
expect_equal(nrow(tiny1_rates), 24)
expect_equal(tiny1_rates$observed_rate[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$availability[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$rate[tiny1_rates$hour == 8], 1)
expect_equal(sum(is.na(tiny1_rates$rate)), 23)

# Example 2: five bikes placed before a one-day window; three departures
# in hour 10 and one after the window. Availability 1 everywhere,
# rate 3 in hour 10, 0 elsewhere.
tiny2 <- tibble(
  start_station = c(rep("R", 5), rep("A", 4)),
  end_station   = c(rep("A", 5), rep("B", 4)),
  start_time = ymd_hms(c(rep("2022-02-28 12:00:00", 5),
                         "2022-03-01 10:05:00", "2022-03-01 10:20:00",
                         "2022-03-01 10:40:00", "2022-03-02 10:15:00"),
                       tz = "UTC")
)
tiny2$end_time <- tiny2$start_time
tiny2_rates <- estimate_arrival_rates(
  tiny2,
  ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
  ymd_hms("2022-03-02 00:00:00", tz = "UTC")
)
expect_true(all(tiny2_rates$availability == 1))
expect_equal(tiny2_rates$rate[tiny2_rates$hour == 10], 3)
expect_equal(sum(tiny2_rates$rate), 3)

# invalid inputs
expect_error(
  estimate_arrival_rates(tiny1,
                         ymd_hms("2022-03-03 00:00:00", tz = "UTC"),
                         ymd_hms("2022-03-01 00:00:00", tz = "UTC")),
  "window_end must be after window_start")
expect_error(
  estimate_arrival_rates(tiny1,
                         ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
                         ymd_hms("2022-03-02 12:00:00", tz = "UTC")),
  "whole number of days")

# ---- simulate_arrivals() ----

set.seed(1560)
t0 <- ymd_hms("2022-03-01 00:00:00", tz = "UTC")
constant_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                         rate = 3)

# empty interval and zero / NA rates give a correctly structured empty table
empty_sim <- simulate_arrivals(constant_rates, t0, t0)
expect_equal(nrow(empty_sim), 0)
expect_equal(names(empty_sim), c("origin", "destination", "arrival_time"))
expect_true(inherits(empty_sim$arrival_time, "POSIXct"))
expect_equal(nrow(simulate_arrivals(mutate(constant_rates, rate = 0),
                                    t0, t0 + days(10))), 0)
expect_equal(nrow(simulate_arrivals(mutate(constant_rates, rate = NA_real_),
                                    t0, t0 + days(10))), 0)

# constant rate 3 per hour for 100 days: about 7,200 arrivals, sorted, in range
const_sim <- simulate_arrivals(constant_rates, t0, t0 + days(100))
expect_true(abs(nrow(const_sim) - 7200) < 4 * sqrt(7200))
expect_true(all(const_sim$arrival_time >= t0 &
                const_sim$arrival_time < t0 + days(100)))
expect_false(is.unsorted(const_sim$arrival_time))

# thinning: rates 2 and 8 in hours 0 and 1 only
two_hour_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                         rate = c(2, 8, rep(0, 22)))
two_hour_sim <- simulate_arrivals(two_hour_rates, t0, t0 + days(100))
expect_true(all(hour(two_hour_sim$arrival_time) %in% c(0, 1)))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 0) - 200) < 4 * sqrt(200))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 1) - 800) < 4 * sqrt(800))

# invalid inputs
expect_error(simulate_arrivals(constant_rates, t0 + days(1), t0),
             "end_time must not be before start_time")
expect_error(simulate_arrivals(mutate(constant_rates, rate = -1),
                               t0, t0 + days(1)),
             "rates must be nonnegative")

cat("All checks passed.\n")
