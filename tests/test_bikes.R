# tests/test_bikes.R
# Checks for every function in bike_functions.R on small examples with
# answers that can be calculated by hand.
# Run from the main project folder: Rscript tests/test_bikes.R

library(tidyverse)
library(testthat)
source("bike_functions.R")

t0 <- ymd_hms("2022-03-01 00:00:00", tz = "UTC")


# ---- load_bike_data() ----

# a tiny file in the same layout as sample_bike.csv (saved row index first)
tiny_file <- tempfile(fileext = ".csv")
writeLines(c('"","start_station","end_station","start_time","end_time","customer_type"',
             '"1","R",4,2022-02-15 00:00:01,2022-02-15 00:00:01,"None"',
             '"2",4,10,2022-02-15 08:00:00,2022-02-15 08:12:30,"Subscriber"'),
           tiny_file)
tiny_loaded <- load_bike_data(tiny_file)
expect_equal(names(tiny_loaded),
             c("start_station", "end_station", "start_time", "end_time",
               "customer_type"))
expect_type(tiny_loaded$start_station, "character")   # labels stay text
expect_equal(tiny_loaded$end_station, c("4", "10"))
expect_true(inherits(tiny_loaded$start_time, "POSIXct"))
expect_equal(hour(tiny_loaded$start_time[2]), 8)       # clock time kept
expect_error(load_bike_data("no_such_file.csv"), "existing file")


# ---- estimate_arrival_rates() ----

# Example 1: two-day window; A has bikes 08:00-09:00 on day 1 only and one
# departure A -> B at 08:30. Day 2 has no trips. Hour 8: observed 1/2 = 0.5,
# availability 3600/7200 = 0.5, rate 0.5/0.5 = 1. All other hours:
# availability 0, rate NA.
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
tiny1_rates <- estimate_arrival_rates(tiny1, t0, t0 + days(2))
expect_equal(nrow(tiny1_rates), 24)
expect_equal(tiny1_rates$observed_rate[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$availability[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$rate[tiny1_rates$hour == 8], 1)
expect_equal(sum(is.na(tiny1_rates$rate)), 23)

# Example 2: five bikes placed at A before a one-day window; three
# departures A -> B in hour 10 on March 1 and one on March 2 (outside the
# window). A always has a bike, so availability is 1 everywhere; rate 3 in
# hour 10 and 0 elsewhere.
tiny2 <- tibble(
  start_station = c(rep("R", 5), rep("A", 4)),
  end_station   = c(rep("A", 5), rep("B", 4)),
  start_time = ymd_hms(c(rep("2022-02-28 12:00:00", 5),
                         "2022-03-01 10:05:00", "2022-03-01 10:20:00",
                         "2022-03-01 10:40:00", "2022-03-02 10:15:00"),
                       tz = "UTC")
)
tiny2$end_time <- tiny2$start_time
tiny2_rates <- estimate_arrival_rates(tiny2, t0, t0 + days(1))
expect_true(all(tiny2_rates$availability == 1))
expect_equal(tiny2_rates$rate[tiny2_rates$hour == 10], 3)
expect_equal(sum(tiny2_rates$rate), 3)

# Example 3: same trips, three-day window (March 1-3). Hour 10 now has four
# departures (three on March 1, one on March 2) and March 3 has none:
# observed rate 4 / 3 days = 4/3. A still always has a bike, so rate = 4/3.
tiny3_rates <- estimate_arrival_rates(tiny2, t0, t0 + days(3))
expect_equal(tiny3_rates$observed_rate[tiny3_rates$hour == 10], 4 / 3)
expect_equal(tiny3_rates$rate[tiny3_rates$hour == 10], 4 / 3)

# invalid inputs
expect_error(estimate_arrival_rates(tiny1, t0 + days(2), t0),
             "window_end must be after window_start")
expect_error(estimate_arrival_rates(tiny1, t0, t0 + hours(36)),
             "whole number of days")


# ---- clean_rates() ----

# Pair A -> B: availability 1 in hours 0-21, 0.02 in hour 22 (one departure
# per two days gives an unstable rate of 25) and 0 in hour 23 (NA).
# Observed: 2 per day in hour 8 and 0.5 per day in hour 22.
# Pooled rate = (2 + 0.5) / (22 + 0.02) = 2.5 / 22.02.
raw_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                    observed_rate = c(rep(0, 8), 2, rep(0, 13), 0.5, 0),
                    availability = c(rep(1, 22), 0.02, 0)) |>
  mutate(rate = if_else(availability > 0, observed_rate / availability,
                        NA_real_))
expect_equal(raw_rates$rate[raw_rates$hour == 22], 25)

cleaned <- clean_rates(raw_rates, min_availability = 0.1)
pooled <- 2.5 / 22.02
expect_false(any(is.na(cleaned$rate)))
expect_equal(cleaned$rate[cleaned$hour == 8], 2)          # kept
expect_equal(cleaned$rate[cleaned$hour == 22], pooled)    # unstable -> pooled
expect_equal(cleaned$rate[cleaned$hour == 23], pooled)    # NA -> pooled
expect_equal(cleaned$imputed, raw_rates$hour %in% c(22, 23))

# with min_availability = 0 only the NA hour is replaced
cleaned0 <- clean_rates(raw_rates, min_availability = 0)
expect_equal(cleaned0$rate[cleaned0$hour == 22], 25)
expect_equal(cleaned0$rate[cleaned0$hour == 23], pooled)
expect_error(clean_rates(raw_rates, min_availability = 2), "between 0 and 1")


# ---- simulate_arrivals() ----

set.seed(1560)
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

# thinning: rates 2 and 8 in hours 0 and 1 only, so acceptance
# probabilities are 2/8, 8/8 and 0; arrivals only in hours 0 and 1, about 1:4
two_hour_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                         rate = c(2, 8, rep(0, 22)))
two_hour_sim <- simulate_arrivals(two_hour_rates, t0, t0 + days(100))
expect_true(all(hour(two_hour_sim$arrival_time) %in% c(0, 1)))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 0) - 200) < 4 * sqrt(200))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 1) - 800) < 4 * sqrt(800))

# stations: only pairs with a positive rate appear, labels unchanged
mixed_rates <- bind_rows(
  tibble(origin = "A", destination = "B", hour = 0:23,
         rate = if_else(0:23 %in% 8:9, 2, 0)),                   # 4 per day
  tibble(origin = "B", destination = "A", hour = 0:23, rate = 1), # 24 per day
  tibble(origin = "C", destination = "A", hour = 0:23, rate = 0)  # 0 per day
)
mixed_sim <- simulate_arrivals(mixed_rates, t0, t0 + days(5))
expect_true(all(paste(mixed_sim$origin, mixed_sim$destination) %in%
                c("A B", "B A")))
expect_true(all(hour(mixed_sim$arrival_time[mixed_sim$origin == "A"]) %in% 8:9))

# average count over repeated one-day simulations vs. the expected 4 + 24 = 28
n_reps <- 200
daily_counts <- rep(NA_real_, n_reps)
for (r in seq_len(n_reps)) {
  daily_counts[r] <- nrow(simulate_arrivals(mixed_rates, t0, t0 + days(1)))
}
expect_true(abs(mean(daily_counts) - 28) < 4 * sqrt(28 / n_reps))

# invalid inputs
expect_error(simulate_arrivals(constant_rates, t0 + days(1), t0),
             "end_time must not be before start_time")
expect_error(simulate_arrivals(mutate(constant_rates, rate = -1),
                               t0, t0 + days(1)),
             "rates must be nonnegative")


# ---- allocate_bikes() and make_placements() ----

# 10 bikes over 3 equal stations: 3 each plus 1 leftover to the first
expect_equal(allocate_bikes(c(A = 1, B = 1, C = 1), 10), c(A = 4, B = 3, C = 3))
# shares 10/3, 5/3, 0 -> floors 3, 1, 0; leftover goes to B (remainder 2/3)
expect_equal(allocate_bikes(c(A = 2, B = 1, C = 0), 5), c(A = 3, B = 2, C = 0))
expect_equal(sum(allocate_bikes(c(A = 0.3, B = 0.5, C = 0.2), 224)), 224)
expect_error(allocate_bikes(c(A = 0, B = 0), 5), "positive sum")
expect_error(allocate_bikes(c(A = 1), 2.5), "whole number")

# A sends 2 per hour in hour 8 (2 per day), B sends 1 per hour in hour 9
# (1 per day), C sends nothing: demand weights 2:1:0 of 9 bikes -> 6, 3, 0
place_rates <- tibble(origin = c("A", "B"), destination = c("B", "A"),
                      hour = c(8, 9), rate = c(2, 1))
tiny_placements <- make_placements(place_rates, c("A", "B", "C"), 9)
expect_equal(tiny_placements$even, c(A = 3, B = 3, C = 3))
expect_equal(tiny_placements$demand, c(A = 6, B = 3, C = 0))
expect_error(make_placements(mutate(place_rates, rate = NA), c("A", "B", "C"), 9),
             "must not contain NA")
expect_error(make_placements(place_rates, c("A", "C"), 9),
             "must be one of the stations")


# ---- evaluate_placement() ----

# Hand trace with A = 1, B = 0, C = 1 bikes:
#   08:00 B -> A  B is empty            -> unserved   (A1 B0 C1)
#   08:05 A -> B  served                -> A0 B1 C1
#   08:10 A -> C  A is empty            -> unserved
#   08:15 C -> C  same-station, served  -> A0 B1 C1 (no change)
#   08:20 B -> A  served                -> A1 B0 C1
tiny_requests <- tibble(
  origin      = c("B", "A", "A", "C", "B"),
  destination = c("A", "B", "C", "C", "A"),
  arrival_time = t0 + hours(8) + minutes(c(0, 5, 10, 15, 20))
)
tiny_placement <- c(A = 1, B = 0, C = 1)
tiny_outcome <- evaluate_placement(tiny_placement, tiny_requests)
expect_equal(tiny_outcome$served, c(FALSE, TRUE, FALSE, TRUE, TRUE))
expect_equal(tiny_outcome$n_served, 3)
expect_equal(tiny_outcome$n_unserved, 2)
expect_equal(tiny_outcome$final_inventory, c(A = 1, B = 0, C = 1))
expect_equal(tiny_outcome$lowest_inventory, 0)

# requests given out of order are processed in time order
shuffled_outcome <- evaluate_placement(tiny_placement, tiny_requests[5:1, ])
expect_equal(shuffled_outcome$served, tiny_outcome$served)

# no requests: nothing served, inventory unchanged
no_requests <- evaluate_placement(tiny_placement, tiny_requests[0, ])
expect_equal(no_requests$n_requests, 0)
expect_equal(no_requests$final_inventory, tiny_placement)

# inconsistent station labels and invalid placements
expect_error(evaluate_placement(c(A = 1, B = 0), tiny_requests),
             "must be a station in placement")
expect_error(evaluate_placement(c(A = -1, B = 0, C = 1), tiny_requests),
             "nonnegative whole numbers")

# larger random example: nonnegative inventories, bikes conserved, and
# served + unserved = total requests
set.seed(1560)
random_requests <- simulate_arrivals(mixed_rates, t0, t0 + days(3))
random_placement <- c(A = 2, B = 1, C = 0)
random_outcome <- evaluate_placement(random_placement, random_requests)
expect_true(random_outcome$lowest_inventory >= 0)
expect_true(all(random_outcome$final_inventory >= 0))
expect_equal(sum(random_outcome$final_inventory), sum(random_placement))
expect_equal(random_outcome$n_served + random_outcome$n_unserved,
             nrow(random_requests))


# ---- simulate_days() ----

# two placements see the same requests each day; a placement with plenty
# of bikes everywhere serves every request
set.seed(1560)
day_results <- simulate_days(mixed_rates,
                             list(small = c(A = 1, B = 0, C = 0),
                                  large = c(A = 50, B = 50, C = 50)),
                             n_days = 5, first_day = t0)
expect_equal(nrow(day_results), 10)
same_requests <- day_results |>
  group_by(day) |>
  summarize(n_totals = n_distinct(requests))
expect_true(all(same_requests$n_totals == 1))
expect_equal(day_results$served + day_results$unserved, day_results$requests)
expect_true(all(day_results$unserved[day_results$placement == "large"] == 0))
expect_error(simulate_days(mixed_rates, list(c(A = 1)), 5, t0), "named list")

cat("All checks passed.\n")
