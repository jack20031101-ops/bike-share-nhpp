# bike_functions.R
# Functions to estimate and simulate bike-share requests with a
# non-homogeneous Poisson process (NHPP).

library(tidyverse)

#' Estimate hourly NHPP arrival rates for bike-share requests
#'
#' @description Reconstructs the bike inventory at every station from the
#' trip data (the Week 10 event-table approach), measures how much of each
#' hour of the day each origin station had at least one bike, and estimates
#' the request rate for every origin-destination pair and hour of the day.
#' Observed departures are adjusted for the time bikes were available:
#' rate = observed_rate / availability.
#'
#' @details Input checks: the function stops with an error if `data` is not a
#' data frame with columns start_station, end_station, start_time and
#' end_time; if the time columns are not date-times or contain missing
#' values; if the window limits are not single date-times; if window_end is
#' not after window_start; if window_start is not at the start of an hour; or
#' if the window does not cover a whole number of days. Rows with
#' start_station "R" add a bike to end_station at end_time (rebalancing);
#' rows with end_station "R" remove a bike from start_station at start_time.
#' All trips in the data, including those before the window, are used to
#' build the inventory, so bikes added before the window are counted.
#' Departures are counted only when start_time is in
#' [window_start, window_end). Origin-destination pairs with at least one
#' departure in the window are returned for all 24 hours; pairs that never
#' appear have an implied rate of zero.
#'
#' @param data data frame of trips with character columns start_station and
#' end_station and date-time (POSIXct) columns start_time and end_time
#' @param window_start POSIXct date-time at the start of an hour; the start
#' of the observation window (included)
#' @param window_end POSIXct date-time; the end of the observation window
#' (excluded). The window must cover a whole number of days.
#' @return tibble with one row per origin, destination and hour (0-23) and
#' columns origin (character), destination (character), hour (integer),
#' observed_rate (observed departures in that hour divided by the number of
#' days), availability (fraction of that hour's total observation time with
#' at least one bike at the origin, between 0 and 1) and rate (estimated
#' requests per hour, NA when availability is zero)
#'
#' @examples
#' bikes <- read_csv("sample_bike.csv",
#'                   col_types = cols(.default = col_character())) |>
#'   mutate(start_time = ymd_hms(start_time, tz = "UTC"),
#'          end_time = ymd_hms(end_time, tz = "UTC"))
#' rates <- estimate_arrival_rates(bikes,
#'                                 ymd_hms("2022-02-16 00:00:00", tz = "UTC"),
#'                                 ymd_hms("2022-02-22 00:00:00", tz = "UTC"))
estimate_arrival_rates <- function(data, window_start, window_end) {

  # ---- input checks ----
  required_cols <- c("start_station", "end_station", "start_time", "end_time")
  if (!is.data.frame(data) || !all(required_cols %in% names(data))) {
    stop("data must be a data frame with columns start_station, end_station, start_time, and end_time")
  }
  if (!inherits(data$start_time, "POSIXct") || !inherits(data$end_time, "POSIXct")) {
    stop("start_time and end_time must be date-times (POSIXct)")
  }
  if (any(is.na(data$start_time)) || any(is.na(data$end_time))) {
    stop("start_time and end_time must not contain missing values")
  }
  if (!inherits(window_start, "POSIXct") || !inherits(window_end, "POSIXct") ||
      length(window_start) != 1 || length(window_end) != 1) {
    stop("window_start and window_end must be single date-times (POSIXct)")
  }
  if (window_end <= window_start) {
    stop("window_end must be after window_start")
  }
  if (minute(window_start) != 0 || second(window_start) != 0) {
    stop("window_start must be at the start of an hour")
  }
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  if (abs(n_days - round(n_days)) > 1e-8) {
    stop("the observation window must cover a whole number of days")
  }
  n_days <- round(n_days)

  trips <- data |>
    mutate(row_id = row_number(),
           start_station = as.character(start_station),
           end_station = as.character(end_station))

  # ---- Step 1 (Week 10): build the event table ----
  # priority sets the order for tied times: rebalancing additions,
  # customer departures, customer arrivals, rebalancing removals
  customer_trips <- trips |>
    filter(start_station != "R", end_station != "R")

  events <- bind_rows(
    trips |>
      filter(start_station == "R") |>
      transmute(row_id, station = end_station, time = end_time,
                inventory_change = 1, priority = 1),
    customer_trips |>
      transmute(row_id, station = start_station, time = start_time,
                inventory_change = -1, priority = 2),
    customer_trips |>
      transmute(row_id, station = end_station, time = end_time,
                inventory_change = 1, priority = 3),
    trips |>
      filter(end_station == "R") |>
      transmute(row_id, station = start_station, time = start_time,
                inventory_change = -1, priority = 4)
  ) |>
    arrange(time, priority, row_id)

  # ---- Step 2 (Week 10): inventory of the affected station after each event ----
  stations <- sort(unique(events$station))
  counts <- setNames(rep(0, length(stations)), stations)
  station_count <- rep(NA_real_, nrow(events))
  for (i in seq_len(nrow(events))) {
    s <- events$station[i]
    counts[s] <- counts[s] + events$inventory_change[i]
    station_count[i] <- counts[s]
  }
  events$station_count <- station_count

  # ---- Step 3: periods when each station has at least one bike ----
  # the count after the last event at a given time holds until the
  # station's next event time; clip each period to the window
  available_periods <- events |>
    group_by(station, time) |>
    slice_tail(n = 1) |>
    group_by(station) |>
    arrange(time, .by_group = TRUE) |>
    mutate(period_end = lead(time, default = window_end)) |>
    ungroup() |>
    mutate(start = pmax(time, window_start),
           end = pmin(period_end, window_end)) |>
    filter(station_count >= 1, end > start) |>
    select(station, start, end)

  # ---- Step 4: available seconds in each hour of the day ----
  bin_starts <- window_start + 3600 * (0:(24 * n_days - 1))
  hour_bins <- tibble(bin_start = bin_starts,
                      bin_end = bin_starts + 3600,
                      hour = hour(bin_starts))

  availability <- available_periods |>
    cross_join(hour_bins) |>
    mutate(overlap = pmax(0, as.numeric(pmin(end, bin_end)) -
                             as.numeric(pmax(start, bin_start)))) |>
    group_by(station, hour) |>
    summarize(available_sec = sum(overlap), .groups = "drop") |>
    # pmin guards against tiny rounding errors from fractional seconds
    mutate(availability = pmin(available_sec / (n_days * 3600), 1)) |>
    select(origin = station, hour, availability)

  # ---- Step 5: observed departures per day in each hour ----
  departures <- customer_trips |>
    filter(start_time >= window_start, start_time < window_end) |>
    transmute(origin = start_station, destination = end_station,
              hour = hour(start_time))

  observed <- departures |>
    count(origin, destination, hour)

  # ---- Step 6: combine into the rate table ----
  departures |>
    distinct(origin, destination) |>
    cross_join(tibble(hour = 0:23)) |>
    left_join(observed, by = c("origin", "destination", "hour")) |>
    left_join(availability, by = c("origin", "hour")) |>
    mutate(n = replace_na(n, 0),
           observed_rate = n / n_days,
           availability = replace_na(availability, 0),
           rate = if_else(availability > 0, observed_rate / availability,
                          NA_real_)) |>
    select(origin, destination, hour, observed_rate, availability, rate) |>
    arrange(origin, destination, hour)
}


#' Simulate bike-share requests from an NHPP using thinning
#'
#' @description Simulates customer requests for every origin-destination
#' pair independently during the half-open interval [start_time, end_time).
#' For each pair, candidate arrivals come from a homogeneous Poisson process
#' with the pair's maximum hourly rate M (exponential waiting times with
#' rate M per hour). Each candidate at time u is kept with probability
#' rate(hour of u) / M.
#'
#' @details Input checks: the function stops with an error if `rates` is not
#' a data frame with columns origin, destination, hour and rate; if any hour
#' is outside 0-23; if any rate is negative; if the time limits are not
#' single date-times; or if end_time is before start_time. Hours missing
#' from the table and NA rates (hours where demand could not be estimated)
#' are treated as rate 0. Pairs whose maximum rate is 0 produce no arrivals.
#' Hours of the day are read in the time zone of start_time, which should
#' match the time zone used to estimate the rates.
#'
#' @param rates data frame like the output of estimate_arrival_rates(), with
#' columns origin, destination, hour (0-23) and rate (requests per hour)
#' @param start_time POSIXct date-time; start of the simulation (included)
#' @param end_time POSIXct date-time; end of the simulation (excluded)
#' @return tibble with columns origin (character), destination (character)
#' and arrival_time (POSIXct), one row per simulated request, sorted by
#' arrival_time; a tibble with these columns and zero rows if no requests
#' occur
#'
#' @examples
#' arrivals <- simulate_arrivals(rates,
#'                               ymd_hms("2022-02-22 00:00:00", tz = "UTC"),
#'                               ymd_hms("2022-02-23 00:00:00", tz = "UTC"))
simulate_arrivals <- function(rates, start_time, end_time) {

  # ---- input checks ----
  required_cols <- c("origin", "destination", "hour", "rate")
  if (!is.data.frame(rates) || !all(required_cols %in% names(rates))) {
    stop("rates must be a data frame with columns origin, destination, hour, and rate")
  }
  if (any(is.na(rates$hour)) || any(!(rates$hour %in% 0:23))) {
    stop("hour must be an integer from 0 to 23")
  }
  if (any(rates$rate < 0, na.rm = TRUE)) {
    stop("rates must be nonnegative")
  }
  if (!inherits(start_time, "POSIXct") || !inherits(end_time, "POSIXct") ||
      length(start_time) != 1 || length(end_time) != 1) {
    stop("start_time and end_time must be single date-times (POSIXct)")
  }
  if (end_time < start_time) {
    stop("end_time must not be before start_time")
  }

  # correctly structured empty table
  empty_arrivals <- tibble(origin = character(),
                           destination = character(),
                           arrival_time = start_time[0])

  pairs <- rates |>
    distinct(origin, destination)
  pair_arrivals <- vector("list", nrow(pairs))

  for (k in seq_len(nrow(pairs))) {
    pair_rates <- rates |>
      filter(origin == pairs$origin[k], destination == pairs$destination[k])

    # 24 hourly rates; missing hours and NA rates count as 0
    hourly_rate <- rep(0, 24)
    hourly_rate[pair_rates$hour + 1] <- replace_na(pair_rates$rate, 0)
    M <- max(hourly_rate)
    if (M == 0) next

    # candidate arrivals from a homogeneous Poisson process with rate M
    candidates <- start_time[0]
    candidate_time <- start_time
    repeat {
      waiting_hours <- rexp(1, rate = M)
      candidate_time <- candidate_time + waiting_hours * 3600
      if (candidate_time >= end_time) break
      candidates <- c(candidates, candidate_time)
    }
    if (length(candidates) == 0) next

    # thinning: keep each candidate with probability rate(hour) / M
    acceptance_probability <- hourly_rate[hour(candidates) + 1] / M
    accepted <- runif(length(candidates)) < acceptance_probability

    if (any(accepted)) {
      pair_arrivals[[k]] <- tibble(origin = pairs$origin[k],
                                   destination = pairs$destination[k],
                                   arrival_time = candidates[accepted])
    }
  }

  bind_rows(c(list(empty_arrivals), pair_arrivals)) |>
    arrange(arrival_time)
}
