# bike_functions.R
# Functions to estimate bike-share demand with a non-homogeneous Poisson
# process (NHPP), simulate requests, and compare placements of a fixed fleet.
#
# Pipeline:
#   load_bike_data() -> estimate_arrival_rates() -> clean_rates()
#   -> make_placements() (uses allocate_bikes())
#   -> simulate_days() (uses simulate_arrivals() and evaluate_placement())

library(tidyverse)


#' Read and clean the bike-share trip data
#'
#' Reads every column as text so station labels stay character, drops the
#' saved row index, and parses both time columns as clock times in `tz`.
#'
#' @param path path to a trip CSV with columns start_station, end_station,
#'   start_time, end_time and customer_type (like sample_bike.csv)
#' @param tz time zone used to read the clock times; use the same one for
#'   every function that reads hours of the day
#' @return tibble with character columns start_station, end_station and
#'   customer_type and POSIXct columns start_time and end_time
load_bike_data <- function(path, tz = "UTC") {

  # ---- input checks ----
  if (!is.character(path) || length(path) != 1 || !file.exists(path)) {
    stop("path must be the path of an existing file")
  }

  # read everything as text, then keep only the columns we use
  # (the unnamed first column is a saved row index)
  raw <- read_csv(path, col_types = cols(.default = col_character()),
                  name_repair = "unique_quiet")
  required_cols <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(required_cols %in% names(raw))) {
    stop("the file must have columns start_station, end_station, start_time, and end_time")
  }

  bikes <- raw |>
    select(any_of(c(required_cols, "customer_type"))) |>
    mutate(start_time = ymd_hms(start_time, tz = tz, quiet = TRUE),
           end_time = ymd_hms(end_time, tz = tz, quiet = TRUE))

  # every time must parse, and no trip may end before it starts
  if (any(is.na(bikes$start_time)) || any(is.na(bikes$end_time))) {
    stop("some start_time or end_time values could not be read as date-times")
  }
  if (any(bikes$end_time < bikes$start_time)) {
    stop("some trips end before they start")
  }
  bikes
}


#' Estimate hourly NHPP arrival rates for bike-share requests
#'
#' Rebuilds each station's bike inventory from the trips (Week 10 approach),
#' measures the fraction of each hour of the day that each origin had at
#' least one bike, and estimates rate = observed_rate / availability for every
#' origin-destination pair and hour.
#'
#' @param data data frame of trips with character columns start_station and
#'   end_station and POSIXct columns start_time and end_time
#' @param window_start POSIXct at the start of an hour; start of the
#'   observation window (included)
#' @param window_end POSIXct; end of the observation window (excluded); the
#'   window must cover a whole number of days
#' @return tibble with one row per origin, destination and hour (0-23) and
#'   columns origin, destination, hour, observed_rate (departures per day),
#'   availability (between 0 and 1) and rate (requests per hour, NA when
#'   availability is zero)
estimate_arrival_rates <- function(data, window_start, window_end) {

  # ---- input checks ----
  # stop if columns are missing, times are not complete date-times, or the
  # window is not a whole number of days starting on the hour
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

  # all trips (including those before the window) are used to rebuild the
  # inventory, so bikes placed before the window count toward availability
  trips <- data |>
    mutate(row_id = row_number(),
           start_station = as.character(start_station),
           end_station = as.character(end_station))

  # ---- Step 1 (Week 10): build the event table ----
  # "R" as start station adds a bike at end_station; "R" as end station
  # removes a bike from start_station. priority sets the order for tied
  # times: rebalancing additions, customer departures, customer arrivals,
  # rebalancing removals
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
  # one bin per clock hour in the window; overlap of each available period
  # with each bin, summed by station and hour of the day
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
  # only departures that start inside [window_start, window_end) count
  departures <- customer_trips |>
    filter(start_time >= window_start, start_time < window_end) |>
    transmute(origin = start_station, destination = end_station,
              hour = hour(start_time))

  observed <- departures |>
    count(origin, destination, hour)

  # ---- Step 6: combine into the rate table ----
  # every pair seen in the window gets all 24 hours; pairs never seen have
  # an implied rate of zero
  departures |>
    distinct(origin, destination) |>
    cross_join(tibble(hour = 0:23)) |>
    left_join(observed, by = c("origin", "destination", "hour")) |>
    left_join(availability, by = c("origin", "hour")) |>
    mutate(n = replace_na(n, 0),
           observed_rate = n / n_days,
           availability = replace_na(availability, 0),
           # rate cannot be estimated when the origin never had a bike
           rate = if_else(availability > 0, observed_rate / availability,
                          NA_real_)) |>
    select(origin, destination, hour, observed_rate, availability, rate) |>
    arrange(origin, destination, hour)
}


#' Replace missing and unstable hourly rates with a pooled pair rate
#'
#' An hour whose origin had bikes for less than `min_availability` of the
#' time (including zero, where the rate is NA) gets the pair's pooled rate:
#' all of the pair's observed departures per day divided by all of its
#' available hours per day. Other hours keep their estimated rate.
#'
#' @param rates data frame like the output of estimate_arrival_rates()
#' @param min_availability single number from 0 to 1; hours with
#'   availability below this value (and all hours with availability 0) are
#'   replaced
#' @return the rate table with columns origin, destination, hour,
#'   observed_rate, availability, rate (no NA values) and imputed (TRUE where
#'   the rate was replaced)
clean_rates <- function(rates, min_availability = 0.1) {

  # ---- input checks ----
  required_cols <- c("origin", "destination", "hour", "observed_rate",
                     "availability", "rate")
  if (!is.data.frame(rates) || !all(required_cols %in% names(rates))) {
    stop("rates must be a data frame like the output of estimate_arrival_rates()")
  }
  if (!is.numeric(min_availability) || length(min_availability) != 1 ||
      !is.finite(min_availability) || min_availability < 0 ||
      min_availability > 1) {
    stop("min_availability must be a single number between 0 and 1")
  }

  rates |>
    # an hour is reliable when the origin had bikes for enough of it
    mutate(reliable = availability > 0 & availability >= min_availability) |>
    group_by(origin, destination) |>
    # pooled rate = total departures per day / total available hours per day;
    # a ratio of totals, so one tiny availability cannot blow it up
    mutate(pooled_rate = if (sum(availability) > 0) {
      sum(observed_rate) / sum(availability)
    } else {
      0
    }) |>
    ungroup() |>
    mutate(imputed = !reliable,
           rate = if_else(reliable, rate, pooled_rate)) |>
    select(origin, destination, hour, observed_rate, availability, rate,
           imputed)
}


#' Simulate bike-share requests from an NHPP using thinning
#'
#' For each origin-destination pair, draws candidate times from a
#' homogeneous Poisson process with the pair's maximum hourly rate M and
#' keeps a candidate at time u with probability rate(hour of u) / M.
#'
#' @param rates data frame with columns origin, destination, hour (0-23) and
#'   rate (requests per hour); missing hours and NA rates count as 0
#' @param start_time POSIXct; start of the simulation (included)
#' @param end_time POSIXct; end of the simulation (excluded)
#' @return tibble with columns origin, destination and arrival_time, one row
#'   per simulated request sorted by arrival_time; zero rows if no requests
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

  # correctly structured empty table, returned if nothing is accepted
  empty_arrivals <- tibble(origin = character(),
                           destination = character(),
                           arrival_time = start_time[0])

  window_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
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

    # candidate arrivals from a homogeneous Poisson process with rate M,
    # in hours after start_time. Waiting times are drawn in batches (sums
    # of exponential waits) instead of one at a time, which is much faster
    # for long windows but gives the same process.
    candidate_hours <- numeric(0)
    last_hour <- 0
    repeat {
      n_draw <- ceiling(M * (window_hours - last_hour)) + 10
      new_hours <- last_hour + cumsum(rexp(n_draw, rate = M))
      candidate_hours <- c(candidate_hours, new_hours[new_hours < window_hours])
      # stop once a candidate reaches end_time
      if (new_hours[n_draw] >= window_hours) break
      last_hour <- new_hours[n_draw]
    }
    if (length(candidate_hours) == 0) next
    candidates <- start_time + candidate_hours * 3600

    # thinning: keep each candidate with probability rate(hour) / M,
    # which is always between 0 and 1 because M is the largest rate
    acceptance_probability <- hourly_rate[hour(candidates) + 1] / M
    if (any(acceptance_probability < 0 | acceptance_probability > 1)) {
      stop("acceptance probabilities must be between 0 and 1")
    }
    accepted <- runif(length(candidates)) < acceptance_probability

    if (any(accepted)) {
      pair_arrivals[[k]] <- tibble(origin = pairs$origin[k],
                                   destination = pairs$destination[k],
                                   arrival_time = candidates[accepted])
    }
  }

  # combine all pairs and sort by time
  bind_rows(c(list(empty_arrivals), pair_arrivals)) |>
    arrange(arrival_time)
}


#' Split a fleet across stations in proportion to weights
#'
#' Gives each station floor(share) bikes, where share = weight / total weight
#' x fleet_size, then hands the leftover bikes one at a time to the stations
#' with the largest remainders (ties go to the station listed first).
#'
#' @param weights named numeric vector of nonnegative weights, one per
#'   station, with a positive total
#' @param fleet_size single nonnegative whole number of bikes
#' @return named numeric vector of whole numbers of bikes per station that
#'   adds up to fleet_size
allocate_bikes <- function(weights, fleet_size) {

  # ---- input checks ----
  if (!is.numeric(weights) || is.null(names(weights)) ||
      any(is.na(weights)) || any(weights < 0) || sum(weights) <= 0) {
    stop("weights must be a named numeric vector of nonnegative values with a positive sum")
  }
  if (!is.numeric(fleet_size) || length(fleet_size) != 1 ||
      !is.finite(fleet_size) || fleet_size < 0 ||
      fleet_size != round(fleet_size)) {
    stop("fleet_size must be a single nonnegative whole number")
  }

  # exact (fractional) share of the fleet for each station
  share <- weights / sum(weights) * fleet_size
  # small tolerance so values like 9.9999999 count as 10
  bikes <- floor(share + 1e-9)

  # largest-remainder rounding; round() removes floating-point noise so that
  # equal remainders really tie and order() keeps the original station order
  leftover <- fleet_size - sum(bikes)
  if (leftover > 0) {
    remainder <- round(share - bikes, 9)
    extra <- order(remainder, decreasing = TRUE)[seq_len(leftover)]
    bikes[extra] <- bikes[extra] + 1
  }
  bikes
}


#' Create an even and a demand-based placement of the same fleet
#'
#' The even placement gives every station the same number of bikes (up to
#' one extra). The demand placement splits the fleet in proportion to each
#' station's expected requests per day: the sum of its 24 hourly rates over
#' all destinations.
#'
#' @param rates rate table with columns origin, destination, hour and rate
#'   and no NA rates (for example, the output of clean_rates())
#' @param stations character vector of all station labels to place bikes at
#' @param fleet_size single nonnegative whole number of bikes
#' @return named list with elements even and demand; each is a named numeric
#'   vector of bikes per station (names = stations) adding up to fleet_size
make_placements <- function(rates, stations, fleet_size) {

  # ---- input checks ----
  if (!is.data.frame(rates) ||
      !all(c("origin", "destination", "hour", "rate") %in% names(rates))) {
    stop("rates must be a data frame with columns origin, destination, hour, and rate")
  }
  if (any(is.na(rates$rate))) {
    stop("rates must not contain NA values; handle them first (see clean_rates())")
  }
  if (!is.character(stations) || length(stations) == 0 ||
      anyDuplicated(stations) > 0) {
    stop("stations must be a character vector of unique station labels")
  }
  if (!all(c(rates$origin, rates$destination) %in% stations)) {
    stop("every origin and destination in rates must be one of the stations")
  }

  # expected requests per day leaving each station (rate x 1 hour, summed)
  station_demand <- rates |>
    group_by(origin) |>
    summarize(daily_requests = sum(rate), .groups = "drop")

  # stations with no departures get weight 0 in the demand placement
  demand_weights <- setNames(rep(0, length(stations)), stations)
  demand_weights[station_demand$origin] <- station_demand$daily_requests

  list(even = allocate_bikes(setNames(rep(1, length(stations)), stations),
                             fleet_size),
       demand = allocate_bikes(demand_weights, fleet_size))
}


#' Serve one day of requests from a starting placement
#'
#' Goes through the requests in time order. A request is served if its
#' origin has at least one bike; the bike then arrives at the destination
#' immediately (no travel time). Otherwise the request is unserved and the
#' inventories do not change.
#'
#' @param placement named numeric vector of nonnegative whole numbers of
#'   bikes per station at the start of the day
#' @param requests data frame with columns origin, destination and
#'   arrival_time (like the output of simulate_arrivals())
#' @return named list with n_requests, n_served, n_unserved, served (logical
#'   vector, one entry per request in time order), final_inventory (named
#'   vector of bikes per station at the end) and lowest_inventory (smallest
#'   station count seen during the day)
evaluate_placement <- function(placement, requests) {

  # ---- input checks ----
  if (!is.numeric(placement) || is.null(names(placement)) ||
      any(is.na(placement)) || any(placement < 0) ||
      any(placement != round(placement))) {
    stop("placement must be a named vector of nonnegative whole numbers")
  }
  if (!is.data.frame(requests) ||
      !all(c("origin", "destination", "arrival_time") %in% names(requests))) {
    stop("requests must be a data frame with columns origin, destination, and arrival_time")
  }
  # consistent station labels: every request station must have a count
  if (!all(c(requests$origin, requests$destination) %in% names(placement))) {
    stop("every origin and destination in requests must be a station in placement")
  }

  # process requests in time order (pull out plain vectors for the loop)
  requests <- requests |> arrange(arrival_time)
  origins <- as.character(requests$origin)
  destinations <- as.character(requests$destination)

  inventory <- placement
  lowest <- min(inventory)
  served <- rep(NA, nrow(requests))

  for (i in seq_len(nrow(requests))) {
    o <- origins[i]
    d <- destinations[i]
    if (inventory[o] >= 1) {
      # served: a bike leaves the origin and reaches the destination at once
      # (for a same-station trip these two steps cancel out)
      inventory[o] <- inventory[o] - 1
      lowest <- min(lowest, inventory[o])
      inventory[d] <- inventory[d] + 1
      served[i] <- TRUE
    } else {
      # unserved: the origin is empty, so nothing changes
      served[i] <- FALSE
    }
  }

  list(n_requests = nrow(requests),
       n_served = sum(served),
       n_unserved = sum(!served),
       served = served,
       final_inventory = inventory,
       lowest_inventory = unname(lowest))
}


#' Compare placements over many simulated days with the same requests
#'
#' Simulates requests for n_days consecutive days in one call to
#' simulate_arrivals(), splits them by day, and evaluates every placement on
#' the same requests each day. Each day starts again from the placement.
#'
#' @param rates rate table with columns origin, destination, hour and rate
#' @param placements named list of placements (named vectors of bikes per
#'   station), such as the output of make_placements()
#' @param n_days single positive whole number of days to simulate
#' @param first_day POSIXct at midnight; the start of the first simulated day
#' @return tibble with one row per day and placement and columns day,
#'   placement, requests, served, unserved and prop_served
simulate_days <- function(rates, placements, n_days, first_day) {

  # ---- input checks ----
  if (!is.list(placements) || is.null(names(placements)) ||
      any(names(placements) == "")) {
    stop("placements must be a named list of placements")
  }
  if (!is.numeric(n_days) || length(n_days) != 1 || !is.finite(n_days) ||
      n_days < 1 || n_days != round(n_days)) {
    stop("n_days must be a single positive whole number")
  }
  if (!inherits(first_day, "POSIXct") || length(first_day) != 1) {
    stop("first_day must be a single date-time (POSIXct)")
  }

  # all days at once: counts on disjoint days of a Poisson process are
  # independent, so this is the same as simulating day by day
  all_requests <- simulate_arrivals(rates, first_day, first_day + days(n_days)) |>
    mutate(day = floor(as.numeric(difftime(arrival_time, first_day,
                                           units = "days"))) + 1)

  results <- vector("list", n_days)
  for (d in seq_len(n_days)) {
    day_requests <- all_requests |> filter(day == d)

    # every placement sees exactly the same requests on day d
    day_rows <- lapply(names(placements), function(p) {
      outcome <- evaluate_placement(placements[[p]], day_requests)
      tibble(day = d, placement = p, requests = outcome$n_requests,
             served = outcome$n_served, unserved = outcome$n_unserved)
    })
    results[[d]] <- bind_rows(day_rows)
  }

  bind_rows(results) |>
    mutate(prop_served = served / requests)
}
