# Bike-share NHPP functions

This repository contains R functions to model when users request bike-share
trips with a non-homogeneous Poisson process (NHPP) whose rate is constant
within each hour of the day and repeats every day.

## Functions (`bike_functions.R`)

- `estimate_arrival_rates(data, window_start, window_end)`: rebuilds each
  station's bike inventory from the trip data, measures the fraction of each
  hour that each origin station had at least one bike, and estimates the
  hourly request rate for every origin-destination pair as
  `observed departures per day / availability`. Returns a table with columns
  `origin`, `destination`, `hour`, `observed_rate`, `availability`, and
  `rate` (`NA` when the origin was never available in that hour).
- `simulate_arrivals(rates, start_time, end_time)`: uses the rate table to
  simulate requests in `[start_time, end_time)` for each origin-destination
  pair independently, using thinning. Returns a table with columns `origin`,
  `destination`, and `arrival_time`.

`test_bike_functions.R` contains checks on small examples with known answers.

## Example

Requires the **tidyverse** package (dplyr 1.1.0 or later) and the trip data
file `sample_bike.csv`.

```r
source("bike_functions.R")

bikes <- read_csv("sample_bike.csv",
                  col_types = cols(.default = col_character())) |>
  mutate(start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

# estimate rates from six complete days, Feb 16-21, 2022
rates <- estimate_arrival_rates(bikes,
                                ymd_hms("2022-02-16 00:00:00", tz = "UTC"),
                                ymd_hms("2022-02-22 00:00:00", tz = "UTC"))

# simulate one day of requests
set.seed(1560)
arrivals <- simulate_arrivals(rates,
                              ymd_hms("2022-02-22 00:00:00", tz = "UTC"),
                              ymd_hms("2022-02-23 00:00:00", tz = "UTC"))
head(arrivals)
```

To run the checks: `source("test_bike_functions.R")`.
