# Bike-share NHPP functions

R functions for STAT 1560 Week 11 that model bike-share requests as a non-homogeneous Poisson process with hourly rates.

## Functions (`bike_functions.R`)

- `estimate_arrival_rates(data, window_start, window_end)`: estimates the hourly request rate for each origin-destination pair, adjusting observed departures for the time the origin station had bikes.
- `simulate_arrivals(rates, start_time, end_time)`: simulates requests from those rates using thinning.

`test_bike_functions.R` checks both functions on small examples.

## Example

Requires the tidyverse. The trip data are in `data/sample_bike.csv` (the file used in Week 10).

```r
source("bike_functions.R")

bikes <- read_csv("data/sample_bike.csv", col_types = cols(.default = col_character())) |>
  mutate(start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

rates <- estimate_arrival_rates(bikes,
                                ymd_hms("2022-02-16 00:00:00", tz = "UTC"),
                                ymd_hms("2022-02-22 00:00:00", tz = "UTC"))

arrivals <- simulate_arrivals(rates,
                              ymd_hms("2022-02-22 00:00:00", tz = "UTC"),
                              ymd_hms("2022-02-23 00:00:00", tz = "UTC"))
```
