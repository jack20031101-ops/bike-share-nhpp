# run_analysis.R
# Compare an even and a demand-based placement of the bike fleet.
# Run from the main project folder: Rscript run_analysis.R
# Writes tables and figures to results/.

library(tidyverse)
source("bike_functions.R")

# ---- settings (all choices in one place) ----
data_path        <- "data/sample_bike.csv"
time_zone        <- "UTC"     # same zone for reading data and simulating
window_start     <- ymd_hms("2022-02-16 00:00:00", tz = time_zone)
window_end       <- ymd_hms("2022-02-22 00:00:00", tz = time_zone)  # excluded
first_sim_day    <- window_end   # simulate days after the observation window
fleet_size       <- 224          # bikes placed by rebalancing in the data
min_availability <- 0.1          # hours with less availability get the pooled rate
n_days           <- 150          # simulated days
seed             <- 1560
results_dir      <- "results"

set.seed(seed)
dir.create(results_dir, showWarnings = FALSE)


# ---- 1. import and clean the data ----
bikes <- load_bike_data(data_path, tz = time_zone)

# all station labels except the rebalancing code "R"
stations <- setdiff(unique(c(bikes$start_station, bikes$end_station)), "R")
stations <- stations[order(as.numeric(stations))]

# check the fleet size against the data: every bike enters through a
# rebalancing addition and none are removed
n_added <- sum(bikes$start_station == "R")
n_removed <- sum(bikes$end_station == "R")
stopifnot(n_added - n_removed == fleet_size)


# ---- 2. estimate hourly rates and handle NA / unstable rates ----
raw_rates <- estimate_arrival_rates(bikes, window_start, window_end)
rates <- clean_rates(raw_rates, min_availability = min_availability)

# record which rates were replaced and how
imputed_rates <- raw_rates |>
  rename(raw_rate = rate) |>
  left_join(rates |> select(origin, destination, hour, rate, imputed),
            by = c("origin", "destination", "hour")) |>
  filter(imputed)
write_csv(imputed_rates, file.path(results_dir, "imputed_rates.csv"))

rate_totals <- tibble(
  version = c("raw (NA dropped)", "cleaned"),
  expected_requests_per_day = c(sum(raw_rates$rate, na.rm = TRUE),
                                sum(rates$rate)),
  n_NA = c(sum(is.na(raw_rates$rate)), sum(is.na(rates$rate))),
  n_replaced = c(0, sum(rates$imputed))
)
write_csv(rate_totals, file.path(results_dir, "rate_totals.csv"))


# ---- 3. create the two placements ----
placements <- make_placements(rates, stations, fleet_size)

station_demand <- rates |>
  group_by(station = origin) |>
  summarize(expected_departures = sum(rate), .groups = "drop")
station_arrivals <- rates |>
  group_by(station = destination) |>
  summarize(expected_arrivals = sum(rate), .groups = "drop")

placement_table <- tibble(station = stations,
                          even = unname(placements$even),
                          demand = unname(placements$demand)) |>
  left_join(station_demand, by = "station") |>
  left_join(station_arrivals, by = "station") |>
  mutate(across(c(expected_departures, expected_arrivals),
                \(x) round(replace_na(x, 0), 1)))
write_csv(placement_table, file.path(results_dir, "placements.csv"))


# ---- 4. small example: one simulated day through every function ----
one_day <- simulate_arrivals(rates, first_sim_day, first_sim_day + days(1))
one_day_even <- evaluate_placement(placements$even, one_day)
one_day_demand <- evaluate_placement(placements$demand, one_day)
stopifnot(one_day_even$n_served + one_day_even$n_unserved == nrow(one_day),
          sum(one_day_demand$final_inventory) == fleet_size)


# ---- 5. compare placements over many days with the same requests ----
daily_results <- simulate_days(rates, placements, n_days, first_sim_day)
write_csv(daily_results, file.path(results_dir, "daily_results.csv"))

# mean served / unserved per day with 95% t confidence intervals
summary_by_placement <- daily_results |>
  group_by(placement) |>
  summarize(days = n(),
            mean_requests = mean(requests),
            mean_served = mean(served),
            sd_served = sd(served),
            ci_low = mean_served - qt(0.975, days - 1) * sd_served / sqrt(days),
            ci_high = mean_served + qt(0.975, days - 1) * sd_served / sqrt(days),
            mean_unserved = mean(unserved),
            mean_prop_served = mean(prop_served),
            .groups = "drop")
write_csv(summary_by_placement, file.path(results_dir, "summary_by_placement.csv"))

# paired comparison: both placements saw the same requests on each day
paired <- daily_results |>
  select(day, placement, served) |>
  pivot_wider(names_from = placement, values_from = served) |>
  mutate(difference = demand - even)
paired_test <- t.test(paired$demand, paired$even, paired = TRUE)

paired_comparison <- tibble(
  mean_difference = mean(paired$difference),
  sd_difference = sd(paired$difference),
  ci_low = paired_test$conf.int[1],
  ci_high = paired_test$conf.int[2],
  t_statistic = unname(paired_test$statistic),
  p_value = paired_test$p.value,
  days_demand_better = sum(paired$difference > 0),
  days_tied = sum(paired$difference == 0),
  days_even_better = sum(paired$difference < 0)
)
write_csv(paired_comparison, file.path(results_dir, "paired_comparison.csv"))


# ---- 6. figures ----
# bikes per station under each placement
placement_plot <- placement_table |>
  pivot_longer(c(even, demand), names_to = "placement", values_to = "bikes") |>
  mutate(station = factor(station, levels = stations)) |>
  ggplot(aes(x = station, y = bikes, fill = placement)) +
  geom_col(position = "dodge") +
  labs(x = "Station", y = "Bikes at start of day",
       title = "Even vs. demand-based placement of 224 bikes")
ggsave(file.path(results_dir, "placements.png"), placement_plot,
       width = 7, height = 4, dpi = 150)

# daily difference in requests served (demand minus even)
difference_plot <- ggplot(paired, aes(x = difference)) +
  geom_histogram(binwidth = 5, fill = "gray70", color = "white") +
  geom_vline(xintercept = 0, color = "black") +
  geom_vline(xintercept = mean(paired$difference), color = "red") +
  labs(x = "Requests served per day: demand minus even",
       y = "Simulated days",
       title = "Paired daily difference (red line = mean)")
ggsave(file.path(results_dir, "served_difference.png"), difference_plot,
       width = 7, height = 4, dpi = 150)

cat("Analysis finished; results written to", results_dir, "\n")
print(summary_by_placement)
print(paired_comparison)
