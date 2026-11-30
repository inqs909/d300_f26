library(arrow)
library(tictoc)
library(lobstr)
library(readr)
library(dplyr)

## Download Data
# https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page

file.size("~/d300/yellow_tripdata_2025-01.parquet") / 1e6
file.size("~/d300/taxi.csv") / 1e6

tic()
taxi_parquet <- read_parquet("~/d300/yellow_tripdata_2025-01.parquet")
toc()
obj_size(taxi_parquet)

# write_csv(taxi_parquet, file = "~/d300/taxi.csv")

tic()
taxi_csv <- read_csv("~/d300/taxi.csv")
toc()
obj_size(taxi_csv)

tic()
taxi_open <- open_dataset(
  "~/d300/yellow_tripdata_2025-01.parquet",
  format = "parquet"
)
toc()
obj_size(taxi_open)


## Basic Example

tic()
taxi_mean_parquet <- taxi_parquet |>
  summarize(mean = mean(total_amount)) |>
  collect()
toc()

obj_size(taxi_mean_parquet)

tic()
taxi_mean_csv <- taxi_csv |>
  summarize(mean = mean(total_amount))
toc()
obj_size(taxi_mean_csv)

tic()
taxi_mean_open <- taxi_open |>
  summarize(mean = mean(total_amount)) |>
  collect()
toc()
obj_size(taxi_mean_open)


## Adv Example
arrow_ex <- function(i) {
  summary_arrow <- taxi_parquet |>
    select(passenger_count, trip_distance, total_amount) |>
    filter(
      passenger_count > 0,
      trip_distance > 0,
      total_amount > 0
    ) |>
    mutate(
      trip_type = if_else(trip_distance >= 5, "Long", "Short")
    ) |>
    group_by(passenger_count, trip_type) |>
    summarise(
      trips = n(),
      mean_distance = mean(trip_distance, na.rm = TRUE),
      mean_total_amount = mean(total_amount, na.rm = TRUE),
      total_payments = sum(total_amount, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(passenger_count, trip_type) |>
    collect()
  return(summary_arrow)
}

csv_ex <- function(i) {
  summary_csv <- taxi_csv |>
    select(passenger_count, trip_distance, total_amount) |>
    filter(
      passenger_count > 0,
      trip_distance > 0,
      total_amount > 0
    ) |>
    mutate(
      trip_type = if_else(trip_distance >= 5, "Long", "Short")
    ) |>
    group_by(passenger_count, trip_type) |>
    summarise(
      trips = n(),
      mean_distance = mean(trip_distance, na.rm = TRUE),
      mean_total_amount = mean(total_amount, na.rm = TRUE),
      total_payments = sum(total_amount, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(passenger_count, trip_type)
  return(summary_csv)
}


arrow_open <- function(i) {
  # Build the query
  taxi_query <- taxi_open |>
    select(passenger_count, trip_distance, total_amount) |>
    filter(
      passenger_count > 0,
      trip_distance > 0,
      total_amount > 0
    ) |>
    mutate(
      trip_type = if_else(trip_distance >= 5, "Long", "Short")
    ) |>
    group_by(passenger_count, trip_type) |>
    summarise(
      trips = n(),
      mean_distance = mean(trip_distance, na.rm = TRUE),
      mean_total_amount = mean(total_amount, na.rm = TRUE),
      total_payments = sum(total_amount, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(passenger_count, trip_type)

  # Execute the query and bring only the summary into R
  taxi_summary <- taxi_query |>
    collect()
  return(taxi_summary)
}


## Bench Marking

results <- bench::mark(
  arrow = arrow_ex(2),
  csv = csv_ex(2),
  arrow_open = arrow_open(2),
  iterations = 5,
  check = TRUE,
  filter_gc = FALSE
)

results |>
  select(expression, median, mem_alloc)


## Parallel Processing
par_fun <- function(i) {
  x <- rnorm(1000000)
  return(mean(x))
}

tic()
results <- lapply(1:100, par_fun) |> unlist()
toc()

library(future)
library(future.apply)

plan(multisession, workers = 4)


tic()
par_res <- future_lapply(1:100, par_fun, future.seed = TRUE)
toc()

plan(sequential)


profvis::profvis(arrow_open(2))
