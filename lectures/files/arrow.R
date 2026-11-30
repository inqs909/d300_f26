library(arrow)
library(tictoc)
library(lobstr)
library(readr)
library(dplyr)


tic()
taxi_parquet <- read_parquet("~/Downloads/yellow_tripdata_2025-01.parquet")
toc()

obj_size(taxi_parquet)

tic()
taxi_csv <- read_csv("~/Downloads/taxi.csv")
toc()

obj_size(taxi_csv)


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

