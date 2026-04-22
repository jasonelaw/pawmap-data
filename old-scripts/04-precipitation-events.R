# PAWMAP Sample Event Rainfall -------------------------------------------------
#
# Author: Julia Bond, J Law
# October 2021

library(tidyverse)
library(BESdata)
library(sf)
library(RcppRoll)
library(odbc)

# Create a dataframe to hold the indices of the closet n columns for each row of
# distance matrix. In this case, we want the closest n rain gauges for each PAWMAP
# site
top_n_cols <- function(dst, ranks = 1:2) {
  dst_rnk <- matrixStats::rowRanks(dst, ties.method = "dense")
  index <- purrr::map(ranks, \(i) which(dst_rnk == i, arr.ind = TRUE))
  ret <- data.frame(row = 1:nrow(dst_rnk))
  for(i in 1:length(ranks)) {
    this <- as.data.frame(index[[i]])
    names(this)[2] <- sprintf("rank%s", ranks[i])
    ret <- dplyr::full_join(ret, this, by = "row")
  }
  ret
}

# Join the event table that has at least one field that contains Hydra h2_numbers
# with a rain table that has data for multiple rain gauges. The user can specify
# the event table field that contains h2_numbers. This is used to join rain from
# from multiple rain gauges so that missing values can be updated. 
join_events_rain <- function(event, rain, by_gauge) {
  by <- setNames(c("h2_number", "end_local"), c(by_gauge, "event_hour"))
  event  |>
    left_join(
      y = rain,
      by = by
    ) |>
    select(location_code, event_type, event_id, ant_rain_4hr:ant_rain_48hr)
}

## Get closest rain gauges to each location-------------------------------------
cli::cli_progress_step("Get PAWMAP location and rain gauge station spatial data")
nrg <- 9

pl <- read_sf(
  dsn = "output/01-locations.gpkg.zip", 
  query = r"(SELECT location_code, geom FROM "locations";)"
)
rl <- BESdata::read.rain.locations() |>
  filter(rain_sensor_active == "Yes")

cli::cli_progress_step("Get closest rain gauge to each location")
dst <- st_distance(pl, rl)
which_rgs <- top_n_cols(dst, ranks = 1:nrg)
which_rgs <- which_rgs |>
  mutate(across(starts_with("rank"), \(x) rl$h2_number[x]))
pl <- cbind(pl, which_rgs[,-1])

# It says it isn't down, but the the gauge looks wrong
# mutate(h2_number = ifelse(sample_code == "W21E241-06", 160, h2_number))

## PAWMAP Sample Events --------------------------------------------------------
events <- readr::read_csv("output/02-field-events.csv", locale = pdx_locale)

events <- events |>
  left_join(
    pl |> st_drop_geometry(),
    by = join_by(location_code)
  ) |>
  mutate(
    event_hour = lubridate::ceiling_date(event_end, unit = "hours")
  )

## Getting Rain ----------------------------------------------------------------
cli::cli_progress_step("Read rain data")

date_rng <- lubridate::as_date(range(events$event_end) + ddays(c(-5, 5)))

cache_path <- fs::path("cache/rain.parquet")
if (fs::file_exists(cache_path)){
  r <- arrow::read_parquet(cache_path)
} else {
  # full period hourly rain, takes approx. 15 mins to run
  r <- BESdata::read.rain(
    station = unique(rl$h2_number), 
    start = date_rng[1], 
    end = date_rng[2], 
    daypart = "hour", 
    interval = 1
  )
  r <- r |>
    as_tibble() |>
    select(h2_number, end_local, rainfall_amount_inches) |>
    group_by(h2_number) |>
    mutate(
      ant_rain_4hr  = roll_sumr(rainfall_amount_inches, 4),
      ant_rain_8hr  = roll_sumr(rainfall_amount_inches, 8),
      ant_rain_12hr = roll_sumr(rainfall_amount_inches, 12),
      ant_rain_24hr = roll_sumr(rainfall_amount_inches, 24),
      ant_rain_48hr = roll_sumr(rainfall_amount_inches, 48)
    )
  arrow::write_parquet(r, "cache/rain.parquet")
}

# Join Events and Rain ---------------------------------------------------------
cli::cli_progress_step(
  "Join events and rainfall - fill in any missing data with data from the next closest rain gauge"
)

events_precip <- join_events_rain(events, r, by_gauge = "rank1")
for (i in 2:nrg) {
  events_precip <- rows_patch(
    events_precip,
    events |> 
      join_events_rain(r, by_gauge = paste0("rank", i)),
    by = c("event_type", "event_id")
  )
}


still_missing <- which(is.na(events_precip$ant_rain_48hr))
if(length(still_missing) > 0) {
  cli::cli_alert_danger(
    "Rows {still_missing} are still missing from event precip table.", 
    "Try adding another further rain gauge."
  )
  cli::cli_progress_done(result = "failed")
}
cli::cli_progress_step("Write output file")
readr::write_csv(events_precip, file = "output/04-precipitation-events.csv")
cli::cli_progress_done()