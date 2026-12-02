top_n_cols <- function(dst, ranks = 1:2) {
  dst_rnk <- matrixStats::rowRanks(dst, ties.method = "dense")
  index <- purrr::map(ranks, \(i) which(dst_rnk == i, arr.ind = TRUE))
  ret <- data.frame(row = 1:nrow(dst_rnk))
  for (i in 1:length(ranks)) {
    this <- as.data.frame(index[[i]])
    names(this)[2] <- sprintf("rank%s", ranks[i])
    ret <- dplyr::full_join(ret, this, by = "row")
  }
  ret
}

get_n_nearest <- function(d, n, include_self = FALSE) {
  m <- as.matrix(d)
  if (!include_self && nrow(m) == ncol(m)) {
    diag(m) <- Inf
  }
  m <- matrixStats::rowRanks(m, ties.method = "dense")
  ret <- lapply(1:nrow(m), \(x) colnames(m)[order(m[x, ])[seq_len(n)]])
  vctrs::as_list_of(ret)
}

# Join the event table that has at least one field that contains Hydra h2_numbers
# with a rain table that has data for multiple rain gauges. The user can specify
# the event table field that contains h2_numbers. This is used to join rain from
# from multiple rain gauges so that missing values can be updated.
join_events_rain <- function(event, rain, by_gauge) {
  by <- setNames(c("h2_number", "end_local"), c(by_gauge, "event_hour"))
  event |>
    left_join(
      y = rain,
      by = by
    ) |>
    select(location_code, event_type, event_id, ant_rain_4hr:ant_rain_48hr)
}

## Get closest rain gauges to each location-------------------------------------

get_closest_rain <- function(locations, gauges, n) {
  cli::cli_progress_step("Get closest rain gauge to each location")
  dst <- st_distance(locations, gauges)
  rownames(dst) <- locations$location_code
  colnames(dst) <- gauges$locationIdentifier
  get_n_nearest(dst, n = n)
}


get_rain_datasets <- function() {
  ds <- webportal::get_map_datasets(parameter = "Precip Increm")
  ds |>
    filter(dataSetLabel == "Primary") |>
    sf::st_transform(2913L)
}

get_rain_data <- function(dataset) {
  webportal::export_dataset(
    dataset$dataSetIdentifier,
    startTime = "2010-06-20T00:00:00-08:00",
    endTime = format_ISO8601(Sys.time(), usetz = TRUE),
    Interval = "Hourly",
    Step = 1
  )
}


get_event_rain <- function(events, rain, locations) {
  ev <- events |>
    mutate(
      event_end = lubridate::ceiling_date(event_end, unit = "hour")
    ) |>
    distinct(location_code, event_identifier, event_end)

  l <- locations |>
    select(location_code, nearest_rain) |>
    sf::st_drop_geometry() |>
    unnest(nearest_rain) |>
    mutate(order = row_number(), .by = location_code) |>
    full_join(ev, by = "location_code", relationship = "many-to-many")

  r <- rain |>
    select(locationIdentifier, points) |>
    unnest(points) |>
    filter(gradeCode >= 100) |>
    select(locationIdentifier, timestamp, value)
  r <- r |>
    full_join(
      expand_grid(
        locationIdentifier = unique(r$locationIdentifier),
        timestamp = seq(min(r$timestamp), max(r$timestamp), by = "1 hour")
      ),
      by = c("locationIdentifier", "timestamp")
    ) |>
    arrange(locationIdentifier, timestamp) |>
    mutate(
      ant_rain_4hr = roll_sumr(value, 4),
      ant_rain_8hr = roll_sumr(value, 8),
      ant_rain_12hr = roll_sumr(value, 12),
      ant_rain_24hr = roll_sumr(value, 24),
      ant_rain_48hr = roll_sumr(value, 48),
      .by = locationIdentifier
    ) |>
    filter(
      !is.na(ant_rain_48hr)
    )

  tmp <- l |>
    inner_join(
      r,
      by = join_by(nearest_rain == locationIdentifier, event_end == timestamp)
    ) |>
    filter(!is.na(value)) |>
    #group_by(location_code, event_end) |>
    #group_split() |>
    slice_min(order, by = c(location_code, event_identifier, event_end))
}
