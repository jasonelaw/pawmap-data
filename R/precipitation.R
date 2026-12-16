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
  cal <- pawmap_calendar("year", "minute", "datetime")
  start <- cal$start[1] - lubridate::period(1, "month")
  end <- cal$end[nrow(cal)]
  ds |>
    filter(
      dataSetLabel == "Primary",
      dataSetStartOfRecord <= end,
      start <= dataSetEndOfRecord
    ) |>
    select(
      locationIdentifier,
      dataSetIdentifier,
      dataSetStartOfRecord,
      dataSetEndOfRecord
    ) |>
    mutate(
      fetchFrom = pmax(dataSetStartOfRecord, start),
      fetchTo = pmin(dataSetEndOfRecord, end)
    ) |>
    sf::st_transform(2913L)
}

get_rain_data <- function(dataset) {
  webportal::export_dataset(
    dataset$dataSetIdentifier,
    startTime = lubridate::format_ISO8601(dataset$fetchFrom),
    endTime = lubridate::format_ISO8601(dataset$fetchTo),
    Interval = "Hourly",
    Step = 1
  ) |>
    select(
      locationIdentifier,
      startTime,
      endTime,
      numPoints,
      points
    )
}


get_event_rain <- function(events, rain, locations) {
  # Prepare table of events x nearest rain gauges with preference column
  event_rain <- locations |>
    sf::st_drop_geometry() |>
    select(location_code, nearest_rain) |>
    unnest_longer(nearest_rain, indices_to = "nearest_rain_preference") |>
    inner_join(
      events |>
        mutate(
          event_end = lubridate::ceiling_date(event_end, unit = "hour")
        ) |>
        select(location_code, event_identifier, event_end),
      by = "location_code",
      relationship = "many-to-many"
    )

  # Prepare rain and filter out bad data.
  rain <- rain |>
    filter(numPoints > 0) |>
    unnest(points) |>
    filter(!(gradeName %in% "UNUSABLE")) |>
    select(locationIdentifier, timestamp, value) |>
    mutate(
      ant_rain_4hr = RcppRoll::roll_sumr(value, 4),
      ant_rain_8hr = RcppRoll::roll_sumr(value, 8),
      ant_rain_12hr = RcppRoll::roll_sumr(value, 12),
      ant_rain_24hr = RcppRoll::roll_sumr(value, 24),
      ant_rain_48hr = RcppRoll::roll_sumr(value, 48),
      .by = locationIdentifier
    ) |>
    filter(
      !is.na(ant_rain_48hr)
    )

  event_rain |>
    inner_join(
      rain,
      by = join_by(nearest_rain == locationIdentifier, event_end == timestamp)
    ) |>
    slice_min(
      nearest_rain_preference,
      by = c(location_code, event_identifier, event_end)
    ) |>
    select(
      event_identifier,
      locationIdentifier = nearest_rain,
      starts_with("ant_rain_")
    ) |>
    nest_by(event_identifier, .key = "antecedent_rain")
}
