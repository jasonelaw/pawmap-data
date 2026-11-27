as_freq <- function(x) {
  x |>
    as.data.frame() |>
    filter(Freq > 0)
}


calculate_map_totals <- function(stream_lyr) {
  map_total <- stream_lyr |>
    sf::st_drop_geometry() |>
    dplyr::count(
      watershed,
      subwatershed,
      in_forest_park,
      wt = length,
      name = "mapped_length"
    ) |>
    dplyr::arrange(watershed, subwatershed)
}

fct_as_logical <- function(x) {
  as.logical(as.numeric(x) - 1)
}

#' Estimate flow duration using survey and a heuristic for uncertain status
#'
#' Uses any assessed site. Considers `Ephemeral` sites as target for purposes
#' of estimate so that entire population of actual streams can be used in survey
#' estimate.
#'
#' @param data recon data with flow duration status
#' @param totals population totals for map strata: watershed, subwatershed,
#'   in_forest_park
estimate_stream_totals <- function(data, totals) {
  recon_target <- data |>
    filter(map_target, !is.na(target_population)) |>
    select(
      location_code,
      watershed,
      subwatershed,
      in_forest_park,
      is_stream
    )

  des <- svydesign(
    ids = ~1,
    data = recon_target,
    weights = rep(1, nrow(recon_target))
  ) |>
    postStratify(
      strata = ~ watershed + subwatershed + in_forest_park,
      population = totals |>
        units::drop_units() |>
        semi_join(
          y = recon_target,
          by = c("watershed", "subwatershed", "in_forest_park")
        ) |>
        rename(Freq = mapped_length),
      partial = TRUE
    )
  target_total <- svytable(
    ~ watershed + subwatershed + in_forest_park + is_stream,
    design = des
  )

  est_totals <- as.data.frame(
    target_total[,,, "TRUE"],
    responseName = "stream_length"
  ) |>
    filter(stream_length > 0) |>
    mutate(
      in_forest_park = as.logical(in_forest_park),
      stream_length = units::set_units(stream_length, km)
    ) |>
    arrange(watershed, subwatershed, in_forest_park)
  full_join(totals, est_totals)
}

max_duration <- function(x, lvls) {
  factor(
    x,
    level = levels(x),
    labels = str_replace(lvls, "/.+", ""),
    ordered = TRUE
  )
}

min_duration <- function(x, lvls) {
  factor(
    x,
    level = levels(x),
    labels = str_replace(lvls, ".+/", ""),
    ordered = TRUE
  )
}

# Ordinal logistic regression estimate of flow duration
estimate_duration_olr <- function(data, totals) {
  lvls <- c(
    "Ephemeral",
    "Intermittent/Ephemeral",
    "Intermittent",
    "Perennial/Intermittent",
    "Perennial"
  )
  stopifnot(
    hasName(data, c("watershed", "in_forest_park", "flow_duration")),
    is.logical(data$in_forest_park),
    is.factor(data$flow_duration),
    identical(
      levels(data$flow_duration),
      lvls
    )
  )

  # Create data for model
  data <- data |>
    filter(is_stream) |>
    mutate(
      subwatershed.in_forest_park = interaction(
        subwatershed,
        in_forest_park,
        drop = TRUE
      ),
      Y = rms::Ocens(
        a = min_duration(flow_duration, lvls),
        b = max_duration(flow_duration, lvls)
      )
    )

  # Create prediction grid for model
  grid <- data |>
    dplyr::distinct(
      watershed,
      subwatershed,
      in_forest_park,
      subwatershed.in_forest_park
    ) |>
    dplyr::mutate(x = as.character(1:n())) |>
    as.data.frame()

  g <- rmsb::blrm(
    Y ~ subwatershed.in_forest_park,
    data = data,
    iprior = 0,
    conc = 0.54,
    iter = 4000,
    sampling.args = list(cores = 4)
  )

  # iprior = 0,
  # conc = 0.54,
  # iter = 4000,

  pred_duration <- predict(g, grid, type = "fitted.ind")
  ret <- pred_duration |>
    left_join(grid, by = join_by(x == x)) |>
    mutate(y = stringr::str_replace(y, "Y=", "")) |>
    left_join(totals) |>
    mutate(
      target_length = round(stream_length * Mean, 1),
      target_length_lower = round(stream_length * Lower, 1),
      target_length_upper = round(stream_length * Upper, 1)
    ) |>
    rename(flow_duration = y) |>
    select(
      watershed,
      subwatershed,
      in_forest_park,
      mapped_length,
      stream_length,
      flow_duration,
      starts_with("target_length")
    )
  as_tibble(ret)
}
