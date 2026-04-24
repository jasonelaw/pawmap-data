estimate_duration_rough <- function(x) {
  
}

max_duration <- function(x) {
  factor(x, 
         level = levels(x), 
         labels = str_replace(lvls, "/.+", ""), 
         ordered = TRUE
  )
}

min_duration <- function(x) {
  factor(x, 
         level = levels(x), 
         labels = str_replace(lvls, ".+/", ""), 
         ordered = TRUE
  )
}

# Ordinal logistic regression estimate of flow duration
estimate_duration_olr <- function(data, totals) {
  stopifnot(
    hasName(data, c("watershed", "in_forest_park", "flow_duration")),
    is.logical(data$in_forest_park),
    is.factor(data$flow_duration),
    identical(
      levels(data$flow_duration), 
      c(
        "Ephemeral","Intermittent/Ephemeral", "Intermittent", 
        "Perennial/Intermittent", "Perennial"
      )
    )
  )
  
  # Create data for model
  data <- data |>
    mutate(
      watershed.in_forest_park = interaction(watershed, in_forest_park, drop = TRUE),
      Y = rms::Ocens(
        a = min_duration(flow_duration), 
        b = max_duration(flow_duration)
      )
    )
  
  # Create prediction grid for model
  grid <- data |> 
    dplyr::distinct(watershed, in_forest_park, watershed.in_forest_park) |> 
    dplyr::mutate(x = as.character(1:n())) |> 
    as.data.frame()
  
  g <- rmsb::blrm(Y ~ watershed.in_forest_park, data = data, iprior = 0, conc = 1)

  pred_duration <- predict(g, grid, type = "fitted.ind")
  pred_duration <- pred_duration |>
    left_join(newdata, by = join_by(x == x)) |>
    mutate(y = stringr::str_replace(y, "Y=", "")) |>
    left_join(pop) |>
    mutate(
      est = round(freq * Mean, 1),
      est_lower = round(freq * Lower, 1),
      est_upper = round(freq * Upper, 1)
    ) |>
    rename(flow_duration = y)
}