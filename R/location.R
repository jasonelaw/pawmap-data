get_recon <- function(path) {
  lvls <- c(
    "Ephemeral",
    "Intermittent/Ephemeral",
    "Intermittent",
    "Perennial/Intermittent",
    "Perennial"
  )

  recon <- readxl::read_excel(
    path = path,
    sheet = 1,
    skip = 1,
    .name_repair = snakecase::to_snake_case
  )
  recon <- recon |>
    rename(in_forest_park = in_for_par) |>
    mutate(
      flow_duration = na_if(flow_duration, "NA"),
      flow_duration = factor(flow_duration, levels = lvls),
      in_forest_park = as.logical(in_forest_park),
      target_population = target_population == "Target",
      is_stream = case_when(
        overall_status == "Non target - ephemeral" ~ TRUE,
        .default = target_population
      )
    ) |>
    select(
      location_code,
      flow_duration,
      is_stream,
      target_population,
      overall_status
    )
}

transform_master_sample <- function(sample, recon, strata) {
  ret <- sample |>
    sf::st_join(strata |> select(-area)) |>
    left_join(recon, by = "location_code") |>
    mutate(
      overall_status = replace_when(
        overall_status,
        is.na(overall_status) & !map_target ~ "Non target - map non target",
        is.na(overall_status) ~ "Not evaluated"
      ),
      target_population = replace_when(
        target_population,
        is.na(target_population) & !map_target ~ FALSE
      )
    ) |>
    relocate(geometry, .after = everything())
  # Fix two sites that sit slightly outside strata_lyr; they are on connection
  # lines in the Willamette. One sampled; one dropped for overlap.
  ret <- ret |>
    as_tibble() |>
    rows_patch(
      tibble::tribble(
        ~location_code , ~watershed        , ~subwatershed     , ~in_forest_park ,
        "P0524"        , "Willamette West" , "Willamette West" , FALSE           ,
        "P1568"        , "Willamette West" , "Willamette West" , FALSE           ,
        "P2232"        , "Willamette West" , "Willamette West" , FALSE           ,
        "P2313"        , "Columbia Slough" , "Lower Slough"    , FALSE
      ),
      by = "location_code"
    )
  st_as_sf(ret)
}

get_location_codes <- function() {
  sql <- r"(
  SELECT [project_name]
        ,[location_id]
        ,[location_code]
    FROM [V_LOCATION_SEARCH]
    WHERE [project_name] = 'PAWMAP' AND
          NOT(
            [location_code] = 'UNKNOWN' OR
            [location_code] = 'NA' OR
            [location_code] = 'P0614'
          );
  )"
  # sql <- r"(
  # SELECT p.project_name
  #       ,l.location_id
  #       ,l.location_code
  #   FROM [LOCATION] as l
  #   INNER JOIN [PROJECT_X_LOCATION] as pl
  #     ON pl.location_id = l.location_id
  #   INNER JOIN [PROJECT] as p
  #     ON p.project_id = pl.project_id
  #   WHERE pl.project_id = 656 AND
  #         NOT(
  #           l.location_code = 'UNKNOWN' OR
  #           l.location_code = 'NA'
  #         );
  # )"
  con <- BESdata:::dbConnect("JANUS")
  odbc::dbGetQuery(con, sql) |>
    arrange(location_code)
}

# Adds coordinates to layer
add_coordinates <- function(x) {
  stopifnot(all(st_geometry_type(x) == "POINT"))
  x |>
    bind_cols(
      st_coordinates(x) |>
        as.data.frame() |>
        rename_with(str_to_lower)
    )
}

get_locations <- function(strata, catchment, rain_gauges) {
  location_codes <- get_location_codes()
  con <- BESdata:::dbConnect("WATERSHED")
  qry <- r"(SELECT site_identifier, panel, sampled_feature_type FROM SITE;)"
  sites_wshed <- odbc::dbGetQuery(con, qry)

  janus <- read.janus.location(
    location_id = unique(location_codes$location_id)
  ) |>
    add_coordinates() |>
    select(
      location_code,
      location_type_bes_name,
      location_description,
      x,
      y,
      manhole_hansen_id,
      distance_from_manhole_inches,
      pipe_hansen_compkey,
      general_description
    ) |>
    left_join(sites_wshed, by = join_by(location_code == site_identifier)) |>
    st_join(strata |> select(-area), join = st_intersects) |>
    st_join(catchment |> select(catchment), join = st_intersects) |>
    mutate(
      sampled_feature_type = str_remove(sampled_feature_type, "River/Stream"),
      across(where(is.character), str_trim)
    ) |>
    rename(
      flow_duration = sampled_feature_type,
      location_name = location_description,
      location_description = general_description
    )
  janus$nearest_rain <- get_closest_rain(janus, rain_gauges, n = 12)
  janus |>
    relocate(geometry, .after = last_col())
}

## Watershed -------------------------------------------------------------------
