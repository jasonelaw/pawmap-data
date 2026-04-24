get_location_codes <- function() {
  location_codes <- read.janus(
    project_name = "PAWMAP", 
    analyte_name = "Total Suspended Solids"
  ) |> 
    distinct(location_id, location_code) |> 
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

get_locations <- function(sub) {
  location_codes <- get_location_codes()
  con <- BESdata:::dbConnect("WATERSHED")
  qry <- r"(SELECT site_identifier, panel, sampled_feature_type FROM SITE;)"
  sites_wshed <- odbc::dbGetQuery(con, qry)
  
  janus <- read.janus.location(
    location_id = unique(location_codes$location_id)
  ) |>
    add_coordinates() |>
    select(
      location_code, location_code, location_type_bes_name, location_description, 
      x, y, manhole_hansen_id, distance_from_manhole_inches, pipe_hansen_compkey
    ) |>
    left_join(sites_wshed, by = join_by(location_code == site_identifier)) |>
    st_join(sub, join = st_intersects) |>
    mutate(
      sampled_feature_type = str_remove(sampled_feature_type, "River/Stream"),
      across(where(is.character), str_trim)
    ) |>
    rename(flow_duration = sampled_feature_type) |>
    relocate(geometry, .after = last_col())
  
}


## Watershed -------------------------------------------------------------------


