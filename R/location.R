get_catchment_lyr <- function(path, layer) {
  suppressWarnings(read_sf(
    dsn   = path,
    layer = layer
  )) |>
    mutate(
      SE_subwatershed = if_else(is.na(SE_subwatershed), subwatershed, SE_subwatershed)
    ) |> 
    rename(watershed = Watershed, subwatershed = SE_subwatershed, catchment = subwatershed, geometry = Shape) |>
    select(watershed, subwatershed, catchment) |>
    st_cast("MULTIPOLYGON") |>
    st_make_valid()|>
    mutate(
      area = units::set_units(st_area(geometry), km^2)
    ) |>
    st_set_agr(c("constant", "constant", "identity", "aggregate")) |>
    relocate(geometry, .after = last_col())
}

collapse_polygons <- function(x, by, remove_holes = TRUE) {
  ret <- x |>
    summarise(geometry = st_union(geometry), .by = {{ by }})
  if (remove_holes) {
    ret <- st_exterior_ring(ret)
  }
  ret |>
    st_make_valid() |>
    st_difference()
}

# Create subwatershed layer from watershed layer
make_watershed_lyr <- function(subwatershed) {
  subwatershed |>
    collapse_polygons(by = c(watershed, subwatershed)) |>
    mutate(
      area = units::set_units(st_area(geometry), km^2)
    ) |>
    st_set_agr(c("constant", "identity", "aggregate")) |>
    relocate(geometry, .after = last_col())
}


get_forestpark_strata <- function(path, layer, subwatershed) {
  fp <- read_sf(
    dsn   = path,
    #layer = layer,
    query = sprintf("SELECT InForPar FROM %s", layer),
    agr = "constant"
  )|> 
    mutate(in_forest_park = as.logical(InForPar)) |>
    st_difference(
      y = subwatershed |>
        filter(subwatershed == "Tualatin Streams") |>
        select(-area, -subwatershed)
    ) |>
    select(in_forest_park) |>
    rbind(
      st_sf(
        in_forest_park = FALSE, 
        Shape = st_as_sfc(st_bbox(subwatershed)) |> 
          st_buffer(dist = 20),
        agr = "constant"
      )
    ) |>
    st_difference() |>
    rename(geometry = Shape) |>
    st_set_agr(c("constant")) 
}

make_strata_lyr <- function(subwatershed, forest_park) {
  sub <- st_intersection(
    select(subwatershed, -area), 
    forest_park
  ) |>
    filter(st_dimension(geometry) > 1) |>
    relocate(geometry, .after = last_col())
}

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


