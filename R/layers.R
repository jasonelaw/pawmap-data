check_layer <- function(x) {
  stopifnot(
    all(st_is_valid(x)),
    all(st_geometry_type(x) == "MULTIPOLYGON") || 
      all(st_geometry_type(x) == "POLYGON"),
    hasName(x, "area"),
    identical(units(x$area), units(make_units(km^2))) 
  )
  x
}

add_area <- function(x) {
  x |>
    mutate(
    area = units::set_units(st_area(geometry), km^2)
  ) |>
    relocate(geometry, .after = last_col())
}

# After spatial operations, the resulting layers may contain a variety of feature
# types, including "GEOMETRYCOLLECTION". These may include line segments and
# points resulting from intersections. These features are not of interest and
# should be dropped. This function extracts "POLYGON" features from 
# "GEOMETRYCOLLECTION" (resulting in more than 1 row per feature), then recombines
# using by and st_union. This should result in a sf object of all "MULTIPOLYGON"
simplify_geometrycollection <- function(x, by) {
  ret <- st_collection_extract(x, type = "POLYGON") |> 
    summarise(
      geometry = st_union(geometry), 
      .by = {{ by }}
    ) |>
    st_cast("MULTIPOLYGON")
}

collapse_polygons <- function(x, by, remove_holes = TRUE) {
  ret <- x |>
    summarise(geometry = st_union(geometry), .by = {{ by }})
  if (remove_holes) {
    ret <- st_exterior_ring(ret)
  }
  ret |>
    st_make_valid() |>
    st_cast("MULTIPOLYGON")
}

get_catchment_lyr <- function(path, layer) {
  suppressWarnings(read_sf(
    dsn   = path,
    layer = layer,
    type = 6 # specify that we want "MULTIPOLYGON" geometries
  )) |>
    rename(watershed = Watershed, subwatershed = SE_subwatershed, catchment = subwatershed, geometry = Shape) |>
    mutate(
      subwatershed = if_else(is.na(subwatershed), catchment, subwatershed),
      subwatershed = if_else(subwatershed == "Tryon Mouth", "TCSNA", subwatershed)
    ) |> 
    select(watershed, subwatershed, catchment) |>
    st_make_valid() |>
    ms_simplify(keep = 0.2) |>
    add_area() |>
    st_set_agr(c("constant", "constant", "identity", "aggregate")) |>
    st_cast() |>
    arrange(watershed, subwatershed, catchment) |>
    check_layer()
}

# Create subwatershed layer from watershed layer
make_watershed_lyr <- function(x) {
  x |>
    collapse_polygons(by = c(watershed, subwatershed)) |>
    mutate(
      area = units::set_units(st_area(geometry), km^2)
    ) |>
    st_set_agr(c("constant", "identity", "aggregate")) |>
    relocate(geometry, .after = last_col()) |>
    arrange(watershed, subwatershed) |> 
    check_layer()
}


get_forestpark_strata <- function(path, layer, subwatershed) {
  fp <- read_sf(
    dsn   = path,
    #layer = layer,
    query = sprintf("SELECT InForPar FROM %s", layer),
    agr = "constant"
  )|> 
    mutate(in_forest_park = as.logical(InForPar)) |>
    ms_simplify(keep = 0.2) |> 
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
    add_area() |>
    st_set_agr(c("constant", "aggregate")) |>
    check_layer()
}

make_strata_lyr <- function(subwatershed, forest_park) {
  sub <- st_intersection(
    select(subwatershed, -area), 
    select(forest_park, -area)
  ) |>
    simplify_geometrycollection(by = c(watershed, subwatershed, in_forest_park)) |> 
    add_area() |>
    st_set_agr(c("constant", "constant", "constant", "aggregate")) |>
    arrange(watershed, subwatershed, in_forest_park) |>
    check_layer()
}