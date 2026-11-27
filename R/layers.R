# Functions for creating layers needed for PAWMAP data processing and analysis.
# Core layers include
#   * watershed/subwatershed layer
#   * forest park strata layer
#   * strata layer - really, this is a layer that has all the spatial strata
#     info (forest park or not) and watershed / subwatershed that are used for
#     post-stratification

# Utility functions --------------------------------------
check_layer <- function(x) {
  stopifnot(
    all(sf::st_is_valid(x)),
    all(sf::st_geometry_type(x) == "MULTIPOLYGON") ||
      all(sf::st_geometry_type(x) == "POLYGON"),
    hasName(x, "area"),
    identical(units(x$area), units(units::make_units(km^2)))
  )
  x
}

add_area <- function(x) {
  x |>
    dplyr::mutate(
      area = units::set_units(sf::st_area(geometry), km^2)
    ) |>
    dplyr::relocate(geometry, .after = dplyr::last_col())
}

# After spatial operations, the resulting layers may contain a variety of feature
# types, including "GEOMETRYCOLLECTION". These may include line segments and
# points resulting from intersections. These features are not of interest and
# should be dropped. This function extracts "POLYGON" features from
# "GEOMETRYCOLLECTION" (resulting in more than 1 row per feature), then recombines
# using by and st_union. This should result in a sf object of all "MULTIPOLYGON"
simplify_geometrycollection <- function(x, by) {
  ret <- sf::st_collection_extract(x, type = "POLYGON") |>
    dplyr::summarise(
      geometry = sf::st_union(geometry),
      .by = {{ by }}
    ) |>
    sf::st_cast("MULTIPOLYGON")
}

collapse_polygons <- function(x, by, remove_holes = TRUE) {
  ret <- x |>
    dplyr::summarise(geometry = sf::st_union(geometry), .by = {{ by }})
  if (remove_holes) {
    ret <- sf::st_exterior_ring(ret)
  }
  ret |>
    sf::st_make_valid() |>
    sf::st_cast("MULTIPOLYGON")
}

# Target functions -------------------------------------------------------------

#' Retrieve catchment layer from production geodatabase
#'
#' Catchment layer has three levels of nested watersheds: "watersheds",
#' "subwatersheds", and an arbitrary "catchment" level where we add any
#' watershed of interest for data filtering or analysis. Function collapses
#' "Tryon Mouth" into TCSNA subwatershed.
#'
#' @param geodatabase path to geodatabase
#' @param layer text string with layer name
#'
#' @returns
get_catchment_lyr <- function(path, layer) {
  suppressWarnings(sf::read_sf(
    dsn = path,
    layer = layer,
    type = 6 # specify that we want "MULTIPOLYGON" geometries
  )) |>
    dplyr::rename(
      watershed = Watershed,
      subwatershed = SE_subwatershed,
      catchment = subwatershed,
      geometry = Shape
    ) |>
    dplyr::mutate(
      subwatershed = dplyr::if_else(
        is.na(subwatershed),
        catchment,
        subwatershed
      ),
      subwatershed = dplyr::if_else(
        subwatershed == "Tryon Mouth",
        "TCSNA",
        subwatershed
      )
    ) |>
    dplyr::select(watershed, subwatershed, catchment) |>
    sf::st_make_valid() |>
    rmapshaper::ms_simplify(keep = 0.2) |>
    add_area() |>
    sf::st_cast() |>
    dplyr::arrange(watershed, subwatershed, catchment) |>
    sf::st_set_agr(c("constant", "constant", "identity", "aggregate")) |>
    check_layer()
}

#' Create watershed/subwatershed layer
#'
#' Create watershed/subwatershed layer from more detailed three layer watershed
#' layer by collapsing the "catchment" level.
#'
#' @param x a layer with top level watershed/subwatershed levels and varying
#' levels below
#'
#' @returns `sf` object with subwatershed polygons, along with
#' watershed label for each subwatershed and area of each polygon.
make_watershed_lyr <- function(x) {
  x |>
    collapse_polygons(by = c(watershed, subwatershed)) |>
    dplyr::mutate(
      area = units::set_units(st_area(geometry), km^2)
    ) |>
    dplyr::relocate(geometry, .after = last_col()) |>
    dplyr::arrange(watershed, subwatershed) |>
    sf::st_set_agr(c("constant", "identity", "aggregate")) |>
    check_layer()
}


#' Retrieve Forest Park stratum layer from production geodatabase
#'
#' Retrieves layer and does several preparation steps. Needs subwatershed layer
#' so that any area on the Forest Park strata in the "Tualatin Streams"
#' subwatershed can be removed. This has happened as the watershed boundaries
#' change with the stream layer / DEM. Function also creates a second polygon
#' with value in_forest_park = FALSE for everything outside of the forest park
#' stratum layer and within the subwatershed layer bounding box. This allows
#' spatial joins within the PAWMAP area to be unequivocally TRUE or FALSE for
#' in_forest_park.
#'
#' @param path path to geodatabase with layer
#' @param layer name of layer in geodatabase
#' @param subwatershed watershed/subwatershed layer in order to remove "Tualatin Streams"
#'
#' @returns `sf` object with two fields: in_forest_park indicator and area in km^2
get_forestpark_strata <- function(path, layer, subwatershed) {
  fp <- sf::read_sf(
    dsn = path,
    #layer = layer,
    query = sprintf("SELECT InForPar FROM %s", layer),
    agr = "constant"
  ) |>
    dplyr::mutate(in_forest_park = as.logical(InForPar)) |>
    rmapshaper::ms_simplify(keep = 0.2) |>
    sf::st_difference(
      y = subwatershed |>
        filter(subwatershed == "Tualatin Streams") |>
        select(-area, -subwatershed)
    ) |>
    dplyr::select(in_forest_park) |>
    rbind(
      sf::st_sf(
        in_forest_park = FALSE,
        Shape = sf::st_bbox(subwatershed) |>
          sf::st_as_sfc() |>
          sf::st_buffer(dist = 20),
        agr = "constant"
      )
    ) |>
    sf::st_difference() |>
    dplyr::rename(geometry = Shape) |>
    add_area() |>
    sf::st_set_agr(c("constant", "aggregate")) |>
    check_layer()
}

#' Creates layer that is used for all spatial weighting information
#'
#' Polygons are defined by the intersection of nested watershed/subwatersheds and
#' forest_park stratum layer. The Balch, Forest Park, and Willamette West
#' subwatersheds are the only ones that should have area within the Forest Park
#' stratum. There is only a very small amount in Willamette West and it is
#' dropped in most analysis because we have no sample sites there, although there
#' are master sample locations there so we *could*.
#'
#' @param subwatershed subwatershed layer
#' @param forest_park forest park stratum layer
#'
#' @returns `sf` object with four columns: watershed, subwatershed, in_forest_park
#' and a calculated area in km^2 (along with polygon geometry)
make_strata_lyr <- function(subwatershed, forest_park) {
  sub <- sf::st_intersection(
    dplyr::select(subwatershed, -area),
    dplyr::select(forest_park, -area)
  ) |>
    simplify_geometrycollection(
      by = c(watershed, subwatershed, in_forest_park)
    ) |>
    add_area() |>
    sf::st_set_agr(c("constant", "constant", "constant", "aggregate")) |>
    dplyr::arrange(watershed, subwatershed, in_forest_park) |>
    check_layer()
}


get_stream_lyr <- function(path, layer, strata) {
  slyr <- sf::read_sf(
    dsn = path,
    layer = layer
  ) |>
    dplyr::select(geometry = Shape) |>
    sf::st_intersection(strata |> select(-area)) |>
    # dplyr::filter(
    #   !is.na(watershed) #,
    #   #!(watershed %in% c("Columbia River", "Willamette East"))
    # ) |>
    dplyr::mutate(
      length = units::set_units(sf::st_length(geometry), km)
    ) |>
    dplyr::relocate(geometry, .after = everything())
}

get_master_sample <- function(path, layer) {
  sf::read_sf(
    dsn = path,
    layer = layer
  ) |>
    rename(map_target = target, geometry = Shape) |>
    select(location_code, map_target) |>
    mutate(map_target = map_target == 1) |>
    #filter(target == 1) |>
    #sf::st_join(sub) |>
    relocate(geometry, .after = everything())
}
