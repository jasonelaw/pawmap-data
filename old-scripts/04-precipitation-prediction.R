library(tidyverse)
library(sf)

# Functions

st_voronoi_point <- function(points, envelope){
  ## points must be POINT geometry
  # check for point geometry and execute if true
  if(!all(st_geometry_type(points) == "POINT")){
    stop("Input not  POINT geometries")
  }
  g = st_combine(st_geometry(points)) # make multipoint
  v = st_voronoi(g)#, envelope)
  v = st_collection_extract(v)
  ret <- st_set_geometry(points, v[unlist(st_intersects(points, v))])
  return(ret)
}

## Input -----------------------------------------------------------------------
cli::cli_progress_step("Fetching input data")

geodb_path <- fs::path("//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_Subwatersheds/PM_Subwatersheds_23_03.gdb")  
sub <- read_sf(geodb_path, "PM_Subwatersheds_23_03") |>
  mutate(
    SE_subwatershed = if_else(is.na(SE_subwatershed), subwatershed, SE_subwatershed)
  ) |> 
  select(
    watershed    = Watershed, 
    subwatershed = SE_subwatershed, 
    area         = Shape_Area
  ) |>
  st_cast("MULTIPOLYGON")

pl <- sf::read_sf("output/01-locations.gpkg.zip", layer = "locations")
rl <- BESdata::read.rain.locations() |>
  filter(rain_sensor_active == "Yes")

pawmap_rain <- BESdata::read.rain(
  station  = unique(rl$h2_number),
  start    = as.Date("2010-07-01"), 
  end      = as.Date("2025-07-01"), 
  daypart  = "day", 
  interval = 1
) |>
  mutate(
    date = as_date(start_local)
  ) |>
  select(h2_number, date, rainfall_amount_inches)
## Closest Rain Gauge ----------------------------------------------------------
cli::cli_progress_step("Voronoi tesselation of rain gauges")
rlv <- st_voronoi_point(rl, st_as_sfc(st_bbox(sub)))

# Watershed --------------------------------------------------------------------
cli::cli_progress_step("Calculating watershed average rainfall")
wshed <- sub |> 
  group_by(watershed) |> 
  summarize(Shape = st_union(Shape)) |>
  mutate(area = st_area(Shape))

rain_wshed <- st_intersection(rlv, wshed) |> 
  select(watershed, h2_number, area) |> 
  mutate(
    ov_area = st_area(geometry),
    weight = as.numeric(ov_area / area)
  ) |>
  st_drop_geometry()|>
  select(watershed, h2_number, weight)

rw <- pawmap_rain |>
  full_join(
    y = rain_wshed,
    by = "h2_number",
    relationship = "many-to-many"
  ) |>
  ungroup() |>
  mutate(
    yday = lubridate::yday(date)
  )

rw <- rw |>
  group_by(watershed, date, yday) |>
  summarize(
    rainfall_amount_inches = weighted.mean(rainfall_amount_inches, weight, na.rm = TRUE),
    n = n(), 
    .groups = "drop"
  )

# Subwatershed -----------------------------------------------------------------
cli::cli_progress_step("Calculating subwatershed average rainfall")
sub <- sub |> 
  group_by(watershed, subwatershed) |> 
  summarize(Shape = st_union(Shape), .groups = "drop") |>
  mutate(area = st_area(Shape))

rain_sub <- st_intersection(rlv, sub) |> 
  select(watershed, subwatershed, h2_number, area) |> 
  mutate(
    ov_area = st_area(geometry),
    weight = as.numeric(ov_area / area)
  ) |> 
  st_drop_geometry() |>
  select(watershed, subwatershed, h2_number, weight)

rsw <- pawmap_rain |>
  full_join(
    y = rain_sub,
    by = "h2_number",
    relationship = "many-to-many"
  ) |>
  ungroup() |>
  mutate(
    yday = lubridate::yday(date)
  )

rsw <- rsw |>
  group_by(watershed, subwatershed, date, yday) |>
  summarize(
    rainfall_amount_inches = weighted.mean(rainfall_amount_inches, weight, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) 

cli::cli_progress_step("Writing output files")
arrow::write_parquet(rw, "output/04-precipitation-watershed.parquet")
arrow::write_parquet(rsw, "output/04-precipitation-subwatershed.parquet")
cli::cli_progress_done()
