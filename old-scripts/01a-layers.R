library(tidyverse)
library(sf)

## Watersheds ------------------------------------------------------------------
geodb_path <- fs::path("//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_Subwatersheds/PM_Subwatersheds_23_03.gdb")
sub <- read_sf(
  dsn   = geodb_path,
  layer = "PM_Subwatersheds_23_03"
) |>
  mutate(
    subwatershed = if_else(is.na(SE_subwatershed), subwatershed, SE_subwatershed),
    subwatershed = if_else(subwatershed == "Tryon Mouth", "TCSNA", subwatershed)
  ) |> 
  select(watershed = Watershed, subwatershed = subwatershed) |>
  st_cast("MULTIPOLYGON") |>
  st_make_valid() |> 
  group_by(watershed, subwatershed) |>
  summarise(
    Shape = st_union(Shape), 
    .groups = "drop"
  ) |>
  mutate(
    subwatershed_area = units::set_units(st_area(Shape), km^2)
  ) |>
  st_exterior_ring() |>
  st_make_valid() |>
  st_difference()

## Forest Park -----------------------------------------------------------------
fp <- read_sf(
  dsn   = "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_ProductionData.gdb",
  layer = "ForestParkStrata"
)|> 
  mutate(in_forest_park = as.logical(InForPar)) |>
  st_difference(
    y = sub |>
      filter(subwatershed == "Tualatin Streams")
  ) |>
  select(in_forest_park) |>
  rbind(
    st_sf(
      in_forest_park = FALSE, 
      Shape = st_as_sfc(st_bbox(sub)) |> 
        st_buffer(dist = 20)
    )
  ) |>
  st_difference()


layer_path <- fs::path("output", "01-layers.gpkg")

st_write(
  sub, 
  dsn = layer_path,
  layer = "watershed",
  driver = "GPKG", 
  append = FALSE
)

st_write(
  fp, 
  dsn = layer_path,
  layer = "forest_park",
  driver = "GPKG", 
  append = FALSE
)