library(tidyverse)
library(BESdata)
library(sf)

# Location metadata preparation should go here with a csv files as output.

# Site Data Sources ------------------------------------------------------------
cli::cli_progress_step("Fetching input data")

## Watersheds ------------------------------------------------------------------
geodb_path <- fs::path("//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_Subwatersheds/PM_Subwatersheds_23_03.gdb")
sub <- read_sf(
  dsn   = geodb_path,
  layer = "PM_Subwatersheds_23_03"
) |>
  mutate(
    SE_subwatershed = if_else(is.na(SE_subwatershed), subwatershed, SE_subwatershed)
  ) |> 
  select(watershed = Watershed, subwatershed = SE_subwatershed, subwatershed_area = Shape_Area) |>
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
  mutate(in_forest_park = as.logical(InForPar))  |>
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

sub <- st_intersection(sub, fp) |>
  filter(st_dimension(Shape) > 1) |>
  select(-subwatershed_area)

## Janus -----------------------------------------------------------------------
location_codes <- read.janus(
  project_name = "PAWMAP", 
  analyte_name = "Total Suspended Solids"
) |> 
  distinct(location_id, location_code) |> 
  arrange(location_code)

janus <- read.janus.location(
  location_id = unique(location_codes$location_id)
)
janus <- janus |>
  bind_cols(st_coordinates(janus) |> as.data.frame() |> rename_with(str_to_lower))

## Watershed -------------------------------------------------------------------
con <- BESdata:::dbConnect("WATERSHED")
sites_wshed <- odbc::dbGetQuery(con, "SELECT site_identifier, panel, sampled_feature_type FROM SITE;")


# Output Files -----------------------------------------------------------------
cli::cli_progress_step("Transforming data")
sites_simple <- janus |> 
  select(
    location_code, location_code, location_type_bes_name, location_description, 
    x, y, manhole_hansen_id, distance_from_manhole_inches, pipe_hansen_compkey
  ) |>
  st_join(sub, join = st_intersects) |>
  left_join(sites_wshed, by = join_by(location_code == site_identifier)) |>
  mutate(
    sampled_feature_type = str_remove(sampled_feature_type, "River/Stream"),
    across(where(is.character), str_trim)
  ) |>
  rename(flow_duration = sampled_feature_type) |>
  relocate(geometry, .after = last_col())

  
# Write Files ------------------------------------------------------------------
# writing both a zipped shapefile and a geopackage. The shapefile mangles the field
# names and the geopackage is a pain to use with ArcGIS. Pick your poison.
cli::cli_progress_step("Writing output")
output_path <- fs::path("output", "01-locations")

readr::write_csv(sites_simple, file = fs::path_ext_set(output_path, ".csv"))

st_write(sites_simple, 
  dsn = fs::path_ext_set(output_path, ".shp.zip"),
  layer = "locations",
  driver = "ESRI Shapefile", 
  append = FALSE, 
  delete_dsn = TRUE
)

layer_path <- output_path <- fs::path("output", "01-layers.gpkg")

st_write(
  sites_simple, 
  dsn = layer_path,
  layer = "locations",
  driver = "GPKG", 
  append = FALSE
)

st_write(
  sub, 
  dsn = layer_path,
  layer = "watershed",
  driver = "GPKG", 
  append = TRUE
)

st_write(
  fp, 
  dsn = layer_path,
  layer = "forest_park",
  driver = "GPKG", 
  append = TRUE
)

cli::cli_progress_done()
