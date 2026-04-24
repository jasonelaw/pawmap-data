library(tidyverse)
library(BESdata)
library(sf)

# Location data preparation should go here with a csv file and layer as output.

# Site Data Sources ------------------------------------------------------------
cli::cli_progress_step("Fetching input data")

sub <- read_sf("output/01-layers.gpkg", "watershed")
fp <- read_sf("output/01-layers.gpkg", "forest_park")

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
  st_join(fp, join = st_intersects) |>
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

cli::cli_progress_done()
