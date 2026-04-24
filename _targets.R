
# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

# Set target options:
tar_option_set(
  packages = c("tidyverse", "sf", "BESdata", "rmapshaper", "units"), # Packages that your targets need for their tasks.
  format = "qs", # Optionally set the default storage format. qs is fast.
  controller = crew::crew_controller_local(workers = 4, seconds_idle = 60)
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()

# Should we reload from databases?
fetch_external_sources <- TRUE

# External Files to Watch ------------------------------------------------------
# May change this in the future, don't necessarily like the idea of watching
# files outside this directory, but for now, it works.
file_targets <- list(
  tar_target(
    watershed_geodb,
    "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_Subwatersheds/PM_Subwatersheds_23_03.gdb",
    format = "file"
  ),
  tar_target(
    production_geodb,
    "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_ProductionData.gdb",
    format = "file"
  )
)

# Targets that create spatial datasets -----------------------------------------
# These are eventually written to a spatial data container - shapefiles,
# geopackage, etc. Not sure what the best route is, but I think geopackage.
layer_targets <- list(
  tar_target(
    catchment_lyr,
    get_catchment_lyr(watershed_geodb, "PM_Subwatersheds_23_03")
  ),
  tar_target(
    watershed_lyr,
    make_watershed_lyr(catchment_lyr)
  ),
  tar_target(
    forestpark_lyr,
    get_forestpark_strata(production_geodb, "ForestParkStrata", watershed_lyr)
  ),
  tar_target(
    strata_lyr,
    make_strata_lyr(watershed_lyr, forestpark_lyr)
  )
)

location_targets <- list(
  tar_target(
    locations,
    get_locations(watershed_lyr),
    cue = tar_cue_force(condition = fetch_external_sources)
  )
)


c(file_targets, layer_targets, location_targets)
