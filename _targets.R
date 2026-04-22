# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) # Load other packages as needed.

# Set target options:
tar_option_set(
  packages = c("tidyverse", "sf", "BESdata"), # Packages that your targets need for their tasks.
  format = "qs"#, # Optionally set the default storage format. qs is fast.
  #controller = crew::crew_controller_local(workers = 2, seconds_idle = 60)
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()
# tar_source("other_functions.R") # Source other scripts as needed.

fetch_external_sources <- TRUE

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

location_targets <- list(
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
    strata_layer,
    make_strata_lyr(watershed_lyr, forestpark_lyr)
  ),
  tar_target(
    locations,
    get_locations(watershed_lyr),
    cue = tar_cue_force(condition = fetch_external_sources)
  )
)


c(file_targets, location_targets)
