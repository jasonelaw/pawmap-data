# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)
library(rlang)

# Target Options --------------------------------------------------------------
tar_option_set(
  deployment = "main",
  packages = c(
    "tidyverse",
    "sf",
    "BESdata",
    "rmapshaper",
    "units",
    "survey",
    "odbc",
    "frictionless",
    "mice",
    "miceadds",
    #"macrodata",
    "ORDEQWaterQualityCriteria"
  ), # Packages that your targets need for their tasks.
  format = "qs", # Optionally set the default storage format. qs is fast.
  controller = crew::crew_controller_local(workers = 4, seconds_idle = 60)
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()

# Constants --------------------------------------------------------------------
here::i_am("_targets.R")
package_path <- here::here("package")

fetch_external_sources <- FALSE
fetch_rain <- FALSE


end_date <- clock::date_time_build(2026, 7, 1, zone = "America/Los_Angeles")

meta <- yaml::read_yaml(here::here("metadata.yaml"))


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
  ),
  tar_target(
    recon_path,
    "//besfile1/besinfo/emap/SiteInformation/PAWMAP Master Recon List.xlsx",
    format = "file"
  ),
  tar_target(
    yaml_path,
    here::here("metadata.yaml"),
    format = "file"
  )
)

# Branching constants ----------------------

branch_constant <- list(
  tar_target(
    year_calendar,
    pawmap_calendar(
      seq_interval = "year",
      return = "datetime",
      precision = "minute"
    )
  )
)
# Layers  -----------------------------------------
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
  ),
  tar_target(
    stream_lyr,
    get_stream_lyr(production_geodb, "stream_frame", strata_lyr)
  ),
  tar_target(
    master_sample_raw_lyr,
    get_master_sample(production_geodb, "pawmap_master_sample")
  )
)

# Location Related ------------------------------------------------------------
location_targets <- list(
  tar_target(
    recon,
    get_recon(recon_path),
    cue = tar_cue_force(condition = fetch_external_sources)
  ),
  tar_target(
    master_sample_lyr,
    transform_master_sample(master_sample_raw_lyr, recon, strata_lyr)
  ),
  tar_target(
    rain_ds,
    get_rain_datasets(),
    cue = tar_cue_force(condition = fetch_rain)
  ),
  tar_target(
    locations,
    get_locations(strata_lyr, catchment_lyr, rain_ds),
    cue = tar_cue_force(condition = fetch_external_sources)
  )
)


# Events ------------------------------------------------------------------
evnts <- list(
  tar_target(
    rain,
    get_rain_data(rain_ds),
    pattern = map(rain_ds)
  ),
  tar_target(events, get_events(locations, rain))
)

# Population Totals -----------------------------------------------------------

totals <- list(
  # Map totals are sums by watershed x forest park for the stream layer
  tar_target(
    map_totals,
    calculate_map_totals(stream_lyr)
  ),
  # Estimated totals are estimates of the same as the map totals but using
  # recon site status to estimate the total target stream length; accounting
  # for wetlands, pipes, ditches, etc.
  tar_target(
    stream_totals,
    estimate_stream_totals(master_sample_lyr, map_totals)
  ),
  tar_target(
    population_totals,
    estimate_duration_olr(master_sample_lyr, stream_totals)
  )
)

# Water Quality ----------------------------------------------------------------
water_quality <- list(
  ## Data ------------------------------------------------------------------------
  tar_target(wq, get_water_quality(end_date)),

  ## Imputations -------------------------------------------------------------
  tar_target(wq_impute, impute_water_quality(wq, locations)),

  ## Standards -----------------------------------------------------------------
  tar_target(wq_criteria, get_water_quality_criteria(wq, wq_impute))
)

# Biological Monitoring --------------------------------------------------------

## Birds -----------------------------------------------------------------------
avian_trgts <- list(
  tar_target(
    avian_data,
    get_avian_data()
  ),
  tar_target(
    avian_fixed_distance,
    # Remove detection code: only recorded for one observation; Jade is editing
    # to remove that obs; 11/9/2026
    avian_data$`Huff Fixed Radius`
  ),
  tar_target(
    avian_distance_sampling,
    avian_data$`PAWMAP Specific Distance`
  ),
  tar_target(
    avian_traits,
    get_avian_traits()
  ),
  tar_target(
    avian_bii,
    calculate_avian_metrics(avian_data, avian_traits)
  )
)

## Fish ------------------------------------------------------------------------
fish_trgts <- list(
  tar_target(
    fish,
    get_fish_data(events, return_metric = "lengths")
  ),
  tar_target(fish_traits, get_fish_traits())
)

## Macroinvertebrate -----------------------------------------------------------
macro_trgts <- list()

biology <- c(avian_trgts, fish_trgts, macro_trgts)


# Package ----------------------------------------------
target_names <- map_chr(meta$resources, \(x) x$target)
package <- list(
  tar_target(
    package_targets,
    rlang::list2(
      !!!rlang::set_names(rlang::syms(target_names), target_names)
    )
  ),
  tar_target(
    metadata,
    yaml::read_yaml(yaml_path) |>
      add_target_objects(package_targets)
  ),
  tar_target(
    rdata,
    write_pawmap_rdata(metadata, package_path),
    format = "file"
  ),
  tar_target(
    rds,
    write_pawmap_rds(metadata, package_path),
    format = "file"
  ),
  tar_target(
    gpkg,
    write_pawmap_gpkg(
      metadata,
      file = package_file(package_path, metadata$version, ext = "gpkg.zip")
    ),
    format = "file"
  ),
  tar_target(
    dp,
    create_pawmap_dp(metadata) |>
      write_pawmap_dp(
        file = package_file(package_path, metadata$version, "dp")
      ),
    format = "file"
  )
)

# Pipeline --------------------------------------------------------------------

c(
  file_targets,
  branch_constant,
  layer_targets,
  location_targets,
  totals,
  evnts,
  water_quality,
  biology,
  package
)
