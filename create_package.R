library(targets)
library(fs)
library(archive)
library(sf)
library(RSQLite)
library(purrr)
library(readr)
library(digest)
library(frictionless)
library(geojsonsf)
here::i_am("create_package.R")

source("R/package.R")

# Variables ------------------------------------------------------
md <- yaml::read_yaml(here::here("data/metadata.yaml"))
output_dir <- here::here("package")

tar_make()

# Data Package version -------------------------------------------

dp_file <- package_file(output_dir, md$version, "dp", "zip")
package <- create_pawmap_data_package(
  md$resources,
  name = md$name,
  title = md$title
)

write_pawmap_data_package(package, file = dp_file)
write_checksum(dp_file)

# GeoPackage version ---------------------------------------------
gpkg_file <- package_file(output_dir, md$version, ext = "gpkg")
write_package_gpkg(md$resources, gpkg_file)
write_checksum(gpkg_file)

# Binary versions ------------------------------------------------
rdata_file <- package_file(output_dir, md$version, ext = "Rdata")
write_package_rdata(md$resources, rdata_file)
write_checksum(rdata_file)

rds_file <- package_file(output_dir, md$version, "rds", "zip")
write_package_rds(md$resources, rds_file)
write_checksum(rds_file)

# Create release ------------------------------------------------

library(piggyback)

repo <- "jasonelaw/pawmap-data" # Defaults to current repo if omitted
tag <- glue::glue("v{ md$version }")
files_to_upload <- c(dp_file, gpkg_file, rdata_file, rds_file)

# 1. Create the release (required first in non-interactive scripts)
pb_release_create(
  repo = repo,
  tag = tag,
  name = glue::glue("PAWMAP Data Release v{md$version}"),
  body = r"(
  This release contains v{md$version} data release from the City of Portland's PAWMAP Program. The release contains a [Data Package](https://datapackage.org/) and [GeoPackage](https://www.geopackage.org/). In addition, a binary .Rdata file and zip file containing individual .rds binary files are available for working in R.
  )"
)

# 2. Upload the vector of files to that release
pb_upload(
  file = files_to_upload,
  repo = repo,
  tag = tag,
  overwrite = TRUE
)

# pb_download(
#   file = release_files$file_name[2],
#   dest = "data/",
#   repo = "jasonelaw/pawmap-data",
#   tag = "latest"
# )
