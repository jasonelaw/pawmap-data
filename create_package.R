library(targets)
library(fs)
library(archive)
library(sf)
library(purrr)
library(readr)
library(digest)
here::i_am("create_package.R")

# Functions -------------------------------------------------------
write_package <- function(
  objects,
  file,
  format = "zip"
) {
  write_package1 <- function(x, path) {
    object <- targets::tar_read_raw(x["object"])
    if (identical(unname(x["format"]), "gpkg")) {
      layer_path <- path(path, "layers.gpkg")
      st_write(
        object,
        dsn = layer_path,
        layer = x["name"],
        driver = "GPKG",
        append = FALSE
      )
    } else if (identical(unname(x["format"]), "csv")) {
      list_cols <- sapply(object, \(x) {
        is.list(x) && !(inherits(x, "mixed_units"))
      })
      object[list_cols] <- lapply(object[list_cols], \(x) {
        purrr::map_chr(x, jsonlite::toJSON)
      })
      readr::write_csv(object, path(path, x["name"], ext = "csv"))
    }
  }
  temp_dir <- path_temp("pawmap_package")
  if (!dir_exists(temp_dir)) {
    dir_create(temp_dir)
  } else {
    files <- dir_ls(temp_dir)
    file_delete(files)
  }
  for (object in objects) {
    write_package1(object, temp_dir)
  }
  #temp_zip <- file_temp(ext = format)
  ret <- archive_write_dir(file, temp_dir, format = "zip", filter = "none")
  #file_copy(temp_zip, file, overwrite = TRUE)
  ret
}

write_checksum <- function(path) {
  checksum <- digest::digest(path, algo = "sha256", file = TRUE)
  checksum_file <- path_ext_set(path, paste0(path_ext(path), ".sha256"))
  readr::write_file(checksum, file = checksum_file)
}

write_rdata <- function(objects, path) {
  object_names <- sapply(objects, \(x) unname(x["object"]))
  tar_load_raw(object_names)
  save(list = object_names, file = path)
}

# Objects to include -------------------------------------------------
objects <- list(
  c(object = "catchment_lyr", name = "catchment", format = "gpkg"),
  c(object = "forestpark_lyr", name = "forestpark", format = "gpkg"),
  c(object = "strata_lyr", name = "strata", format = "gpkg"),
  c(object = "watershed_lyr", name = "watershed", format = "gpkg"),
  c(object = "stream_lyr", name = "stream", format = "gpkg"),
  c(object = "master_sample_lyr", name = "master_sample", format = "gpkg"),
  c(object = "population_totals", name = "population_totals", format = "csv"),
  c(object = "locations", name = "locations", format = "gpkg"),
  c(object = "events", name = "events", format = "csv"),
  c(object = "wq", name = "water_quality", format = "csv"),
  c(object = "wq_criteria", name = "water_quality_criteria", format = "csv"),
  c(object = "avian_fixed_distance", name = "avian_fixed", format = "csv"),
  c(
    object = "avian_distance_sampling",
    name = "avian_distance",
    format = "csv"
  ),
  c(object = "avian_traits", name = "avian_traits", format = "csv"),
  c(object = "avian_bii", name = "avian_bii", format = "csv")
)

# Variables ------------------------------------------------------
format <- "zip"
version <- "0.1.3"
package_path <- path(
  here::here("package", sprintf("pawmap_package_v%s", version)),
  ext = format
)

tar_make()

archive <- write_package(objects, package_path)
write_checksum(package_path)

rdata_path <- path_ext_set(package_path, "Rdata")
write_rdata(objects, rdata_path)
write_checksum(rdata_path)
