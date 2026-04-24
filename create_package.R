library(fs)
library(targets)

tar_make()

tar_load_everything()

pkg_dir <- path("package")
dir_create(pkg_dir)

layer_path <- path(pkg_dir, "01-layers.gpkg")

st_write(
  catchment_lyr, 
  dsn = layer_path,
  layer = "catchment",
  driver = "GPKG", 
  append = FALSE
)

st_write(
  watershed_lyr, 
  dsn = layer_path,
  layer = "watershed",
  driver = "GPKG", 
  append = FALSE
)

st_write(
  forestpark_lyr, 
  dsn = layer_path,
  layer = "forest_park",
  driver = "GPKG", 
  append = FALSE
)

st_write(
  strata_lyr, 
  dsn = layer_path,
  layer = "strata",
  driver = "GPKG", 
  append = FALSE
)
