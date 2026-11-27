write_package <- function(objects, path = fs::path_temp("pawmap_package"), version = "0.1.0", format = "zip") {
  write_package1 <- function(x, path) {
    object <- targets::tar_read_raw(x["object"])
    if(identical(unname(x["format"]), "gpkg")) {
      layer_path <- fs::path(path, "layers.gpkg")
      st_write(
        object,
        dsn = layer_path,
        layer = x["name"],
        driver = "GPKG",
        append = FALSE
      )
    } else if (identical(unname(x["format"]), "csv")) {
      readr::write_csv(object, fs::path(path, x["name"], ext = "csv"))
    }
  }
  
  if(!fs::dir_exists(path)) {
    fs::dir_create(path) 
  }
  for (object in objects) {
    write_package1(object, path)
  }

  path
}
