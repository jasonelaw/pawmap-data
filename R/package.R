library(DBI)
library(RSQLite)
library(fs)
library(tidyverse)
use("rlang", "%||%")
# Functions ---------------------------
package_file <- function(path, version, label = NULL, ext = "zip") {
  label <- if (is.null(label)) "" else paste0("_", label)
  file <- sprintf("pawmap_v%s%s", version, label)
  fs::path(path, file, ext = ext)
}

package_temp_dir <- function(path = fs::path_temp("pawmap_package")) {
  if (fs::dir_exists(path)) {
    fs::file_delete(fs::dir_ls(path))
  } else {
    fs::dir_create(path)
  }
  path
}

transform_sf <- function(obj) {
  stopifnot(inherits(obj, "sf"))
  obj |>
    sf::st_transform(4326L) |>
    dplyr::mutate(
      wkt = sf::st_as_text(geometry)
    ) |>
    sf::st_drop_geometry()
}

# flatten_list_cols <- function(x) {
#   list_cols <- sapply(object, \(x) {
#     is.list(x) && !(inherits(x, "mixed_units"))
#   })
#   object[list_cols] <- lapply(object[list_cols], \(x) {
#     purrr::map_chr(x, jsonlite::toJSON)
#   })
# }

library(dplyr)
library(purrr)
library(sf)
library(units)
library(jsonlite)

flatten_col <- function(col, collapse = ", ") {
  # 1. Top-level sfc geometry column (vectorized)
  if (inherits(col, "sfc")) {
    return(sf::st_as_text(col))
  }

  # 2. Top-level mixed_units column
  if (inherits(col, "mixed_units")) {
    return(purrr::map_chr(col, \(u) {
      if (is.null(u) || length(u) == 0) {
        return(NA_character_)
      }
      paste(as.numeric(u), units::deparse_unit(u))
    }))
  }

  # 3. List of data.frames -> JSON array of row objects
  # Inspect the first non-null element to determine the list's homogeneous type
  first_elem <- purrr::detect(col, \(x) !is.null(x) && length(x) > 0)

  if (is.data.frame(first_elem)) {
    return(purrr::map_chr(col, \(df) {
      if (is.null(df) || nrow(df) == 0) {
        return("[]")
      }
      as.character(jsonlite::toJSON(df, dataframe = "rows", auto_unbox = TRUE))
    }))
  }

  # 4. Default: List of homogeneous atomic vectors -> paste
  purrr::map_chr(col, \(x) {
    if (is.null(x) || length(x) == 0) {
      return(NA_character_)
    }
    paste(as.character(x), collapse = collapse)
  })
}

flatten_list_cols <- function(x, collapse = ", ", keep_sfc = FALSE) {
  is_target <- if (keep_sfc) {
    \(col) is.list(col) && !inherits(col, "sfc")
  } else {
    is.list
  }
  if (inherits(x, "sf") & !keep_sfc) {
    x <- tibble::as_tibble(x)
  }
  x |>
    dplyr::mutate(dplyr::across(
      dplyr::where(is_target),
      ~ flatten_col(.x, collapse = collapse)
    ))
}


write_checksum <- function(path) {
  checksum_file <- path_ext_set(path, paste0(path_ext(path), ".sha256"))
  cli::cli_progress_step(
    "Calculating checksum and writing to {.path {checksum_file}}"
  )
  checksum <- digest::digest(path, algo = "sha256", file = TRUE)

  readr::write_file(checksum, file = checksum_file)
}
# Frictionless ------------------------
# All files are csv. Geospatial geometries are encoded using geojson/wkt. Large
# files may need to be compressed.

add_pawmap_resource <- function(package, object) {
  obj <- tar_read_raw(object$target) |>
    flatten_list_cols()
  add_resource(package, object$name, obj)
}

create_pawmap_data_package <- function(objects, ...) {
  properties <- rlang::list2(...)
  package <- create_package() |>
    add_properties(
      !!!properties
    )
  package <- purrr::reduce(objects, add_pawmap_resource, .init = package)
  package
}

write_pawmap_data_package <- function(x, file) {
  cli::cli_progress_step("Writing data package to temp directory")
  temp_dir <- package_temp_dir()

  frictionless::write_package(package, temp_dir, compress = FALSE)

  cli::cli_progress_step(
    "Compressing data package directory to destination file"
  )
  archive::archive_write_dir(file, temp_dir, format = "zip", filter = "none")
}

# GeoPackage --------------------------
# All files written to a single GeoPackage file. This is a SQLite database.

create_gpkg_data_columns <- function(con) {
  DBI::dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS gpkg_data_columns (
      table_name TEXT NOT NULL,
      column_name TEXT NOT NULL,
      name TEXT,
      title TEXT,
      description TEXT,
      mime_type TEXT,
      constraint_name TEXT,
      CONSTRAINT pk_gdc
        PRIMARY KEY (table_name, column_name)
    )
    "
  )
}

create_gpkg_data_column_constraints <- function(con) {
  DBI::dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS gpkg_data_column_constraints (
      constraint_name TEXT NOT NULL,
      constraint_type TEXT NOT NULL,
      value TEXT,
      min NUMERIC,
      min_is_inclusive BOOLEAN,
      max NUMERIC,
      max_is_inclusive BOOLEAN,
      description TEXT
    )
    "
  )
}

#' Create the gpkg_extensions table
#'
#' Create the gpkg_extensions table in a GeoPackge if not already present.
create_gpkg_extensions <- function(con) {
  DBI::dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS gpkg_extensions (
      table_name TEXT,
      column_name TEXT,
      extension_name TEXT NOT NULL,
      definition TEXT NOT NULL,
      scope TEXT NOT NULL
    )
    "
  )
}

#' Checks if extension is registered in a GeoPackage
exists_extension <- function(con, extension) {
  sql <- r"(
    SELECT COUNT(*) AS n
    FROM gpkg_extensions
    WHERE extension_name=?extension
  )"
  sql <- DBI::sqlInterpolate(con, sql, extension = extension)
  ret <- DBI::dbGetQuery(con, sql)$n[1]
  identical(ret, 1L)
}

#' Inserts gpkg_schema extension into a GeoPackage extension table
insert_extension <- function(
  con
) {
  sql <- r"(
    INSERT INTO gpkg_extensions
    (
      table_name,
      column_name,
      extension_name,
      definition,
      scope
    )
    VALUES (
      NULL, 
      NULL, 
      'gpkg_schema', 
      'http://www.geopackage.org/spec120/#extension_schema', 
      'read-write'
    )
  )"
  DBI::dbExecute(con, sql)
}

init_gpkg_extension <- function(con) {
  create_gpkg_data_columns(con)
  create_gpkg_data_column_constraints(con)
  create_gpkg_extensions(con)

  if (!exists_extension(con, 'gpkg_schema')) {
    insert_extension(con)
  }
}

write_gpkg_metadata <- function(con, layer, metadata) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  init_gpkg_extension(con)
  # Clean up old metadata
  DBI::dbExecute(
    con,
    "DELETE FROM gpkg_data_columns WHERE table_name = ?",
    params = list(layer)
  )

  cols <- DBI::dbListFields(con, layer)

  for (col in cols) {
    md <- metadata[[col]]

    if (is.null(md)) {
      next
    }

    DBI::dbExecute(
      con,
      "
      INSERT OR REPLACE INTO gpkg_data_columns
      (
        table_name,
        column_name,
        name,
        title,
        description,
        mime_type,
        constraint_name
      )
      VALUES (?, ?, ?, ?, ?, ?, ?)
      ",
      params = list(
        layer,
        col,
        col,
        md$title %||% NULL,
        md$description %||% NULL,
        md$mime_type %||% NULL,
        md$constraint_name %||% NULL
      )
    )

    # Enumerated domain values

    if (
      !is.null(md$constraint_name) &&
        !is.null(md$values)
    ) {
      DBI::dbExecute(
        con,
        "
        DELETE FROM gpkg_data_column_constraints
        WHERE constraint_name = ?
        ",
        params = list(md$constraint_name)
      )

      for (v in md$values) {
        DBI::dbExecute(
          con,
          "
          INSERT INTO gpkg_data_column_constraints
          (
            constraint_name,
            constraint_type,
            value
          )
          VALUES
          (
            ?,
            'enum',
            ?
          )
          ",
          params = list(
            md$constraint_name,
            as.character(v)
          )
        )
      }
    }

    # Range constraints
    if (
      !is.null(md$constraint_name) &&
        (!is.null(md$min) || !is.null(md$max))
    ) {
      DBI::dbExecute(
        con,
        "
        DELETE FROM gpkg_data_column_constraints
        WHERE constraint_name = ?
        ",
        params = list(md$constraint_name)
      )

      DBI::dbExecute(
        con,
        r"(
        INSERT INTO gpkg_data_column_constraints
        (
          constraint_name,
          constraint_type,
          min,
          min_is_inclusive,
          max,
          max_is_inclusive,
          description
        )
        VALUES
        (
          ?,
          'range',
          ?,
          ?,
          ?,
          ?,
          ?
        )
        )",
        params = list(
          md$constraint_name,
          md$min %||% NA,
          TRUE,
          md$max %||% NA,
          TRUE,
          md$description %||% NULL
        )
      )
    }
  }
}

write_gpkg_layer <- function(
  x,
  file,
  overwrite = TRUE
) {
  obj <- tar_read_raw(x$target) |>
    flatten_list_cols(keep_sfc = TRUE)
  stopifnot(is.data.frame(obj))
  sf::st_write(
    obj = obj,
    dsn = file,
    layer = x$name,
    layer_options = c(
      sprintf("identifier=%s", x$title),
      sprintf("description=%s", x$description)
    ),
    driver = "GPKG",
    delete_layer = overwrite,
    quiet = TRUE
  )

  #write_gpkg_metadata(con, layer, metadata)

  #invisible(dsn)
}

write_package_gpkg <- function(objects, file) {
  ext <- fs::path_ext(file)
  if (identical(ext, "zip")) {
    file1 <- fs::path_ext_remove(file)
    purrr::walk(objects, \(x) write_gpkg_layer(x, file1))
    archive::archive_write_files(
      file,
      files = fs::path_rel(file1, start = fs::path_wd()),
      format = "zip",
      filter = "none",
    )
    fs::file_delete(file1)
  } else if (identical(ext, "gpkg")) {
    purrr::walk(objects, \(x) write_gpkg_layer(x, file))
  } else {
    stop("Don't recognize geopackage extension.")
  }
}

# Parquet -----------------------------
# All files written to Parquet/GeoParquet. This is a good format for data
# analysis and data pipelines.

# Binary R ----------------------------

write_package_rds <- function(objects, file) {
  path <- package_temp_dir()
  write1 <- function(x) {
    readr::write_rds(
      tar_read_raw(x$target),
      file = fs::path(path, x$name, ext = "rds"),
      version = 3,
      compress = "gz"
    )
  }
  purrr::walk(objects, write1)
  archive::archive_write_dir(file, path, format = "zip", filter = "none")
}

write_package_rdata <- function(objects, path) {
  object_names <- purrr::map_chr(md$resources, \(x) x$target)
  tar_load_raw(object_names)
  save(list = object_names, file = path)
}


# Mixed formats -------------------

write_package_mixed <- function(
  objects,
  file,
  format = "zip"
) {
  write_package1 <- function(x, path) {
    object <- targets::tar_read_raw(x$target)
    if (inherits(object, "sf")) {
      layer_path <- path(path, "layers.gpkg")
      st_write(
        object,
        dsn = layer_path,
        layer = x$name,
        driver = "GPKG",
        append = FALSE
      )
    } else if (inherits(object, "data.frame") && nrow(object) <= 1e6) {
      list_cols <- sapply(object, \(x) {
        is.list(x) && !(inherits(x, "mixed_units"))
      })
      object[list_cols] <- lapply(object[list_cols], \(x) {
        purrr::map_chr(x, jsonlite::toJSON)
      })
      readr::write_csv(object, fs::path(path, x$name, ext = "csv"))
    } else if (inherits(object, "data.frame") && nrow(object) > 1e6) {
      arrow::write_parquet(object, fs::path(path, x$name, ext = "parquet"))
    } else {
      stop("This case not handled ")
    }
  }
  path <- package_temp_dir()
  for (object in objects) {
    write_package1(object, temp_dir)
  }
  #temp_zip <- file_temp(ext = format)
  ret <- archive_write_dir(file, temp_dir, format = "zip", filter = "none")
  #file_copy(temp_zip, file, overwrite = TRUE)
  ret
}
