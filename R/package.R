library(DBI)
library(RSQLite)
library(fs)
library(tidyverse)
use("rlang", "%||%")
# Functions ---------------------------
library(yaml)
library(sf)

init_metadata_yaml <- function(
  tables,
  yaml_path = "metadata.yaml",
  dataset_name = "my-dataset"
) {
  if (is.null(names(tables)) || any(names(tables) == "")) {
    stop("`tables` must be a named list of data.frame or sf objects.")
  }

  # Helper to map R object classes to Frictionless / canonical schema types
  map_r_type <- function(col) {
    if (inherits(col, "sfc")) {
      return(list(type = "string", format = "wkt"))
    } else if (inherits(col, "integer")) {
      return(list(type = "integer"))
    } else if (inherits(col, "numeric")) {
      return(list(type = "number"))
    } else if (inherits(col, "logical")) {
      return(list(type = "boolean"))
    } else if (inherits(col, "Date")) {
      return(list(type = "date"))
    } else if (inherits(col, "POSIXct") || inherits(col, "POSIXlt")) {
      return(list(type = "datetime"))
    } else if (inherits(col, "factor") || inherits(col, "character")) {
      return(list(type = "string"))
    } else {
      return(list(type = "any"))
    }
  }

  resources <- lapply(names(tables), function(tbl_name) {
    df <- tables[[tbl_name]]
    is_spatial <- inherits(df, "sf")

    fields <- lapply(names(df), function(col_name) {
      col <- df[[col_name]]
      type_info <- map_r_type(col)

      field_entry <- list(
        name = col_name,
        title = "",
        type = type_info$type
      )

      if (!is.null(type_info$format)) {
        field_entry$format <- type_info$format
      }

      field_entry$unit <- ""
      field_entry$description <- ""
      field_entry$constraints <- list(
        required = NULL,
        unique = NULL,
        minimum = NULL,
        maximum = NULL,
        enum = if (is.factor(col)) levels(col) else NULL
      )

      field_entry
    })

    res <- list(
      name = tbl_name,
      title = "",
      description = "",
      type = if (is_spatial) "spatial" else "tabular",
      primary_key = ""
    )

    if (is_spatial) {
      geom_col <- attr(df, "sf_column")
      geom_types <- unique(as.character(sf::st_geometry_type(df)))
      epsg_code <- sf::st_crs(df)$epsg

      res$spatial <- list(
        geometry_column = geom_col,
        geometry_type = if (length(geom_types) == 1) geom_types else "GEOMETRY",
        crs = if (!is.na(epsg_code)) epsg_code else ""
      )
    }

    res$fields <- fields
    res
  })

  skeleton <- list(
    name = dataset_name,
    title = "",
    description = "",
    version = "",
    licenses = list(
      list(
        name = "",
        path = ""
      )
    ),
    resources = resources
  )

  # Write YAML, formatting NULL values cleanly as empty YAML fields
  yaml_text <- yaml::as.yaml(
    skeleton,
    indent.mapping.sequence = TRUE,
    handlers = list(
      "NULL" = function(x) ""
    )
  )

  writeLines(yaml_text, con = yaml_path)
  message("Initialized metadata skeleton at: ", yaml_path)
  invisible(skeleton)
}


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

add_target_objects <- function(metadata, targets) {
  rsrc <- metadata$resources
  rsrc <- rlang::set_names(rsrc, map_chr(rsrc, \(x) x$target))
  f <- function(resource, name) {
    c(
      resource,
      tibble::lst(
        target_object = targets[[name]],
        target_object_class = class(target_object),
        target_object_inspect = if (inherits(target_object, "data.frame")) {
          inspect_df(target_object)
        } else {
          list(NULL)
        }
      )
    )
  }
  metadata$resources <- unname(imap(rsrc, f))
  metadata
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
    return(purrr::map_dbl(col, \(u) {
      if (is.null(u) || length(u) == 0) {
        return(NA_real_)
      }
      #paste(as.numeric(u), units::deparse_unit(u))
      as.numeric(u)
    }))
  }

  # 3. List of data.frames -> JSON array of row objects
  # Inspect the first non-null element to determine the list's homogeneous type
  first_elem <- purrr::detect(col, \(x) !is.null(x) && length(x) > 0)

  if (is.list(first_elem)) {
    ret <- purrr::map_chr(
      col,
      \(x) {
        if (is.null(x) || length(x) == 0) {
          return("{}")
        }
        as.character(jsonlite::toJSON(df))
      }
    )
    return(ret)
  }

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

inspect_df <- function(df) {
  tibble::tibble(
    column = names(df),
    class = purrr::map_chr(df, ~ paste(class(.x), collapse = ", ")),
    typeof = purrr::map_chr(df, typeof),
    is_list = purrr::map_lgl(df, is.list),
    is_matrix = purrr::map_lgl(df, ~ is.matrix(.x) || is.data.frame(.x)),
    n_na = purrr::map_int(df, ~ sum(is.na(.x))),
    n_inf = purrr::map_int(
      df,
      ~ if (is.numeric(.x)) sum(is.infinite(.x)) else 0L
    ),
    attributes = purrr::map_chr(
      df,
      ~ {
        atts <- setdiff(names(attributes(.x)), c("class", "levels", "tzone"))
        paste(atts, collapse = ", ")
      }
    )
  )
}

is_nonhomogenous_class <- function(x) {
  is.list(x) && length(unique(lapply(x, class))) > 1L
}


get_target_data <- function(
  x,
  type = c("simple", "with-sfc", "homogenous-list", "heterogenous-list", "any")
) {
  obj <- x$target_object
  if (inherits(obj, "data.frame")) {
    if (type == "simple" || type == "with-sfc") {
      obj <- obj |>
        flatten_list_cols(
          keep_sfc = if (type == "with-sfc") TRUE else FALSE
        )
    } else if (type == "homogenous-list") {
      is_list <- purrr::map_lgl(obj, is.list)
      is_nonhomogenous <- map_lgl(obj[is_list], is_nonhomogenous_class)
      if (any(is_nonhomogenous)) {
        cli::cli_warn(
          "Some list elements of data.frame are not homogenous; current behavior is to drop these"
        )
        obj <- obj[!is_nonhomogenous]
      }
    }
  } else if (inherits(obj, "mids") && !identical(type, "any")) {
    obj <- mice::complete(obj, action = "long", include = TRUE)
  }
  obj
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

add_pawmap_resource <- function(package, metadata) {
  add_resource(
    package,
    metadata$name,
    get_target_data(metadata, "simple"),
    title = metadata$title,
    description = metadata$description
  )
}

create_pawmap_dp <- function(x) {
  package <- create_package() |>
    add_properties(
      name = x$name,
      title = x$title,
      licenses = x$licenses,
      description = x$description,
      homepage = x$url,
      version = x$version,
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    )
  package <- purrr::reduce(
    x$resources,
    add_pawmap_resource,
    .init = package
  )
  package
}

write_pawmap_dp <- function(x, file) {
  cli::cli_progress_step("Writing data package to temp directory")
  temp_dir <- package_temp_dir()

  frictionless::write_package(x, temp_dir, compress = FALSE)

  cli::cli_progress_step(
    "Compressing data package directory to destination file"
  )
  archive::archive_write_dir(file, temp_dir, format = "zip", filter = "none")
  file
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
  obj <- get_target_data(x, type = "with-sfc")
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

write_pawmap_gpkg <- function(metadata, file) {
  ext <- fs::path_ext(file)
  is_zip <- identical(ext, "zip")
  if (is_zip) {
    zip_file <- file
    file <- fs::path_ext_remove(file)
  }
  purrr::walk(metadata$resources, \(x) write_gpkg_layer(x, file))
  if (is_zip) {
    file_rel <- fs::path_rel(file, start = fs::path_wd())
    archive::archive_write_files(zip_file, file_rel, "zip", "none")
    fs::file_delete(file)
    file <- zip_file
  }
  file
}

# Parquet -----------------------------
# All files written to Parquet/GeoParquet. This is a good format for data
# analysis and data pipelines.

# Binary R ----------------------------

write_pawmap_rds <- function(metadata, path) {
  file <- package_file(path, metadata$version, "rds", "zip")
  temp_path <- package_temp_dir()

  write1 <- function(x) {
    readr::write_rds(
      x$target_object,
      file = fs::path(temp_path, x$name, ext = "rds"),
      version = 3,
      compress = "gz"
    )
  }
  purrr::walk(metadata$resources, write1)
  archive::archive_write_dir(file, temp_path, format = "zip", filter = "none")
  file
}
as_tibble_metadata <- function(metadata) {
  purrr::map(md$resources, \(x) {
    as_tibble(x[c("name", "title", "description", "type")])
  }) |>
    list_rbind()
}

write_pawmap_rdata <- function(metadata, path) {
  file <- package_file(path, metadata$version, ext = "Rdata")
  object_names <- purrr::map_chr(metadata$resources, \(x) x$target)
  targets <- purrr::map(metadata$resources, \(x) x$target_object)
  save(
    list = object_names,
    file = file,
    envir = as.environment(setNames(targets, object_names))
  )
  file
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
