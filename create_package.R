library(targets)
library(piggyback)
library(here)
library(yaml)
library(glue)
library(purrr)


# Please commit any pending changes a new release -------------------------

# Variables ------------------------------------------------------
here::i_am("create_package.R")
md <- yaml::read_yaml(here::here("metadata.yaml"))
output_dir <- here::here("package")

# Functions ------------------------------------------------------
resource_list <- function(resources, template) {
  resources <- list_rbind(
    lapply(
      resources,
      \(x) tibble::as_tibble(x[c("name", "title", "description")])
    )
  )
  resources <- resources |>
    glue::glue_data("- {title} ({name}): {description}")
  resources <- paste0(resources, collapse = "\n")
}

# Run pipeline ---------------------------------------------------

tar_make()

# Release -----------------------------------------------------

repo <- "jasonelaw/pawmap-data" # Defaults to current repo if omitted
tag <- glue::glue("v{ md$version }")
name <- glue::glue("PAWMAP Data Release v{md$version}")
body_template <- r"(
This release contains v{md$version} data release from the [City of Portland's PAWMAP Program](md$url). 
  
# Formats
The release contains a [Data Package](https://datapackage.org/) and [GeoPackage](https://www.geopackage.org/). In addition, a binary .Rdata file and zip file containing individual .rds binary files are available for working in R.

# Content  
The data tables available in each format are listed below. The table name is in parentheses along with a title and description (if available). 

{resources}
)"

resources <- resource_list(resources = md$resources)
body <- glue::glue(body_template)


## Create the release ------------------------------------------
release_exists <- function(tag, repo) {
  current_tags <- pb_releases(repo)$tag_name
  tag %in% current_tags
}

exists <- release_exists(tag, repo)
if (!exists) {
  pb_release_create(
    repo = repo,
    tag = tag,
    name = name,
    body = body
  )
  release_exists_slow <- purrr::slowly(
    release_exists,
    rate = purrr::rate_delay(60, 10)
  )
  while (!exists) {
    exists <- release_exists_slow(tag, repo)
  }
}

## Upload files to release -------------------------------------------
# Please commit any pending changes a new release
files <- map_chr(c("rds", "rdata", "gpkg", "dp"), tar_read_raw)
pb_upload(
  file = files,
  repo = repo,
  tag = tag,
  overwrite = TRUE
)
#
pb_download(
  file = pb_list("jasonelaw/pawmap-data", "latest")$file_name,
  dest = "data/",
  repo = "jasonelaw/pawmap-data",
  tag = "latest"
)
