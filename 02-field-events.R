# Field Event Data -------------------------------------------------------------
# This script generates a table of field events. There is no date filter and all
# events in each respective data source are fetched.
#_______________________________________________________________________________

library(tidyverse)
library(odbc)

## Water Quality ---------------------------------------------------------------
cli::cli_progress_step("Read all water quality events")

con <- BESdata:::dbConnect("JANUS")
qry <- r"(
SELECT DISTINCT
  location_code,
  sample_code as event_id, 
  'Water Quality' as event_type,
  sample_begin_time as event_start,
  sample_end_time as event_end,
  storm_affected
FROM JANUS_ELEMENT
WHERE project_name = 'PAWMAP';
)"
wq_events <- dbGetQuery(con, qry)

## Habitat ---------------------------------------------------------------------
cli::cli_progress_step("Read habitat events")
con <- dbConnect(
  odbc::odbc(), 
  .connection_string = glue::glue_data(
    .x = list(
      driver = "ODBC Driver 17 for SQL Server", 
      server = "BESREPORTS", 
      database = "WATERSHED"
    ), 
    "driver={{{driver}}};server={server};database={database};trusted_connection=YES"
  ),
  timezone = "America/Los_angeles",
  timezone_out = "America/Los_angeles"
)
qry <- r"(
SELECT DISTINCT
  site_identifier as location_code, 
  event_id = CAST(sample_event_id as varchar), 
  sample_event_type as event_type, 
  collection_start as event_start, 
  collection_start as event_end 
  FROM SAMPLE_EVENT 
    LEFT JOIN SITE
      ON [SAMPLE_EVENT].[site_id] = [SITE].[site_id]
  WHERE site_identifier LIKE 'P%';
)"
hab_events <- as_tibble(dbGetQuery(con, qry))

# Fish Sampling ----------------------------------------------------------------
cli::cli_progress_step("Read fish survey events")
qry <- r"(
SELECT DISTINCT
  site_identifier as location_code, 
  event_id = CAST(fish_event_id as varchar),
  event_type = 'Fish', 
  collection_start as event_start, 
  collection_end as event_end
  FROM V_RPT_FISH_EVENT
  WHERE fish_project_name = 'PAWMAP';
)"
fish_events <- as_tibble(dbGetQuery(con, qry))

# Avian Sampling ---------------------------------------------------------------
cli::cli_progress_step("Read avian survey events")
qry <- r"(
SELECT DISTINCT
  site_identifier as location_code, 
  event_id = CAST(avian_point_count_survey_id as varchar),
  event_type = 'Avian', 
  survey_start as event_start, 
  survey_end as event_end 
  FROM V_RPT_AVIAN_POINT_COUNT_SURVEY
  WHERE avian_project_name = 'PAWMAP';
)"
avian_events <- as_tibble(dbGetQuery(con, qry))

# Writing all events to file ---------------------------------------------------
cli::cli_progress_step("Writing events to file")
pawmap_events <- bind_rows(fish_events, avian_events, hab_events, wq_events) |>
  filter(event_end < cutoff_time)
readr::write_csv(pawmap_events, "output/02-field-events.csv")
cli::cli_progress_done()
