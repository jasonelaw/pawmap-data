# Field Event Data -------------------------------------------------------------
# This script generates a table of field events. There is no date filter and all
# events in each respective data source are fetched.
#_______________________________________________________________________________

library(tidyverse)
library(odbc)

# Functions ------------------------------
nest_event_attributes <- function(x) {
  ret <- x |>
    nest(
      .by = c(
        location_code,
        event_identifier,
        event_type,
        event_start,
        event_end,
        method,
        observer,
        comments
      ),
      .key = "event_attributes"
    )

  stopifnot(all(map_int(ret$event_attributes, nrow) == 1L))
  ret |>
    mutate(
      event_attributes = map(event_attributes, as.list)
    )
}

create_event_id <- function(type, location, datetime) {
  datetime <- format(datetime, "%Y%m%d%H")
  sprintf("%s-%s-%s", type, location, datetime)
}

# Event Schema:
# location_code, event_identifier, event_type, event_start, event_end, method, observer, comments, event_attributes
get_events <- function(locations, rain, end = Sys.time()) {
  wq <- get_water_quality_events()
  hab <- get_habitat_events()
  fish <- get_fish_events()
  avian <- get_avian_events()

  events <- bind_rows(
    wq,
    hab,
    fish,
    avian
  ) |>
    mutate(
      event_end = if_else(is.na(event_end), event_start, event_end)
    ) |>
    filter(event_end < end) |>
    semi_join(locations, by = "location_code")
  events |>
    left_join(
      get_event_rain(events, rain, locations),
      by = "event_identifier"
    )
}


## Water Quality ---------------------------------------------------------------

get_water_quality_events <- function() {
  cli::cli_progress_step("Read all water quality events")

  con <- BESdata:::janus()
  wq_events <- tbl(con, "JANUS_ELEMENT")
  wq_events <- wq_events |>
    filter(project_name == "PAWMAP") |>
    rename(
      event_identifier = sample_code,
      event_start = sample_begin_time,
      event_end = sample_end_time,
      observer = collected_by,
      method = sample_type,
    ) |>
    distinct(
      location_code,
      event_identifier,
      event_start,
      event_end,
      observer,
      method,
      storm_affected
    ) |>
    collect()
  wq_events <- wq_events |>
    mutate(
      event_type = "Water Quality",
      comments = NA_character_,
      event_start = if_else(is.na(event_start), event_end, event_start)
    ) |>
    nest_event_attributes()
}


## Habitat ---------------------------------------------------------------------

get_habitat_events <- function(x) {
  cli::cli_progress_step("Read habitat events")

  con <- BESdata:::watershed()
  hab_events <- tbl(con, "SAMPLE_EVENT")
  site <- tbl(con, "SITE")
  hab_events <- hab_events |>
    left_join(site, by = "site_id") |>
    rename(
      location_code = site_identifier,
      event_type = sample_event_type,
      event_start = collection_start,
      event_end = collection_end,
      method = collection_method,
    ) |>
    select(
      location_code,
      event_type,
      event_start,
      event_end,
      method,
      reach_length_m,
      wetted_width_m
    ) |>
    collect()
  hab_events <- hab_events |>
    mutate(
      event_identifier = create_event_id(
        event_type,
        location_code,
        event_start
      ),
      observer = "Field Operations",
      comments = NA_character_
    ) |>
    nest_event_attributes()
  hab_events
}


## Fish Sampling ----------------------------------------------------------------

fished <- tibble::tribble(
  ~fished_name                                     , ~fished , ~not_fished_reason                  ,
  "Fished All 10 Subreaches"                       , TRUE    , NA_character_                       ,
  "Fished Subset of Reaches"                       , TRUE    , NA_character_                       ,
  "Not fished - Equipment Failure"                 , FALSE   , "Equipment Failure"                 ,
  "Not fished - No Permit"                         , FALSE   , "No Permit"                         ,
  "Not fished - Other"                             , FALSE   , "Other"                             ,
  "Not fished - Permit Restriction"                , FALSE   , "Permit Restriction"                ,
  "Not fished - Site Conditions Prohibit Sampling" , FALSE   , "Site Conditions Prohibit Sampling"
)

get_fish_events <- function() {
  cli::cli_progress_step("Read fish survey events")
  con <- BESdata:::watershed()
  fish_events <- dplyr::tbl(con, "V_RPT_FISH_EVENT")
  fish_events <- fish_events |>
    #filter(fish_project_name == "PAWMAP") |>
    rename(
      location_code = site_identifier,
      event_start = collection_start,
      event_end = collection_end,
      method = fish_observe_collect_method_name,
      observer = observer_name
    ) |>
    select(
      location_code,
      event_start,
      event_end,
      observer,
      method,
      panel,
      feature_description,
      sampled_feature_type,
      stream_code,
      stream_name,
      location_description,
      sub_basin,
      HUC,
      state,
      subwatershed_name,
      watershed_name,
      fished_name,
      fished_none_collected_name,
      reviewed_by,
      reviewed_by_date,
      fish_project_name,
      water_temperature_c,
      conductivity,
      dissolved_oxygen,
      ph,
      fish_water_visibility_name,
      number_of_netters,
      fish_wave_form_id,
      fish_wave_form_name,
      volts,
      watts,
      pulse_rate,
      pulse_width,
      amps,
      shock_button_time,
      fishing_time,
      number_of_subreaches_sampled,
      avg_subreach_length,
      total_reach_length_sampled,
      subreach_ab_fished,
      subreach_bc_fished,
      subreach_cd_fished,
      subreach_de_fished,
      subreach_ef_fished,
      subreach_fg_fished,
      subreach_gh_fished,
      subreach_hi_fished,
      subreach_ij_fished,
      subreach_jk_fished,
      update_by,
      update_date,
      comments
    ) |>
    collect()
  fish_events <- fish_events |>
    mutate(
      event_type = "Fish",
      event_identifier = create_event_id(event_type, location_code, event_start)
    ) |>
    nest_event_attributes()
  fish_events
}


## Avian Sampling ---------------------------------------------------------------

get_avian_events <- function() {
  cli::cli_progress_step("Read avian survey events")
  con <- BESdata:::watershed()
  ev <- tbl(con, "V_RPT_AVIAN_POINT_COUNT_SURVEY")
  ev <- ev |>
    rename(
      location_code = site_identifier,
      event_start = survey_start,
      event_end = survey_end,
      method = protocol,
      observer = avian_observer_name,
      wind_beaufort = avian_beaufort_scale_name,
      wind_category = wind_category_name,
      wind_text = historical_wind,
      cloud_cover = cloud_cover_name,
      noise_category = avian_noise_scale_name,
      noise_decibel = sound_meter_decibals,
      comments = notes
    ) |>
    filter(avian_project_name == "PAWMAP") |>
    select(
      location_code,
      event_start,
      event_end,
      method,
      observer,
      comments,
      wind_beaufort,
      wind_category,
      windspeed_mph,
      wind_text,
      noise_category,
      noise_decibel,
      cloud_cover,
      temperature_deg_f
    ) |>
    collect()
  ev |>
    mutate(
      event_type = "Avian",
      event_identifier = create_event_id(event_type, location_code, event_end),
    ) |>
    nest_event_attributes()
}

# Split Events ---------------------------------------------------
# map(
#   split(events, events$event_type),
#   \(x) unnest(x, event_attributes)
# )
