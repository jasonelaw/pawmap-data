# Query PAWMAP Fish counts

library(BESdata)
library(dplyr)
library(dbplyr)

get_fish_data <- function(events, return_metric = c('counts', 'lengths')) {
  return_metric <- match.arg(return_metric)

  events <- map(split(events, events$event_type), \(x) {
    unnest(x, event_attributes)
  })
  events <- events[["Fish"]]
  # query data on number of surveys & transects
  # con <- BESdata:::watershed()
  #
  # event_tbl <- dplyr::tbl(con, 'V_RPT_FISH_EVENT') %>%
  #   select(
  #     site_id,
  #     collection_start_date = collection_start,
  #     matches("^subreach_[a-n]{2}_fished$")
  #   )

  # sites_tbl <- tbl(con, 'site') %>%
  #   select(site_id, site_identifier) %>%
  #   # limit to PAWMAP & PM-Willamette surveys
  #   filter(site_identifier %LIKE% 'P____' | site_identifier %LIKE% 'WILL-__')
  #
  # site_events_tbl <- left_join(sites_tbl, event_tbl, by = 'site_id') %>%
  #   collect()

  #BESdata:::dbDisconnect(con)

  ### Tally fish counts ###
  # Tally number of fish transects on each date
  # ntrans <- events |>
  #   mutate(
  #     fished = fished_name
  #   ) |>
  #   summarise(
  #     num_trans = rowSums(
  #       across(matches("^subreach_[a-n]{2}_fished$")),
  #       na.rm = TRUE
  #     ),
  #     .by = c(
  #       location_code,
  #       event_start,
  #       fished_name,
  #       fished_none_collected_name,
  #       number_of_subreaches_sampled
  #     )
  #   )
  # trans_dont_match <- ntrans |>
  #   filter(number_of_subreaches_sampled != num_trans) |>
  #   nrow()
  # if (trans_dont_match > 0) {
  #   warning(
  #     "There are mismatches between `number_of_subreaches_sampled` and a count of the `subreach_xx_fished` fields"
  #   )
  # }
  # Non-fish to exclude from counts
  # nonFish <- c(
  #   "Coastal Giant Salamander",
  #   "American Bullfrog",
  #   "Signal Crayfish",
  #   "Northwestern Salamander",
  #   "crayfish",
  #   "Pacific Treefrog",
  #   "Rough-skinned Newt"
  # )

  # Table of fish lengths
  fish_lengths <- read.fish(start = as.Date('2010-01-01'))
  fish_lengths <- fish_lengths |>
    as_tibble() |>
    rename(
      location_code = site_identifier,
      start_time = collection_start_date,
      end_time = collection_end_date,
      fish_length = fish_length_mm
    ) |>
    select(
      location_code,
      start_time,
      end_time,
      taxon_name,
      common_name,
      fish_length,
      clipped,
      mortality,
      anomaly
    ) %>%
    semi_join(events, by = "location_code") |>
    mutate(
      across(clipped:anomaly, \(x) x == "Yes"),
      fish_length = units::set_units(fish_length, "mm", mode = "character"),
      event_identifier = create_event_id("Fish", location_code, start_time)
    )
  # # Remove non-fish and limit to PAWMAP or PM-Willamette
  # filter(
  #   #!common_name %in% nonFish &
  #   grepl('^P\\d{4}|^WILL-\\d{2}', site_identifier)
  # ) %>%
  #   full_join(numTrans_tbl)

  if (return_metric == 'lengths') {
    return(fish_lengths)
  } else {
    # Table of fish counts
    fish_counts <- fish_lengths %>%
      count(
        site_identifier,
        collection_start_date,
        common_name,
        num_trans,
        name = "count"
      ) %>%
      #to correct for no fish collected = 1
      mutate(count = ifelse(is.na(common_name), 0, count))

    fish_counts
  }
}
