bad_detections <- function(x, counts_only = F) {
  detection_counts <- x |>
    count(detection_type, distance_category)
  addtl <- detection_counts |>
    filter(
      detection_type == "Additional Detection",
      !is.na(distance_category)
    )
  flyover <- detection_counts |>
    filter(
      detection_type == "Flyover",
      !distance_category %in% c("Assoc", "Indep")
    )
  typical <- detection_counts |>
    filter(
      detection_type == "Typical",
      !distance_category %in% c("0-50", ">50")
    )
  bad_counts <- bind_rows(addtl, flyover, typical)
  if (identical(counts_only, TRUE)) {
    bad_counts
  } else {
    x |>
      semi_join(
        bad_counts,
        by = c("detection_type", "distance_category")
      )
  }
}

get_avian_data <- function() {
  sql <- r"(
    SELECT * 
    FROM V_RPT_AVIAN_POINT_COUNT_SPECIES_DATA;
  )"
  con <- BESdata:::watershed()
  tbl <- dplyr::tbl(con, "V_RPT_AVIAN_POINT_COUNT_SPECIES_DATA")
  ret <- tbl |>
    rename(
      survey_identifier = avian_point_count_survey_id,
      location_code = site_identifier,
      distance_category = historical_fixed_distance_radius
    ) |>
    rename_with(\(x) str_replace(x, "^avian_", "")) |>
    rename_with(\(x) str_replace(x, "_name$", "")) |>
    rename(common_name = common) |>
    select(-ends_with("_id"), -site_id) |>
    filter(project == "PAWMAP") |>
    select(
      project,
      protocol,
      location_code,
      survey_identifier,
      survey_start,
      time_bracket,
      distance_category,
      distance_meter,
      detection_type,
      species_code,
      common_name,
      number_observed,
      detection_code,
      is_flock,
      is_juvenile,
      notes,
      update_by,
      update_date
    ) |>
    collect()
  ret <- ret |>
    mutate(
      survey_identifier = str_c(
        location_code,
        "-",
        format(as.Date(survey_start), "%Y%m%d")
      ),
      is_juvenile = is_juvenile == "Yes",
      is_flock = is_flock == "Yes"
    )
  ret <- split(ret, ret$protocol)
  ret <- lapply(ret, \(x) x[, !sapply(x, \(x) all(is.na(x)))])
  # # P0892 has a single entry for detection code: 6/20/2012
  # ret$`Huff Fixed Radius` <- ret$`Huff Fixed Radius` |>
  #   dplyr::select(-detection_code)
  ret
}

get_avian_traits <- function() {
  sql <- r"(
    SELECT *  
    FROM [dbo].[V_RPT_AVIAN_SPECIES];
  )"
  con <- BESdata:::watershed()
  traits <- dbGetQuery(con, sql)
  traits |>
    tibble::as_tibble()
}

add_survey_count <- function(x) {
  x |>
    left_join(
      x |>
        distinct(location_code, survey_identifier, year = year(survey_start)) |>
        dplyr::add_count(location_code, year, name = "n_survey") |>
        select(-year),
      by = c("location_code", "survey_identifier")
    )
}

## functions for reverse scores - high scores for these metrics are undesirable
#    scores only change over narrow range of metric
pct_tol_spp <- approxfun(list(0.4, 0.2), c(0, 10), rule = 2, na.rm = TRUE)
pct_omgrn_spp <- approxfun(list(0.55, 0.35), c(0, 10), rule = 2, na.rm = TRUE)
pct_grgln_spp <- approxfun(list(0.6, 0.35), c(0, 10), rule = 2, na.rm = TRUE)

rescale10 <- function(x) {
  (x / max(x)) * 10
}

calculate_avian_metrics <- function(data, traits) {
  traits <- traits |>
    filter(bii_include_in_bll) |>
    select(
      common_name,
      non_native_species,
      presence_migratory_neotropical,
      starts_with("bii_"),
      -bii_notes
    )

  stopifnot(any(is.na(traits)))

  fixed <- data$`Huff Fixed Radius`
  fixed <- fixed |>
    add_survey_count() |>
    dplyr::filter(
      n_survey >= 3,
      !is_juvenile,
      (detection_type == "Typical" & distance_category %in% "0-50") |
        (detection_type == "Flyover" &
          distance_category %in% c('Assoc', '0-50'))
    ) |>
    mutate(year = lubridate::year(survey_start)) |>
    select(location_code, year, common_name, number_observed)

  distance <- data$`PAWMAP Specific Distance`
  distance <- distance |>
    add_survey_count() |>
    dplyr::filter(
      n_survey >= 3,
      !is_juvenile,
      detection_type %in% c("Typical", "Flyover"),
      distance_meter < 50
    ) |>
    mutate(year = lubridate::year(survey_start)) |>
    select(location_code, year, common_name, number_observed)

  bii_counts <- bind_rows(fixed, distance) |>
    count(location_code, year, common_name, wt = number_observed) |>
    inner_join(traits, by = "common_name")

  bii_metrics <- bii_counts |>
    summarise(
      n_spp_native = sum(non_native_species),
      n_spp_neotrop = sum(presence_migratory_neotropical),
      n_spp_natcavnest = sum(bii_nest_code %in% "NCAV" & !non_native_species),
      n_spp_foliageglean = sum(bii_foraging_code %in% "FG"),
      p_spp_warbler = mean(bii_warbler),
      p_spp_insectivore = mean(bii_diet_code %in% "IN"),
      p_spp_barkglean = mean(bii_foraging_code %in% c("BG")),
      p_spp_tolerant = pct_tol_spp(mean(bii_tolerance_code %in% "T")),
      p_spp_omnigran = pct_omgrn_spp(mean(bii_diet_code %in% c("OM", "GR"))),
      p_spp_groundglean = pct_grgln_spp(mean(bii_foraging_code %in% "GG")),
      n_ind_woodlandgn = sum(n * (bii_nest_code %in% "WGR")),
      n_ind_nestsensitive = sum(n * (bii_nest_code %in% c("WGR", "NCAV"))),
      n_ind_intolerant = sum(n * (bii_tolerance_code %in% "I")),
      .by = c(location_code, year)
    ) |>
    # Scale scores so max = 10;
    mutate(
      across(n_spp_native:n_ind_intolerant, rescale10)
    )

  bii_scores <- bii_metrics |>
    mutate(
      # sum rows for total score;
      total_bii_score = rowSums(pick(n_spp_native:n_ind_intolerant)),
      # multiply sum of 13 metrics by 10/13 to normalize to 100
      total_bii_score = total_bii_score / 13 * 10,
      # rounding for display
      across(n_spp_native:total_bii_score, \(x) signif(x, 3))
    )
}
