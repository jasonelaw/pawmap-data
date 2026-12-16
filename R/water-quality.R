# Fetch Water Quality Data -----------------------------------------------------
# TODO Add method speciation metatdata;
# TODO fix method_fraction where it varies or wrong

get_water_quality <- function(end) {
  cli::cli_progress_step("Downloading water quality data")
  wq <- read.janus(
    project_name = "PAWMAP",
    # start = as.Date("2024-07-01"),
    end = lubridate::as_date(end)
  )
  wq <- as_tibble(wq)
  # Remove data with issues
  cli::cli_progress_step("Remove data with issues")
  # check_reanalysis(wq)
  wq <- select_max_reanalysis(wq)

  # Transformations
  cli::cli_progress_step("Apply data transformations")
  analyte_map <- c(
    "Nitrate-nitrogen" = "Nitrate as Nitrogen",
    "Total Kjeldahl nitrogen (TKN)" = "Nitrogen, Total Kjeldahl (TKN)",
    "Total Kjeldahl nitrogen (TKN)" = "Total Kjeldahl Nitrogen",
    "Total phosphorus" = "Phosphorus",
    "Total organic carbon" = "Total Organic Carbon",
    "Hardness" = "Hardness, total",
    "ph" = "pH"
  )
  wq |>
    mutate(
      result_nd = case_when(
        nd == "<" ~ -1,
        nd == ">" ~ 1,
        nd == "" ~ 0
      ),
      analyte_name = forcats::fct_recode(factor(analyte_name), !!!analyte_map),
      qualifier = paste0(qualifiers, ": ", qualifier_text),
      unit = stringi::stri_replace_all_fixed(
        analyte_units,
        c("MPN", "CaCO3", "NTU", "ntu", "pH Units", "umhos/cm", "mg/M3"),
        c(rep("1", 5), "uS/cm", "mg/m^3"),
        vectorize_all = FALSE
      ),
      unit = units::mixed_units(rep(1, length(unit)), unit),
      unit = as.character(units(unit))
    ) |>
    select(
      location_code,
      sample_code,
      sample_fraction = sample_fraction_name,
      sample_type,
      sample_end_time,
      analyte_name,
      result = numeric_result,
      nd,
      unit,
      qualifier,
      storm_affected,
      method_code,
      analyte_result_id
    )
}

check_reanalysis <- function(x) {
  dup <- duplicate_difference(x)
  cli::cli_inform("{nrow(dup)} re-analysis value{?s} found")

  if (nrow(dup) > 0) {
    should_check <- dup[dup$pct_diff > 0.1 & abs(dup$z) > 0.5, ]
    cli::cli_warn(
      c(
        "There were { nrow(should_check) } re-analysis with greater than ",
        "10% difference ({ should_check$pct_diff }) and 0.5 z score difference.",
        "({ should_check$z })"
      ),
      use_cli_format = TRUE
    )
  }
}

check_water_quality <- function(x) {
  stopifnot(
    nrow(duplicate_results(x)) == 0L
  )
}

duplicate_results <- function(x) {
  x |>
    add_count(location_code, sample_code, analyte_name, name = "n_results") |>
    filter(n_results > 1)
}


pct_diff <- function(x1, x2) {
  abs(x1 - x2) / mean(c(x1, x2))
}


duplicate_difference <- function(x) {
  sd <- x |>
    summarize(
      sd = sd(numeric_result),
      .by = c(location_code, analyte_name)
    )

  duplicate_results(x) |>
    arrange(analyte_name, sample_code, qualifiers) |>
    mutate(
      result_id = row_number(),
      .by = c(analyte_name, sample_code)
    ) |>
    pivot_wider(
      id_cols = c(location_code, analyte_name, sample_code),
      names_from = c(result_id),
      values_from = c(numeric_result, qualifiers, qualifier_text)
    ) |>
    left_join(sd, by = c("location_code", "analyte_name")) |>
    mutate(
      pct_diff = pct_diff(numeric_result_1, numeric_result_2),
      z = (numeric_result_1 - numeric_result_2) / sd
    )
}

# Select the re-analysis with the largest value - meant to be conservative.
select_max_reanalysis <- function(x) {
  cli::cli_progress_step(
    "Selecting the maximum value of any sample re-analysis"
  )
  x |>
    slice_max(
      numeric_result,
      n = 1,
      with_ties = FALSE,
      by = c(location_code, sample_code, analyte_name)
    )
}

add_safe_analyte_names <- function(
  x,
  replace = TRUE,
  name = "analyte_name"
) {
  stopifnot(rlang::has_name(x, "analyte_name"))
  cls <- class(x$analyte_name)
  if (cls == "character") {
    safe_names <- snakecase::to_snake_case(x$analyte_name)
  } else if (cls == "factor") {
    safe_names <- forcats::fct_relabel(x$analyte_name, snakecase::to_snake_case)
  } else {
    stop("Analyte name is not factor or character")
  }
  x |>
    mutate(
      "{name}" := safe_names
    )
}

pivot_water_quality <- function(x) {
  #cli::cli_progress_step("Create wide dataset for convenience")
  is_impute <- hasName(x, ".imp")
  ids <- if (is_impute) {
    c(
      ".imp",
      ".id",
      "location_code",
      "sample_code",
      "sample_type",
      "sample_end_time",
      "storm_affected"
    )
  } else {
    c(
      "location_code",
      "sample_code",
      "sample_type",
      "sample_end_time",
      "storm_affected"
    )
  }
  x |>
    add_safe_analyte_names(name = "analyte_code") |>
    # select(-qualifiers, -analyte_name) |>
    pivot_wider(
      id_cols = all_of(ids),
      names_from = c(analyte_code),
      values_from = c(result, nd),
      names_repair = "universal"
    )
}

# Impute Water Quality ---------------------------------------------------------

impute_water_quality <- function(wq, locations) {
  # Location metadata
  locations <- locations |>
    sf::st_drop_geometry() |>
    dplyr::select(location_code, watershed, subwatershed, flow_duration)

  # name_map <- wq |>
  #   dplyr::distinct(analyte_name) |>
  #   add_safe_analyte_names(x, name = "wide_name")

  wqw <- locations |>
    inner_join(
      wq |>
        pivot_water_quality() |>
        select(-starts_with("nd_")),
      by = "location_code"
    ) |>
    mutate(
      uflow_duration = as.factor(flow_duration),
      uwatershed = forcats::fct_relabel(as.factor(watershed), make.names),
      usubwatershed = forcats::fct_relabel(as.factor(subwatershed), make.names),
      uwatershed_subwatershed = forcats::fct_cross(
        uwatershed,
        usubwatershed,
        keep_empty = FALSE
      ),
      cycle = as_tibble(cyclic_encoding(sample_end_time, "year")),
      year = lubridate::decimal_date(sample_end_time),
      ulocation_code = as.integer(as.factor(location_code)),
      across(starts_with("result_") & !result_ph, log)
    ) |>
    #select(sample_code, location_code, cycle, starts_with("result")) |>
    unnest(cycle) |>
    relocate(starts_with("result_"), .after = everything())

  # Set up predictor matrix
  analytes <- names(wqw)[str_detect(names(wqw), "result_")]
  ini <- mice(wqw, maxit = 0)
  pred <- ini$predictorMatrix
  meth <- ini$method

  # Zero out all non-analyte columns so they aren't entered redundantly
  pred[, setdiff(names(wqw), analytes)] <- 0
  # Set up 2l.pmm for all analyte columns
  meth[analytes] <- "2l.pmm"
  # Level-2 cluster (random intercept -> partial pooling)
  pred[analytes, "ulocation_code"] <- -2
  # Fixed effect groups
  pred[analytes, c("uflow_duration", "uwatershed")] <- 1
  # Other level 2 fixed effect regression parameters
  pred[analytes, c("year", "sin.year", "cos.year")] <- 1

  # Run multiple imputation
  imp <- mice(
    wqw,
    method = meth,
    predictorMatrix = pred,
    m = 20,
    maxit = 10,
    seed = 123
  )

  # 4. Back-transform concentrations in each completed dataset if needed
  imp_long <- complete(imp, action = "long", include = TRUE) %>%
    mutate(across(starts_with("result_") & !result_ph, exp)) |>
    select(-starts_with("u"))
  imp <- as.mids(imp_long)

  # complete(imps, action = "long", include = F) |>
  #   pivot_longer(
  #     cols = starts_with("result"),
  #     names_to = "wide_name",
  #     values_to = "result"
  #   ) |>
  #   mutate(wide_name = str_replace(wide_name, "result_", "")) |>
  #   left_join(name_map, by = "wide_name") |>
  #   anti_join(wq, by = c("sample_code", "analyte_name")) |>
  #   left_join(sample_metadata, by = c("sample_code", "location_code")) |>
  #   mutate(
  #     sample_fraction = NA_character_,
  #     unit = NA_character_,
  #     nd = NA_character_,
  #     qualifier = NA_character_,
  #     method_code = "IMPUTED",
  #     analyte_result_id = NA_character_
  #   ) |>
  #   select(.imp, .id, all_of(names(wq)))
  imp
}

combine_impute <- function(wq, imps) {
  full <- pivot_water_quality(wq) |>
    distinct(sample_code) |>
    mutate(.id = row_number()) |>
    expand_grid(.imp = 1:5, analyte_name = unique(wq$analyte_name))

  full |>
    left_join(wq, by = c("sample_code", "analyte_name")) |>
    rows_patch(
      wq_impute |> select(-analyte_result_id),
      by = c(".imp", ".id", "sample_code", "analyte_name")
    )
}
# Water Quality Criteria -------------------------------------------------------
# Pool standard values across imputed values; assume data.frame is indexed by sample_code, standard_type, .id, and .imp. This averages across values of .imp and returns
pool_criteria <- function(x) {
  x |>
    summarize(
      standard_value = list(mice::pool.scalar(standard_value, 0)),
      standard_value_se = map_dbl(standard_value, \(x) sqrt(x$t)),
      standard_value = map_dbl(standard_value, \(x) x$qbar),
      .by = c(sample_code, standard_type, .id)
    ) |>
    select(-.id)
}

toxic_criteria <- function() {
  ret <- tibble::tribble(
    ~analyte_name , ~sample_fraction , ~standard_type , ~standard_value ,
    "Alkalinity"  , "None"           , "chronic"      , 2e4             ,
    "Mercury"     , "Total"          , "acute"        ,   2.4           ,
    "Mercury"     , "Total"          , "chronic"      ,   1.2e-2        ,
    "Chloride"    , "None"           , "acute"        ,   8.6e5         ,
    "Chloride"    , "None"           , "chronic"      ,   2.3e5         ,
    "Iron"        , "Total"          , "chronic"      , 1e3             ,
  )
  ret$standard_value <- units::mixed_units(
    ret$standard_value,
    "ug/L",
    mode = "character"
  )
  ret$standard_unit <- "ug/L"
  ret
}

conventional_criteria <- function() {
  ret <- tibble::tribble(
    ~analyte_name      , ~standard_type             , ~standard_value , ~standard_unit ,
    "Chlorophyll a"    , NA_character_              ,   0.015         , "mg/L"         ,
    "E. coli"          , "90 day mean"              , 126             , "1/100 ml"     ,
    "E. coli"          , "single sample"            , 406             , "1/100 ml"     ,
    "Dissolved oxygen" , "active spawning"          ,  11             , "mg/L"         ,
    "Dissolved oxygen" , "cold water"               ,   8             , "mg/L"         ,
    "Dissolved oxygen" , "cool water"               ,   6.5           , "mg/L"         ,
    "Dissolved oxygen" , "warm water"               ,   5.5           , "mg/L"         ,
    "pH"               , "Willamette basin minimum" ,   6.5           , "1"            ,
    "pH"               , "Willamette basin maximum" ,   8.5           , "1"
  )
  ret$standard_value <- units::mixed_units(
    ret$standard_value,
    ret$standard_unit,
    mode = "character"
  )
  ret$sample_fraction <- "None"
  ret
}

ammonia_criteria <- function(wq) {
  cli::cli_progress_step("Calculating ammonia standards.")

  wqw <- pivot_water_quality(wq)
  nh4_acute <- ORDEQWaterQualityCriteria::nh4Criteria(
    pH = wqw$result_ph,
    Cel = wqw$result_temperature,
    toxicity = "acute"
  )

  nh4_acute <- tibble(
    analyte_name = "Ammonia-nitrogen",
    sample_fraction = "None",
    standard_type = "acute",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(nh4_acute, "mg/L", mode = "character"),
    standard_unit = "mg/L"
  )

  nh4_chronic <- ORDEQWaterQualityCriteria::nh4Criteria(
    pH = wqw$result_ph,
    Cel = wqw$result_temperature,
    toxicity = "chronic"
  )

  nh4_chronic <- tibble(
    analyte_name = "Ammonia-nitrogen",
    sample_fraction = "None",
    standard_type = "chronic",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(nh4_chronic, "mg/L", mode = "character"),
    standard_unit = "mg/L"
  )

  ret <- bind_rows(nh4_acute, nh4_chronic)
  ret$standard_value <- units::mixed_units(ret$standard_value)
  ret
}

metal_criteria <- function(wq) {
  cli::cli_progress_step("Calculating metal standards.")
  wqw <- pivot_water_quality(wq)
  stopifnot(
    rlang::has_name(wqw, "result_hardness")
  )
  # Dissolved lead and zinc use hardness dependent
  #
  pb_acute <- ORDEQWaterQualityCriteria::metalCriteria(
    wqw$result_hardness,
    analyte = "Pb",
    "acute"
  )
  pb_acute <- tibble(
    analyte_name = "Lead",
    sample_fraction = "Dissolved",
    standard_type = "acute",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(pb_acute, "ug/L", mode = "character"),
    standard_unit = "ug/L"
  )

  pb_chronic <- ORDEQWaterQualityCriteria::metalCriteria(
    wqw$result_hardness,
    analyte = "Pb",
    "chronic"
  )
  pb_chronic <- tibble(
    analyte_name = "Lead",
    sample_fraction = "Dissolved",
    standard_type = "chronic",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(pb_chronic, "ug/L", mode = "character"),
    standard_unit = "ug/L"
  )

  zn_acute <- ORDEQWaterQualityCriteria::metalCriteria(
    wqw$result_hardness,
    analyte = "Zn",
    "acute"
  )
  zn_acute <- tibble(
    analyte_name = "Zinc",
    sample_fraction = "Dissolved",
    standard_type = "acute",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(zn_acute, "ug/L", mode = "character"),
    standard_unit = "ug/L"
  )

  zn_chronic <- ORDEQWaterQualityCriteria::metalCriteria(
    wqw$result_hardness,
    analyte = "Zn",
    "chronic"
  )
  zn_chronic <- tibble(
    analyte_name = "Zinc",
    sample_fraction = "Dissolved",
    standard_type = "chronic",
    sample_code = wqw$sample_code,
    standard_value = units::set_units(zn_chronic, "ug/L", mode = "character"),
    standard_unit = "ug/L"
  )
  ret <- bind_rows(pb_acute, pb_chronic, zn_acute, zn_chronic)
  ret$standard_value <- units::mixed_units(ret$standard_value)
  ret
}

# Aluminum
al_criteria <- function(imps) {
  cli::cli_progress_step("Calculating aluminum standards.")
  data <- complete(imps, action = "long")
  crit <- ORDEQWaterQualityCriteria::aluminum_criteria(
    pH = data$result_ph,
    hardness = data$result_hardness,
    DOC = data$result_dissolved_organic_carbon
  )
  crit <- crit[, c("Final_CMC", "Final_CCC")]
  crit$.imp <- data$.imp
  crit$.id <- data$.id
  crit$sample_code <- data$sample_code
  crit <- crit |>
    rename(
      acute = Final_CMC,
      chronic = Final_CCC
    ) |>
    pivot_longer(
      cols = c(acute, chronic),
      names_to = "standard_type",
      values_to = "standard_value"
    )
  crit <- crit |>
    pool_criteria() |>
    mutate(
      standard_value = set_units(standard_value, "ug/L"),
      standard_value_se = set_units(standard_value_se, "ug/L")
    )
  crit <- tibble(
    analyte_name = "Aluminum",
    sample_fraction = "Total",
    standard_unit = "mg/L",
    crit
  )
  crit$standard_value <- units::mixed_units(crit$standard_value)
  crit
}

# Total Phosphorus (TMDL derived)
# Tualatin has several
# Slough
phosphorus_criteria <- function() {
  phos <- tibble(
    analyte_name = "Phosphorus",
    sample_fraction = "Total",
    standard_unit = "mg/L"
  )
  slough <- tibble(
    phos,
    standard_type = "Columbia Slough TMDL",
    standard_value = units::set_units(0.155, "mg/L", mode = "character"),
    geography = "Columbia Slough",
    geography_type = "watershed"
  )
  fanno <- tibble(
    phos,
    standard_type = "Tualatin Subbasin TMDL",
    standard_value = units::set_units(0.13, "mg/L", mode = "character"),
    geography = c("Fanno Creek", "Fanno Tribs"),
    geography_type = "subwatershed"
  )
  rock <- tibble(
    phos,
    standard_type = "Tualatin Subbasin TMDL",
    standard_value = units::set_units(0.19, "mg/L", mode = "character"),
    geography = "Tualatin Stream",
    geography_type = "subwatershed"
  )
  ret <- bind_rows(slough, fanno, rock)
  ret$standard_value <- units::mixed_units(ret$standard_value)
  ret
}

# Copper

#' Get Water Quality Criteria
#'
#' @param wq data.frame of water quality data
#'
#' @returns A data.frame of water quality standard values.
#' @export
#'
#' @examples
get_water_quality_criteria <- function(wq, wq_impute) {
  toxics <- toxic_criteria()
  conv <- conventional_criteria()
  nh4 <- ammonia_criteria(wq)
  metals <- metal_criteria(wq)
  phosphorus <- phosphorus_criteria()
  aluminum <- al_criteria(wq_impute)
  bind_rows(toxics, conv, metals, nh4, phosphorus, aluminum)
}
