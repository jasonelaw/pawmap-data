# Poststratification Totals ----------------------------------------------------
# 
# The PAWMAP survey design is a relatively simple two stage stratified panel design. 
# 20 perennial and 12 intermittent sites are selected for each of 4 panels from
# target population of streams within the City of Portland that have at least
# intermittent flow. The sample frame was a LiDAR based stream layer prepared in 2009
# from which a 1 site / km GRTS master sample was selected.

# Of the 12 intermittent sites, 4 are selected from within Forest Park and 8 from
# outside Forest Park. The "two stage" aspect of the design is because initially 
# we do not know whether a site is part of the target population (ditches, wetlands,
# and other non-target features are present in the sample frame) or the flow 
# duration status of each site. So, we must examine every site in order to 
# determine whether it is perennial, intermittent, or ephemeral. For the analysis 
# of this data, the sampling process is treated as
# a simple random sample and the data is post-stratified using watershed,
# subwatershed, whether the station is within Forest Park, and the flow duration.

# This script estimates the size of the target population in kms of stream using
# site recon data.

# It also prepares the population total crosstabs for the watershed, 
# subwatershed, Forest Park status using geoprocessing of the master sample, 
# watershed layer, and Forest Park boundary layer (the actual  layer used was
# prepared by Jason Law and represents an amalgamation of large West side parks
# like Washington Park, arboretum, and Audubuon society properties). 

# Finally, the estimated population total flow duration within each subwatershed 
# x Forest Park area is estimated using two different methods.
conflictRules("Hmisc", exclude = c("summarize", "src"))
library(tidyverse)
library(sf)
library(survey)
library(rmsb)
here::i_am("01b-poststratification-totals.r")

# Functions --------------------------------
distributeSlice <- function(x, .dim, from = 3, to = 1:2){
  dims <- dim(x)
  j  <- setdiff(1:length(dims), .dim)
  k  <- setdiff(1:(dims[.dim]), from)
  At <- abind::asub(x, to,   .dim)
  Af <- abind::asub(x, from, .dim)
  add <- sweep(prop.table(At, j), j, Af, FUN = "*")
  add[!is.finite(add)] <- 0
  At <- At + add
  abind::afill(x) <- At
  ret <- abind::asub(x, k, .dim)
  ret
}

max_duration <- function(x) {
  factor(x, 
    level = levels(x), 
    labels = str_replace(lvls, "/.+", ""), 
    ordered = TRUE
  )
}

min_duration <- function(x) {
  factor(x, 
    level = levels(x), 
    labels = str_replace(lvls, ".+/", ""), 
    ordered = TRUE
  )
}

as_freq <- function(x) {
  x |> 
    as.data.frame() |>
    filter(Freq > 0)
    
}

fct_as_logical <- function(x) {
  as.logical(as.numeric(x) - 1)
}
# Old Totals -------------------------------------------------------------------
# Old totals without subwatersheds; not sure of unit - km? These are included 
# only for comparison.

old_pop <- data.frame(
  watershed = c(
    "Columbia Slough", "Johnson Creek", 
    "Tualatin River", "Willamette River"
  ),
  in_for_par = rep(c(F,T), each = 4),
  freq = c(130, 101, 95, 159, 0, 0, 0, 187)
) |>
  filter(freq > 0)

# Spatial Layer, Sample Frame, and Recon data prep -----------------------------
sub <- read_sf("output/01-layers.gpkg", "watershed")
fp <- read_sf("output/01-layers.gpkg", "forest_park")

cli::cli_progress_step("Read and transform stream layer")
slyr <- read_sf(
  dsn = "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_ProductionData.gdb", 
  layer = "stream_frame"
) |>
  select(PERIOD) |>
  st_intersection(sub) |> 
  st_intersection(fp) |>
  filter(
    !is.na(watershed), 
    !(watershed %in% c("Columbia River", "Willamette East"))
  ) |>
  mutate(Freq = units::set_units(st_length(Shape), km))

cli::cli_progress_step("Read and transform master sample layer")
# There are a bunch of sites that are marked target in `pawmap_master_sample`
# that are outside of the subwatershed layer. These are almost all sites that
# on the Willamette River or it's connection lines. I think I remember hand
# editing these out. In retrospect, it would have been easier to leave them.
ms <- read_sf(
  dsn = "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_ProductionData.gdb",
  layer = "pawmap_master_sample"
) |> 
  select(location_code, target) |> 
  filter(target == 1) |>
  st_join(sub) |> 
  relocate(Shape, .after = everything()) 

cli::cli_progress_step("Read and transform master sample recon table")
lvls <- c(
  "Ephemeral","Intermittent/Ephemeral", "Intermittent", 
  "Perennial/Intermittent", "Perennial"
)

recon <- readxl::read_excel(
  path = '//besfile1/besinfo/emap/SiteInformation/PAWMAP Master Recon List.xlsx', 
  sheet = 1, 
  skip = 1, 
  .name_repair = snakecase::to_snake_case
)
recon <- recon |>
  filter(watershed != "Willamette East") |>
  rename(in_forest_park = in_for_par) |>
  mutate(
    flow_duration = na_if(flow_duration, "NA"),
    flow_duration = factor(flow_duration, levels = lvls),
    in_forest_park = as.logical(in_forest_park),
    target_population = target_population == "Target",
  ) |>
  select(
    location_code, watershed, subwatershed, flow_duration, in_forest_park, 
    overall_status, target_population
  )

# Population totals ----------------------------------------
cli::cli_progress_step("Calculate total stream length in watersheds x forest park.")

map_total <- slyr |>
  st_drop_geometry() |>
  count(watershed, subwatershed, in_forest_park, wt = Freq, name = "Freq") |>
  arrange(watershed, subwatershed) |>
  mutate(Freq = as.numeric(Freq))
#hucs <- get_huc(st_as_sfc(st_bbox(sub)))
#nhdplusTools::download_nhdplushr(here::here("cache", "nhd"), unique(str_sub(hucs$id, 1, 4)))

# Estimate proportion target ---------------------------------------------------
cli::cli_progress_step("Estimate proportion target in watersheds x forest park")
recon_target <- recon |> 
  filter(!is.na(target_population)) |> 
  mutate(
    target_population = if_else(overall_status == "Non target - ephemeral", TRUE, target_population)
  ) |>
  select(location_code, watershed, subwatershed, in_forest_park, target_population)

des <- svydesign(
  ids = ~ 1, 
  data = recon_target,
  weights = rep(1, nrow(recon_target))
) |>
  postStratify(
    strata = ~ watershed + subwatershed + in_forest_park,
    population = map_total |> 
      semi_join(
        y = recon_target, 
        by = c("watershed", "subwatershed", "in_forest_park")
      ),
    partial = TRUE
  )
target_total <- svytable(~ watershed + subwatershed + in_forest_park + target_population, design = des)
target_total <- as_freq(target_total) |> 
  filter(target_population == "TRUE") |> 
  select(-target_population) |>
  mutate(in_forest_park = fct_as_logical(in_forest_park)) |> 
  arrange(watershed, subwatershed, in_forest_park)

# Survey estimate and allocate uncertain using a heuristic ---------------------

cli::cli_progress_step(
    "Estimate flow duration (within watersheds x forest park) with survey estimate + a hack using target totals for post stratification totals"
)
# Select reconned sites that have a slow duration
recon_flow <- recon |>
  filter(!is.na(flow_duration)) |>
  mutate(
    subwatershed.in_forest_park = interaction(subwatershed, in_forest_park, drop = TRUE),
    watershed.in_forest_park = interaction(watershed, in_forest_park, drop = TRUE),
    Y = rms::Ocens(
      a = min_duration(flow_duration), 
      b = max_duration(flow_duration)
    )
  )

des <- svydesign(ids = ~ 1, data = recon_flow) |>
  postStratify(
    strata = ~ watershed + subwatershed + in_forest_park, 
    population = target_total,
    partial = TRUE
  )

svy_tot <- svytable(
  formula = ~ subwatershed + flow_duration + in_forest_park, 
  design = des
) |>
  distributeSlice(2, 2, c(1,3)) |>
  distributeSlice(2, 3, c(2,4)) |>
  round(1)

# Model estimates for flow duration -------------------------------------------
# Model is a Bayesian ordinal  logistic regression.
cli::cli_progress_step("Estimate flow duration %")

#msr$watershed.in_forest_park <- interaction(msr$watershed, msr$in_forest_park, drop = TRUE)
g <- rmsb::blrm(
  formula = Y ~ subwatershed.in_forest_park, 
  data = as.data.frame(recon_flow), 
  iprior = 0, 
  conc = 0.54,
  iter = 4000,
  sampling.args = list(cores = 4)
)

population_ref_grid <- recon_flow |> 
  as.data.frame() |>
  distinct(watershed, subwatershed, in_forest_park, subwatershed.in_forest_park) |>
  mutate(
    x = as.character(1:n())
  )

pred_blrm <- predict(
  g, 
  newdata = population_ref_grid, 
  type = "fitted.ind"
)

population_total <- population_ref_grid |>
  left_join(pred_blrm, by = join_by(x == x)) |>
  mutate(y = stringr::str_replace(y, "Y=", "")) |>
  rename(flow_duration = y) |>
  left_join(
    y = target_total,
    by = c("watershed", "subwatershed", "in_forest_park")
  ) |>
  mutate(
    est_olr = round(Freq * Mean, 1),
    est_olr_lower = round(Freq * Lower, 1),
    est_olr_upper = round(Freq * Upper, 1)
  ) |>
  select(watershed, subwatershed, in_forest_park, flow_duration, est_olr) |>
  left_join(
    y = svy_tot |> 
      as.data.frame(responseName = "est_svy") |>
      mutate(est_svy = replace_na(est_svy, 0)) |>
      mutate(in_forest_park =fct_as_logical(in_forest_park)), 
    by = c("subwatershed", "flow_duration", "in_forest_park")
  ) 

readr::write_csv(target_total, file = here::here("output/01-target-totals.csv"))
readr::write_csv(population_total, file = here::here("output/01-population-totals.csv"))
cli::cli_progress_done()

