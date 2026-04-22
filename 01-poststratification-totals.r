library(tidyverse)
library(survey)
library(abind)
here::i_am("01-poststratification-totals.r")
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
  afill(x) <- At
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

# Population totals ----------------------------------------
sub <- read_sf("output/01-layers.gpkg", "watershed")
pop <- data.frame(
  watershed = c(
    "Columbia Slough", "Johnson Creek", 
    "Tualatin River", "Willamette River"
  ),
  in_for_par = rep(c(F,T), each = 4),
  freq = c(130, 101, 95, 159, 0, 0, 0, 187)
) |>
  filter(freq > 0)

slyr <- read_sf(
  dsn = "//besfile1/besinfo/emap/GIS/01_Production_Data/PAWMAP_ProductionData.gdb", 
  layer = "stream_frame"
) |>
  select(PERIOD) |>
  st_join(sub) |> 
  filter(!is.na(watershed)) |>
  mutate(stream_length = st_length(Shape))

hucs <- get_huc(st_as_sfc(st_bbox(sub)))
nhdplusTools::download_nhdplushr(here::here("cache", "nhd"), unique(str_sub(hucs$id, 1, 4)))

# Sample verification results -------------------------------
lvls <- c(
  "Ephemeral","Intermittent/Ephemeral", "Intermittent", 
  "Perennial/Intermittent", "Perennial"
)
msr <- readxl::read_excel(
  path = '//besfile1/besinfo/emap/SiteInformation/PAWMAP Master Recon List.xlsx', 
  sheet = 1, 
  skip = 1, 
  .name_repair = snakecase::to_snake_case
)
msr <- msr |>
  mutate(
    watershed.in_for_par = interaction(watershed, in_for_par, drop = TRUE),
    flow_duration = na_if(flow_duration, "NA"),
    flow_duration = factor(flow_duration, levels = lvls),
    in_for_par = as.logical(in_for_par),
    Y = rms::Ocens(
      a = min_duration(flow_duration), 
      b = max_duration(flow_duration)
    )
  ) |>
  filter(!is.na(flow_duration))


# Survey estimate and allocate uncertain using a heuristic ---------------------
des <- svydesign(ids = ~ 1, data = msr) |>
  postStratify(
    strata = ~ watershed + in_for_par , 
    population = pop
  )

svy_tot <- svytable(
  formula = ~ watershed + flow_duration + in_for_par, 
  design = des
) |>
  distributeSlice(2, 2, c(1,3)) |>
  distributeSlice(2, 3, c(2,4)) |>
  round(1)


# Model estimates for flow duration -------------------------------------------
conflictRules("Hmisc", exclude = c("summarize", "src"))
library(rmsb)

g <- rmsb::blrm(Y ~ watershed.in_for_par, data = msr, iprior = 0, conc = 1)
newdata <- msr |> 
  dplyr::distinct(watershed, in_for_par, watershed.in_for_par) |> 
  dplyr::mutate(x = as.character(1:n())) |> 
  as.data.frame()
pred_duration <- predict(g, newdata, type = "fitted.ind")
pred_duration <- pred_duration |>
  left_join(newdata, by = join_by(x == x)) |>
  mutate(y = stringr::str_replace(y, "Y=", "")) |>
  left_join(pop) |>
  mutate(
    est = round(freq * Mean, 1),
    est_lower = round(freq * Lower, 1),
    est_upper = round(freq * Upper, 1)
  ) |>
  rename(flow_duration = y)

# Compare methods --------------------------------------------------------------
prodds_tot <- xtabs(est ~ watershed + flow_duration + in_for_par, pred_duration)
prodds_lower <- xtabs(est_lower ~ watershed + flow_duration + in_for_par, pred_duration)
prodds_upper <- xtabs(est_upper ~ watershed + flow_duration + in_for_par, pred_duration)
pop_tot <- abind(pr_odds = prodds_tot, pr_odds_lower = prodds_lower, pr_odds_upper = prodds_upper, svy = svy_tot, along = 4)

tbl <- pop_tot |>
  prop.table(c(2, 4)) |>
  round(2) |>
  ftable(row.vars = c(3,1))

