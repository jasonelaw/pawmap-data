library(tidyverse)
library(BESdata)

here::i_am("03-water-quality.R")

# Water Quality Data -----------------------------------------------------------
cli::cli_progress_step("Fetching water quality data from database")
wq <- read.janus(
  project_name = "PAWMAP",
  #start = as.Date("2024-07-01"),
  end = lubridate::as_date(cutoff_time)
)
wq <- as_tibble(wq)
d <- wq
# Duplicate analysis detection -------------------------------------------------
# Please check every time the code is run and verify that the drop variable
# contains reasonable values.
cli::cli_progress_step("Checking for duplicate results")
wq_dup_results <- wq |> 
  semi_join(
    y = wq |> 
      count(location_code, sample_code, analyte_name) |> 
      filter(n > 1),
    by = join_by(sample_code, location_code, analyte_name)
  ) |> 
  select(
    sample_code, analyte_name, analyte_result_id, qualifiers, qualifier_text, numeric_result
  ) |>
  arrange(sample_code, analyte_name)

# Remove data with issues ------------------------------------------------------
cli::cli_progress_step("Remove data with issues")
remove <- structure(
  list(
    sample_code = c("W15I169-02", "W15I169-01", "W22C264-01", "W19H097-01"), 
    analyte_name = c("Nitrate-nitrogen", "Nitrate-nitrogen", "Zinc", "o-phosphate-Phosphorus")
  ), 
  row.names = c(NA, -4L), 
  class = "data.frame"
)

drop <- wq_dup_results |>
  filter(!str_detect(analyte_result_id, "RE1")) |>
  pull(analyte_result_id)


wq <- wq |> 
  filter(
    !(qualifiers == 'Z0' & Wrk == 'W15I169'),
    !(location_code %in% c('FIELDDUP',"P2192", "P1089")),
    !(analyte_result_id %in% drop)
  ) |>
  anti_join(remove, by = join_by(sample_code, analyte_name)) 

# Transformations ------------------------------------------
cli::cli_progress_step("Apply data transformations")
analyte_map <- c(
  "Nitrate-nitrogen"              = "Nitrate as Nitrogen",
  "Total Kjeldahl nitrogen (TKN)" = "Nitrogen, Total Kjeldahl (TKN)",
  "Total Kjeldahl nitrogen (TKN)" = "Total Kjeldahl Nitrogen",
  "Total phosphorus"              = "Phosphorus",
  "Total organic carbon"          = "Total Organic Carbon",
  "Hardness"                      = "Hardness, total"
  
)
wq <- wq |>
  mutate(
    nd   = case_when(
      nd == "<" ~ -1,
      nd == ">" ~ 1,
      nd == ""  ~ 0
    ),
    analyte_name = forcats::fct_recode(factor(analyte_name), !!!analyte_map),
    sample_end_time = lubridate::force_tz(sample_end_time, "America/Los_angeles")
  ) |>
  select(
    location_code, sample_code, sample_type, sample_end_time,
    analyte_name, result = numeric_result, nd, qualifiers, storm_affected, method_code, analyte_result_id
  )

# Analysis Data ----------------------------------------------------------------
cli::cli_progress_step("Create wide dataset for convenience")
analyte_codes <- c(
  ecoli = "E. coli",
  tss = "Total suspended solids",
  bod = "BOD",
  cu = "Copper",
  pb = "Lead",
  zn = "Zinc",
  cu_diss = "Copper, dissolved",
  pb_diss = "Lead, dissolved",
  zn_diss = "Zinc, dissolved",
  hg = "Mercury",
  hardness = "Hardness",
  no4 = "Nitrite-nitrogen",
  no3 = "Nitrate-nitrogen",
  nh4 = "Ammonia-nitrogen",
  n   = "Total nitrogen",
  tkn = "Total Kjeldahl nitrogen (TKN)",
  po4 = "o-phosphate-Phosphorus",
  p = "Total phosphorus",
  ca = "Calcium",
  cl = "Chloride",
  mg = "Magnesium",
  k = "Potassium",
  toc = "Total organic carbon",
  doc = "Dissolved organic carbon",
  turb = "Turbidity",
  chl_a = "Chlorophyll a",
  nh4 = "Ammonia-nitrogen",
  alk = "Alkalinity",
  hardness = "Hardness",
  cond = "Conductivity",
  temp = "Temperature",
  ph = "pH",
  diss_oxygen = "Dissolved oxygen",
  na = "Sodium",
  so4 = "Sulfate",
  al = "Aluminum",
  fe = "Iron"
)

wwq <- wq |>
  mutate(
    analyte_code = fct_recode(factor(analyte_name), !!!analyte_codes)
  ) |>
  #select(-qualifiers, -analyte_name) |>
  pivot_wider(
    id_cols = c(location_code, sample_code, sample_type, sample_end_time, storm_affected),
    names_from = analyte_code,
    values_from = c(result, nd),
    names_repair = "universal"
  )

cli::cli_progress_step("Write data to files")
readr::write_csv(wq, file = here::here("output/03-water-quality.csv.gz"), )
readr::write_csv(wwq, file = here::here("output/03-water-quality-wide.csv.gz"))
cli::cli_progress_done()
