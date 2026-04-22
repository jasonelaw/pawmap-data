# Read predator metrics and output ---------------------------------------------

cli::cli_progress_step("Reading and transforming predator metrics")
predator_path <- fs::path(r"(R:\pawmap\predator_metric_calculation\PredatorResults)")
files <- fs::dir_ls(predator_path, glob = "*.csv")

macro_csv <- readr::read_csv(files, id = "file") |>
  rename(location_code = "...1") |>
  mutate(
    year = str_extract(fs::path_file(file), "^[0-9]{4}"),
    location_code = str_replace(location_code, "^([0-9]{4})$", "P\\1"),
    sample_type = "Composite"
  )

files <- fs::dir_ls(predator_path, glob = "*.txt")
macro_tsv <-readr::read_tsv(
  files, 
  id = "file",
  skip = 2, 
  col_names = c(
    "location_code", "drop_Onull", "drop_Enull", "drop_OEnull", "drop_BCnull", "O", "E", "OE", "BC"
  )
) |>
  select(-starts_with("drop")) |>
  filter(str_detect(location_code, "^[0-9]{1,4}")) |>
  mutate(
    location_code = str_replace(location_code, "\\*", ""),
    location_code = str_c("P", str_pad(location_code, 4, pad = "0")),
    sample_type = ifelse(str_detect(location_code, "-DUP$"), "Field Duplicate", "Composite"),
    year = str_extract(fs::path_file(file), "^[0-9]{4}")
  )

cli::cli_progress_step("Writing predator metrics")

macro <- bind_rows(macro_tsv, macro_csv)
readr::write_csv(macro, file = "output/07-macro-predator.csv")

cli::cli_progress_done()
  

