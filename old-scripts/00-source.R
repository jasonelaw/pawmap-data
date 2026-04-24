options(readr.show_col_types = FALSE)

end_year <- 2024
cutoff_time <- ISOdatetime(end_year + 1, 7, 1, 0, 0, 0, tz = "America/Los_angeles")
pdx_locale <- readr::locale(tz = "America/Los_Angeles")

source("01a-layers.R")
source("01b-poststratification-totals.R")
source("01c-locations.R")
source("02-field-events.R")
source("03-water-quality.R")
source("04-precipitation-events.R")
source("04-precipitation-prediction.R")
source("05-fish-metrics.R")
source("06-avian-metrics.R")
source("07-macro-metrics.R")
