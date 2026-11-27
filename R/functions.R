# Rainfall functions -----------------------------------------------------------
#
# nrg <- 9
#
# pl <- read_sf(
#   dsn = "output/01-layers.gpkg",
#   query = r"(SELECT location_code, geom FROM "locations";)"
# )
# rl <- BESdata::read.rain.locations() |>
#   mutate(
#     station_end_date = replace_na(station_end_date, Sys.time())
#   )
#
# cli::cli_progress_step("Get closest rain gauge to each location")
# dst <- st_distance(pl, rl)
# which_rgs <- top_n_cols(dst, ranks = 1:nrg)
# which_rgs <- which_rgs |>
#   mutate(across(starts_with("rank"), \(x) rl$h2_number[x]))
# pl <- cbind(pl, which_rgs[,-1])
#
# # Create a dataframe to hold the indices of the closet n columns for each row of
# # distance matrix. In this case, we want the closest n rain gauges for each PAWMAP
# # site
# top_n_cols <- function(dst, ranks = 1:2) {
#   dst_rnk <- matrixStats::rowRanks(dst, ties.method = "dense")
#   index <- purrr::map(ranks, \(i) which(dst_rnk == i, arr.ind = TRUE))
#   ret <- data.frame(row = 1:nrow(dst_rnk))
#   for(i in 1:length(ranks)) {
#     this <- as.data.frame(index[[i]])
#     names(this)[2] <- sprintf("rank%s", ranks[i])
#     ret <- dplyr::full_join(ret, this, by = "row")
#   }
#   ret
# }
# #mice::md.pattern(r)
# closest_gauges <- function(x, y) {
#   dst <- sf::st_distance(x, y)
#   rnk <- matrixStats::rowRanks(dst, ties.method = "dense")
#   list(distance = dst, rank = rnk)
# }
#
# get_gauges <- function(x) {
#
# }

# 1) Get all rain data in long format
# 2) calculate unique missing data pattern
# 3) calculate idw column weights for each missing data pattern (for one location).
# 4) repeat weights for each location
