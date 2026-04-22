###  Calculate the Bird Integrity Index

library(dplyr)
library(RODBC)
library(lubridate)

# query Watershed db for PAWMAP bird counts and traits
# database connection
conn <- odbcDriverConnect('driver={SQL Server};server=BESRPT1;
                          database=WATERSHED;trusted_connection=true')

# query bird counts for PAWMAP sites only; create Station-Year field
bird_counts <- sqlQuery(conn, "SELECT *  FROM [WATERSHED].[dbo].[V_RPT_AVIAN_POINT_COUNT_SPECIES_DATA]") %>% 
  filter(grepl('^P[0-9]{4}', site_identifier)) %>% 
  mutate(StationCode = factor(paste0(site_identifier, '-', year(survey_start))))

# query traits
bird_Traits <- sqlQuery(conn, "SELECT *  FROM [WATERSHED].[dbo].[V_RPT_AVIAN_SPECIES]")

odbcClose(conn)

## functions needed for indices
sum_na.rm <- function(x) sum(x, na.rm = T)

## functions for reverse scores - high scores for these metrics are undesirable
#    scores only change over narrow range of metric
pct_TolSppFun   <- approxfun(list(0.4,  0.2),  c(0, 10), rule = 2, na.rm = TRUE)
pct_OmGrnSppFun <- approxfun(list(0.55, 0.35),  c(0, 10), rule = 2, na.rm = TRUE)
pct_GrGlnSppFun <- approxfun(list(0.6,  0.35), c(0, 10), rule = 2, na.rm = TRUE)

##### FILTER TO DATA APPROPRIATE FOR BII #####
# Variable indicating max detection distance (meters) to use 
distance_limit = 50

## BIIs are only calculated for site-years w/ 3 observations
#  Identify site-years w/ <3 surveys
dropSurvs <- bird_counts %>% 
  distinct(StationCode, survDate = as.Date(survey_start)) %>% 
  group_by(StationCode) %>% summarize(num=n()) %>% 
  filter(num < 3) %>% pull(StationCode)

## Drop <3 survey site-years; drop detects outside distance_limit radius.
# Save as object that documents raw data used in BII

bii_raw <- bird_counts %>% 
  filter(
    # Criteria for all surveys
    !StationCode %in% dropSurvs & 
      !avian_detection_type_name %in% c('Flush', 'Additional Detection') & 
      is_juvenile_name == "No" & 

      # old surveys
      ((avian_detection_type_name == "Typical" & 
          historical_fixed_distance_radius == '0-50') | 
         (avian_detection_type_name == 'Flyover' & 
            historical_fixed_distance_radius %in% c('Assoc', '0-50')) | 
         
         # current surveys
         (avian_detection_type_name %in% c('Typical', 'Flyover') & 
            distance_meter <= distance_limit))) 
###

### SUM COUNTS BY YEAR AND SELECT FIELDS ####
# sum # of each spp, add traits and filter fields; 
#    drop birds where bii_include_in_bll != 1; 
bii_counts <- bii_raw %>% group_by(StationCode, common_name) %>% 
  summarise(count = sum_na.rm(number_observed)) %>% 
  left_join(bird_Traits %>% 
              select(common_name, non_native_species, 
                     presence_migratory_neotropical,
                     starts_with('bii_')), by = 'common_name') %>% 
  filter(bii_include_in_bll == 1)

#########################
#### CALCULATE INDEX  ####

# Calculate straight metrics before normalizing to maximum for each metric
bii_metrics <- bii_counts %>% group_by(StationCode) %>% 
  summarise(num_Native_Spp = sum_na.rm(non_native_species == 0),
            num_Neotrop_Spp = sum_na.rm(presence_migratory_neotropical), 
            pct_Warbler_Spp = round(sum_na.rm(bii_warbler)/sum(!is.na(bii_warbler)), 3), 
            pct_Insectivore_Spp = sum_na.rm(bii_diet_code == 'IN')/
              sum(!is.na(bii_diet_code)),
            num_WoodlandGN_Ind = sum_na.rm(count * (bii_nest_code == 'WGR')), 
            num_NatCavNest_Spp = sum_na.rm(bii_nest_code == 'NCAV' & 
                                             non_native_species == 0), 
            num_NestSensitive_Ind = sum_na.rm(count * (bii_nest_code %in% 
                                                         c('WGR', 'NCAV'))), 
            num_Intolerant_Ind = sum_na.rm(count * (bii_tolerance_code == 'I')),
            num_FoliageGlean_Spp = sum_na.rm(bii_foraging_code == 'FG'), 
            pct_BarkGlean_Spp = sum_na.rm(bii_foraging_code %in% c('BG')/
                                            sum(!is.na(bii_foraging_code))),
            pct_TolerSpp_raw = sum_na.rm(bii_tolerance_code == 'T')/
              sum(!is.na(bii_tolerance_code)),
            pct_Tolerant_Spp = pct_TolSppFun(pct_TolerSpp_raw),
            pct_OG_raw = sum_na.rm(bii_diet_code %in% c('OM', 'GR'))/
              sum(!is.na(bii_diet_code)),
            pct_OmniGran_Spp = pct_OmGrnSppFun(pct_OG_raw), 
            pct_GG_raw = sum_na.rm(bii_foraging_code == 'GG')/
              sum(!is.na(bii_foraging_code)), 
            pct_GroundGlean_Spp = pct_GrGlnSppFun(pct_GG_raw)) %>% 
  # rounding for display
  mutate(across(starts_with('pct_'), ~ round(.x, 4)),
         across(starts_with('pct_') & ends_with('Spp'), ~ round(.x, 2)))

# Function to scale to max: make highest score = 10
rescale10 <- function(x) {
  maxScore <- max(x, na.rm = TRUE)
  round((x/maxScore)*10, 2)
}

# Scale scores so max = 10; sum rows for total score
# multiply sum of 13 metrics by 10/13 to normalize to 100
bii_scores <- bii_metrics %>% select(!ends_with('_raw')) %>%
  mutate(across(num_Native_Spp:pct_GroundGlean_Spp, rescale10)) %>% rowwise() %>% 
  mutate(total_bii_score = round((sum(c_across(where(is.numeric)))/13)*10, 1), 
         location_code = substr(StationCode, 1, 5), 
         year = substr(StationCode, 7, 10)) %>% 
  select(-StationCode) %>% 
  relocate(location_code, year, .before = 1)

write.csv(bii_scores, 'output/06-avian-bii-scores.csv', row.names = F)
