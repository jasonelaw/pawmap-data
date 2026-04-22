### Calculate fish IBI ###
# nrsa::calculateFishIBI doesn't account for zeros; need to generate those scores
#  and add to results.  

library(BESdata)
library(nrsa)
library(pmtools)
library(lubridate)
library(dplyr)

#### QUERY & FORMAT DATA ####
### Read & format fish data
all_fish <- read.fish(start = as.Date('2010-01-01')) %>% 
  filter(grepl('^P[0-9]{4}', site_identifier) & 
           ## need to revisit this
           fished != "Fished 1-4 Subreaches") %>% 
  
  # some of this is correcting old db and could probably be dropped
  mutate(common_name = tolower(common_name), 
         anomaly = (trimws(anomaly) == 'Yes' ), 
         sampleDate = as.Date(collection_start_date),
         fish_length_cm = fish_length_mm/10, 
         common_name = recode(common_name, 
                              `rainbow/steelhead trout` = "rainbow/steelhead", 
                              .default = common_name), 
         siteDate = 
           paste0(site_identifier, '_', 
                  format(as.Date(collection_start_date), format = "%y_%m_%d")))

# Summarize total fish surveys and transects
queryFishEvents <- function(){
  con <- BESdata:::dbConnect("WATERSHED")
  FishEvents <- DBI::dbGetQuery(con, "select * from V_RPT_FISH_EVENT;")
  FishEvents$sampleDate <- as.Date(FishEvents$collection_end)
  BESdata:::dbDisconnect(con)
  FishEvents
}

# tally transects per date
numTrans <- queryFishEvents() %>%
  group_by(site_identifier, collection_end, fished_name,
           fished_none_collected_name, comments) %>%
  summarise(num_trans = sum(c_across(subreach_ab_fished:subreach_jk_fished), na.rm=T))


# Add number of transects completed for each survey
# Filter to 5 or more transects sampled
site_dates <- all_fish %>% distinct(siteDate, collection_end_date)
# transectInfo <- sumFishSurvTrans()
numTransects <- numTrans %>%   # ungroup(transectInfo$numTrans) %>% 
  select(site_identifier, collection_end_date = collection_end, num_trans) %>% 
  mutate(siteDate = paste0(site_identifier, '_', 
                           format(as.Date(collection_end_date), format = "%y_%m_%d")))

# dict to join back fields after IBI function
date_dict <- all_fish %>% distinct(siteDate, site_identifier, sampleDate)


# add stream order
strm_order <- read.csv('//oberon/BESINFO/EMAP/GIS/02_Working_Data/PMstation_StreamOrder/PMstation_StreamOrder_100K.csv')
all_fish$stream_order <- strm_order$stream_order[match(all_fish$site_identifier, strm_order$site_identifier)]

# ensure all sites have stream order
no_order <- filter(all_fish, is.na(stream_order)) %>% pull(site_identifier)
if (length(no_order) > 0){
  warning('The following sites do not have stream order:', toString(no_order))
}
#####

#### ID Surveys Where Only Non-Fish Captured ####
# id surveys where only non-fish (crayfish, amphibs) captured; score as zeros
all_fish <- all_fish %>% 
  mutate(in_traits = common_name %in% nrsa:::traits$common_name)

onlyNonFish <- all_fish %>% 
  filter(!is.na(common_name)) %>% 
  group_by(siteDate, site_identifier, sampleDate) %>% 
  summarise(fish_found = sum(in_traits)) %>% 
  filter(fish_found == 0)

if (nrow(onlyNonFish) > 0){
  warning("The following ", nrow(onlyNonFish),
          " surveys only found non-fish and are being counted as zero IBIs: ", 
          toString(onlyNonFish$siteDate), 
          "\n\nsee onlyNonFish table for full list")
}

# store onlyNonFish and score as 0
NonFishZeros <- all_fish %>% 
  filter(siteDate %in% onlyNonFish$siteDate) %>% 
  distinct(siteDate) %>% 
  mutate(fish.ibi=0)

#####

#### Calculate IBI; add zero scores ####
# calculate IBI
IBIs_wFish <- 
  with(all_fish %>% filter(!is.na(common_name)), 
       calculateFishIBI(siteDate, stream_order, common_name, fish_length_mm/10, 
                        anomaly, return.subindices = T)) %>% 
  rename(siteDate=site)

# add zeros for surveys where no fish found
IBI_zeroes <- all_fish %>% 
  filter(is.na(common_name) & !grepl('not fished', fished, ignore.case = TRUE)) %>% 
  mutate(fish.ibi=0) %>% select(names(.)[names(.) %in% names(IBIs_wFish)])

# merge captures w/ no captures
all_IBIs <- bind_rows(IBIs_wFish, IBI_zeroes, NonFishZeros) %>% 
  left_join(numTransects) %>% 
  mutate(location_code = substr(siteDate, 1,5),
         month  = month(collection_end_date), 
         year   = year(collection_end_date), 
         season = ifelse(month %in% c(1,2,3), 'Winter', 
                         ifelse(month %in% c(4,5,6), 'Spring', 
                                ifelse(month %in% c(7,8,9), 'Summer', 'Fall')))) %>% 
  select(-siteDate) %>% 
  relocate(location_code, year, .before = 1)

write.csv(all_IBIs, "output/05-fish-IBIs.csv", row.names = F)
#####

