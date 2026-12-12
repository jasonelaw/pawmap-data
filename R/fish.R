# Query PAWMAP Fish counts

library(BESdata)
library(dplyr)
library(dbplyr)

get_fish_data <- function(events, return_metric = c('counts', 'lengths')) {
  return_metric <- match.arg(return_metric)

  events <- map(split(events, events$event_type), \(x) {
    unnest(x, event_attributes)
  })
  events <- events[["Fish"]]
  # query data on number of surveys & transects
  # con <- BESdata:::watershed()
  #
  # event_tbl <- dplyr::tbl(con, 'V_RPT_FISH_EVENT') %>%
  #   select(
  #     site_id,
  #     collection_start_date = collection_start,
  #     matches("^subreach_[a-n]{2}_fished$")
  #   )

  # sites_tbl <- tbl(con, 'site') %>%
  #   select(site_id, site_identifier) %>%
  #   # limit to PAWMAP & PM-Willamette surveys
  #   filter(site_identifier %LIKE% 'P____' | site_identifier %LIKE% 'WILL-__')
  #
  # site_events_tbl <- left_join(sites_tbl, event_tbl, by = 'site_id') %>%
  #   collect()

  #BESdata:::dbDisconnect(con)

  ### Tally fish counts ###
  # Tally number of fish transects on each date
  # ntrans <- events |>
  #   mutate(
  #     fished = fished_name
  #   ) |>
  #   summarise(
  #     num_trans = rowSums(
  #       across(matches("^subreach_[a-n]{2}_fished$")),
  #       na.rm = TRUE
  #     ),
  #     .by = c(
  #       location_code,
  #       event_start,
  #       fished_name,
  #       fished_none_collected_name,
  #       number_of_subreaches_sampled
  #     )
  #   )
  # trans_dont_match <- ntrans |>
  #   filter(number_of_subreaches_sampled != num_trans) |>
  #   nrow()
  # if (trans_dont_match > 0) {
  #   warning(
  #     "There are mismatches between `number_of_subreaches_sampled` and a count of the `subreach_xx_fished` fields"
  #   )
  # }
  # Non-fish to exclude from counts
  # nonFish <- c(
  #   "Coastal Giant Salamander",
  #   "American Bullfrog",
  #   "Signal Crayfish",
  #   "Northwestern Salamander",
  #   "crayfish",
  #   "Pacific Treefrog",
  #   "Rough-skinned Newt"
  # )

  # Table of fish lengths
  fish_lengths <- read.fish(start = as.Date('2010-01-01'))
  fish_lengths <- fish_lengths |>
    as_tibble() |>
    rename(
      location_code = site_identifier,
      start_time = collection_start_date,
      end_time = collection_end_date,
      fish_length = fish_length_mm
    ) |>
    select(
      location_code,
      start_time,
      end_time,
      taxon_name,
      common_name,
      fish_length,
      clipped,
      mortality,
      anomaly
    ) %>%
    semi_join(events, by = "location_code") |>
    mutate(
      across(clipped:anomaly, \(x) x == "Yes"),
      fish_length = units::set_units(fish_length, "mm", mode = "character"),
      event_identifier = create_event_id("Fish", location_code, start_time)
    )
  # # Remove non-fish and limit to PAWMAP or PM-Willamette
  # filter(
  #   #!common_name %in% nonFish &
  #   grepl('^P\\d{4}|^WILL-\\d{2}', site_identifier)
  # ) %>%
  #   full_join(numTrans_tbl)

  if (return_metric == 'lengths') {
    return(fish_lengths)
  } else {
    # Table of fish counts
    fish_counts <- fish_lengths %>%
      count(
        site_identifier,
        collection_start_date,
        common_name,
        num_trans,
        name = "count"
      ) %>%
      #to correct for no fish collected = 1
      mutate(count = ifelse(is.na(common_name), 0, count))

    fish_counts
  }
}

# Made using:
# constructive::construct(fish_traits,constructive::opts_tbl_df("tribble"))

# If you need to extensively edit, write out the current version to csv and
# recreate the tribble using the call above.
get_fish_traits <- function(x) {
  tibble::tribble(
    ~family           , ~species_name                 , ~common_name               , ~origin , ~habitat , ~hider        , ~tolerance    , ~foraging     , ~reproduction , ~notes                                                                      ,
    "Acipenseridae"   , "Acipenser transmontanus"     , "white sturgeon"           , "N"     , "B"      , NA_character_ , NA_character_ , NA_character_ , NA_character_ , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Catostomidae"    , "Catostomus columbianus"      , "bridgelip sucker"         , "N"     , "B"      , NA_character_ , NA_character_ , "O"           , NA_character_ , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Catostomidae"    , "Catostomus macrocheilus"     , "largescale sucker"        , "N"     , "B"      , NA_character_ , "I"           , "O"           , "L"           , NA_character_                                                               ,
    "Catostomidae"    , "Catostomus platyrhynchus"    , "mountain sucker"          , "N"     , "B"      , NA_character_ , "S"           , "S/S"         , "L"           , NA_character_                                                               ,
    "Catostomidae"    , "Catostomus spp."             , "unidentified sucker"      , "N"     , "B"      , NA_character_ , NA_character_ , NA_character_ , "L"           , NA_character_                                                               ,
    "Centrarchidae"   , "Centrarchidae"               , "unidentified centrarchid" , "A"     , "W"      , NA_character_ , NA_character_ , NA_character_ , NA_character_ , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Centrarchidae"   , "Lepomis auritus"             , "redbreast sunfish"        , "A"     , "W"      , NA_character_ , "T"           , "I"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis cyanellus"           , "green sunfish"            , "A"     , "W"      , NA_character_ , "T"           , "T"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis gibbosus"            , "pumpkinseed"              , "A"     , "W"      , NA_character_ , "I"           , "I"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis gulosus"             , "warmouth"                 , "A"     , "W"      , NA_character_ , "T"           , "T"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis macrochirus"         , "bluegill"                 , "A"     , "W"      , NA_character_ , "T"           , "I"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis microlophus"         , "redear sunfish"           , "A"     , "W"      , NA_character_ , "T"           , "I"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Lepomis spp."                , "sunfish"                  , "A"     , "W"      , NA_character_ , NA_character_ , NA_character_ , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Micropterus dolomieu"        , "smallmouth bass"          , "A"     , "W"      , NA_character_ , "I"           , "T"           , "LN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Micropterus salmoides"       , "largemouth bass"          , "A"     , "W"      , NA_character_ , "T"           , "T"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Micropterus spp."            , "black basses"             , "A"     , "W"      , NA_character_ , NA_character_ , "T"           , NA_character_ , NA_character_                                                               ,
    "Centrarchidae"   , "Micropterus spp."            , "bass spp."                , "A"     , "W"      , NA_character_ , NA_character_ , "T"           , NA_character_ , NA_character_                                                               ,
    "Centrarchidae"   , "Pomoxis annularis"           , "white crappie"            , "A"     , "W"      , NA_character_ , "T"           , "T"           , "VN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Pomoxis nigromaculatus"      , "black crappie"            , "A"     , "W"      , NA_character_ , "T"           , "T"           , "PN"          , NA_character_                                                               ,
    "Centrarchidae"   , "Pomoxis spp."                , "crappie"                  , "A"     , "W"      , NA_character_ , "T"           , "T"           , NA_character_ , NA_character_                                                               ,
    "Clupeidae"       , "Alosa sapidissima"           , "american shad"            , "A"     , "W"      , NA_character_ , "I"           , "I"           , NA_character_ , NA_character_                                                               ,
    "Cobitidae"       , "Misgurnus anguillicaudatus"  , "oriental weatherfish"     , "A"     , "B"      , NA_character_ , "T"           , "O"           , "V"           , NA_character_                                                               ,
    "Cottidae"        , "Cottus asper"                , "prickly sculpin"          , "N"     , "B"      , NA_character_ , "I"           , "I"           , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus beldingi"             , "paiute sculpin"           , "N"     , "B"      , "H"           , "S"           , "I"           , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus gulosus"              , "riffle sculpin"           , "N"     , "B"      , "H"           , "I"           , "I"           , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus perplexus"            , "reticulate sculpin"       , "N"     , "B"      , "H"           , "I"           , "I"           , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus rhotheus"             , "torrent sculpin"          , "N"     , "B"      , "H"           , "S"           , "T"           , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus spp."                 , "unidentified sculpin"     , "N"     , "B"      , NA_character_ , NA_character_ , NA_character_ , "CN"          , NA_character_                                                               ,
    "Cottidae"        , "Cottus spp."                 , "freshwater sculpins"      , "N"     , "B"      , NA_character_ , NA_character_ , NA_character_ , "CN"          , NA_character_                                                               ,
    "Cyprinidae"      , "Acrocheilus alutaceus"       , "chiselmouth"              , "N"     , "B"      , NA_character_ , "I"           , "S/S"         , "L"           , NA_character_                                                               ,
    "Cyprinidae"      , "Carassius auratus"           , "goldfish"                 , "A"     , "B"      , NA_character_ , "T"           , "O"           , "V"           , NA_character_                                                               ,
    "Cyprinidae"      , "Ctenopharyngodon idella"     , "grass carp"               , "A"     , "B"      , NA_character_ , "T"           , "H"           , "V"           , NA_character_                                                               ,
    "Cyprinidae"      , "Cyprinus carpio"             , "common carp"              , "A"     , "B"      , NA_character_ , "T"           , "O"           , "V"           , NA_character_                                                               ,
    "Cyprinidae"      , "Mylocheilus caurinus"        , "peamouth"                 , "N"     , "W"      , NA_character_ , "I"           , "I"           , "L"           , NA_character_                                                               ,
    "Cyprinidae"      , "Notemigonus crysoleucas"     , "golden shiner"            , "A"     , "W"      , NA_character_ , "I"           , "O"           , NA_character_ , NA_character_                                                               ,
    "Cyprinidae"      , "Oregonichthys crameri"       , "oregon chub"              , "N"     , "W"      , "H"           , "S"           , "I"           , "V"           , NA_character_                                                               ,
    "Cyprinidae"      , "Pimephales promelas"         , "fathead minnow"           , "A"     , "B"      , NA_character_ , "T"           , "O"           , "P/CN"        , NA_character_                                                               ,
    "Cyprinidae"      , "Ptychocheilus oregonensis"   , "northern pikeminnow"      , "N"     , "W"      , NA_character_ , "I"           , "T"           , "L"           , NA_character_                                                               ,
    "Cyprinidae"      , "Rhinichthys cataractae"      , "longnose dace"            , "N"     , "B"      , "H"           , "I"           , "I"           , "L"           , NA_character_                                                               ,
    "Cyprinidae"      , "Rhinichthys falcatus"        , "leopard dace"             , "N"     , "B"      , "H"           , "I"           , "I"           , "L"           , NA_character_                                                               ,
    "Cyprinidae"      , "Rhinichthys osculus"         , "speckled dace"            , "N"     , "B"      , "H"           , "I"           , "I"           , "LN"          , NA_character_                                                               ,
    "Cyprinidae"      , "Rhinichthys spp."            , "riffle daces"             , "N"     , "B"      , "H"           , "I"           , "I"           , NA_character_ , NA_character_                                                               ,
    "Cyprinidae"      , "Richardsonius balteatus"     , "redside shiner"           , "N"     , "W"      , NA_character_ , "I"           , "I"           , "LV"          , NA_character_                                                               ,
    "Fundulidae"      , "Fundulus diaphanus"          , "banded killifish"         , "A"     , "W"      , NA_character_ , "T"           , "O"           , "V"           , NA_character_                                                               ,
    "Gasterosteidae"  , "Gasterosteus aculeatus"      , "threespine stickleback"   , "N"     , "W"      , "H"           , "I"           , "I"           , "VN"          , NA_character_                                                               ,
    "Gobiidae"        , "Rhinogobius brunneus"        , "amur goby"                , "A"     , "B"      , NA_character_ , NA_character_ , NA_character_ , NA_character_ , "Most habit ratings unfilled, but appears to be lithophil nester"           ,
    "Ictaluridae"     , "Ameiurus melas"              , "black bullhead"           , "A"     , "B"      , "H"           , "T"           , "O"           , "P/CN"        , NA_character_                                                               ,
    "Ictaluridae"     , "Ameiurus natalis"            , "yellow bullhead"          , "A"     , "B"      , "H"           , "T"           , "O"           , "P/CN"        , NA_character_                                                               ,
    "Ictaluridae"     , "Ameiurus nebulosus"          , "brown bullhead"           , "A"     , "B"      , "H"           , "T"           , "O"           , "P/CN"        , NA_character_                                                               ,
    "Percidae"        , "Perca flavescens"            , "yellow perch"             , "A"     , "W"      , NA_character_ , "I"           , "T"           , "V"           , NA_character_                                                               ,
    "Percidae"        , "Sander vitreus"              , "walleye"                  , "A"     , "W"      , NA_character_ , NA_character_ , NA_character_ , NA_character_ , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Percopsidae"     , "Percopsis transmontana"      , "sand roller"              , "N"     , "B"      , "H"           , "I"           , "I"           , "L"           , NA_character_                                                               ,
    "Petromyzontidae" , "Entosphenus tridentatus"     , "pacific lamprey"          , "N"     , "B"      , "H"           , "S"           , "F/S"         , "NLN"         , NA_character_                                                               ,
    "Petromyzontidae" , "Lampetra richardsoni"        , "western brook lamprey"    , "N"     , "B"      , "H"           , "S"           , "F/S"         , "NLN"         , NA_character_                                                               ,
    "Petromyzontidae" , "Petromyzontidae"             , "lamprey ammocoete"        , "N"     , "B"      , "H"           , "S"           , "F/S"         , "NLN"         , NA_character_                                                               ,
    "Petromyzontidae" , "Petromyzontidae"             , "unidentified lamprey"     , "N"     , "B"      , "H"           , "S"           , "F/S"         , "NLN"         , NA_character_                                                               ,
    "Pleuronectidae"  , "Platichthys stellatus"       , "starry flounder"          , "N"     , "B"      , NA_character_ , NA_character_ , "I"           , NA_character_ , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Petromyzontidae" , "Petromyzontidae"             , "lampreys"                 , "N"     , "B"      , "H"           , "S"           , "F/S"         , "NLN"         , NA_character_                                                               ,
    "Poeciliidae"     , "Gambusia affinis"            , "western mosquitofish"     , "A"     , "W"      , "H"           , "T"           , "O"           , "LB"          , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus clarkii"        , "cutthroat trout"          , "N"     , "W"      , "H"           , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus kisutch"        , "coho salmon"              , "N"     , "W"      , NA_character_ , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus mykiss"         , "rainbow/steelhead trout"  , "N"     , "W"      , "H"           , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus nerka"          , "sockeye salmon"           , "N"     , "W"      , NA_character_ , "S"           , "T"           , "NLN"         , "added for Willamette, but shouldn't be used in IBI.  Check habit ratings." ,
    "Salmonidae"      , "Oncorhynchus spp."           , "unidentified salmonid"    , "N"     , "W"      , NA_character_ , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus tshawytscha"    , "chinook salmon"           , "N"     , "W"      , NA_character_ , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Prosopium williamsoni"       , "mountain whitefish"       , "N"     , "B"      , NA_character_ , "S"           , "I"           , "NLN"         , NA_character_                                                               ,
    "Salmonidae"      , "Oncorhynchus clarkii-mykiss" , "cutbow trout"             , "N"     , "W"      , "H"           , "S"           , "T"           , "NLN"         , NA_character_                                                               ,
  )
}
