### CAPSULE PILOT - 06_EMA_location_geocoding.R ###
# Prepares EMA self-reported location labels and geocodes participant
# addresses (home/school/work) via OpenStreetMap Nominatim.
#
# Depends on 00_setup.R (lk_analysis) and 01_clean.R (MP_Daily, MP_Evening,
# AV_daily, AV_evening, personal_data) and 02_participant.R (completers).
#
# GEOCODING CACHE: Nominatim has rate limits and this step is not meant to
# be re-run on every session. Addresses already present in the saved
# geocoded_addresses.rds are reused; only genuinely new addresses (new
# participants, or addresses that previously failed) are sent to the
# geocoder. Delete cleaned_data/geocoded_addresses.rds if you need to force
# a full re-geocode.

##### 0. PACKAGES #####

lapply(c("tidyverse", "tidygeocoder"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD DATA #####

setwd()

lk_analysis   <- readRDS("cleaned_data/lk_analysis.rds")
personal_data <- readRDS("cleaned_data/personal_data.rds")

MP_Daily   <- readRDS("cleaned_data/MP_Daily.rds")
MP_Evening <- readRDS("cleaned_data/MP_Evening.rds")
AV_daily   <- readRDS("cleaned_data/AV_daily.rds")
AV_evening <- readRDS("cleaned_data/AV_evening.rds")

##### 2. LOCATION LABEL MAPPINGS #####

mp_location_labels <- c(
  "1"  = "home",
  "2"  = "partner_family_friend",
  "3"  = "work",
  "4"  = "school_university",
  "5"  = "restaurant_cafe_bar",
  "6"  = "travelling",
  "7"  = "outdoors_nature",
  "8"  = "public_indoor",
  "9"  = "public_outdoor",
  "10" = "healthcare",
  "11" = "other"
)

av_location_map <- c(
  "At Home"                                             = "home",
  "Thuis"                                               = "home",
  "At school/university"                                = "school_university",
  "Op school/universiteit"                              = "school_university",
  "At work (including remote work)"                     = "work",
  "Op het werk (inclusief thuiswerken)"                 = "work",
  "At a partner's, family member's or friend's place"   = "partner_family_friend",
  "Bij een partner, familielid of vriend"               = "partner_family_friend",
  "Travelling (e.g., in a car, bus, train, plane)"      = "travelling",
  "Onderweg (bijv. in een auto, bus, trein, vliegtuig)" = "travelling",
  "At a restaurant, café, or bar"                       = "restaurant_cafe_bar",
  "In een restaurant, café of bar"                      = "restaurant_cafe_bar",
  "In a public indoor space (e.g., mall, library, gym)" = "public_indoor",
  "In a public outdoor space (e.g., street, plaza)"     = "public_outdoor",
  "Outdoors in nature (e.g., park, forest, beach)"      = "outdoors_nature",
  "Anders, namelijk..."                                 = "other",
  "Other, namely..."                                    = "other"
)

##### 3. COMBINE EMA + APPLY LABELS #####
# Labels applied inline — source dataframes (MP_Daily etc.) are not modified.
EMA_locations <- bind_rows(
  bind_rows(MP_Daily, MP_Evening) |>
    mutate(location_SR_label = mp_location_labels[as.character(current_location_SR)]) |>
    filter(!is.na(location_SR_label)) |>
    select(ParticipantID,
           response_time  = response_time_utc,
           scheduled_time = session_scheduled_time,
           location_SR_label) |>
    mutate(app = "m-Path"),
  
  bind_rows(AV_daily, AV_evening) |>
    mutate(location_SR_label = av_location_map[current_location_SR]) |>
    filter(!is.na(location_SR_label)) |>
    select(ParticipantID,
           response_time  = response_time_utc,
           scheduled_time = session_scheduled_time,
           location_SR_label) |>
    mutate(app = "Avicenna")
) |>
  filter(ParticipantID %in% lk_analysis$ParticipantID)

# Verify silent drops: should be 0
bind_rows(AV_daily, AV_evening) |>
  filter(!is.na(current_location_SR), is.na(av_location_map[current_location_SR])) |>
  count(current_location_SR)
bind_rows(MP_Daily, MP_Evening) |>
  filter(!is.na(current_location_SR), is.na(mp_location_labels[as.character(current_location_SR)])) |>
  count(current_location_SR)

# Verify EMA_locations — should be 1 row per unique beep
EMA_locations |>
  group_by(app) |>
  summarise(
    n_rows         = n(),
    n_unique_beeps = n_distinct(ParticipantID, response_time)
  )

##### 4. ADDRESS CHECK #####

address_check <- personal_data |>
  select(ParticipantID,
         home_address   = Q3.5_1_TEXT,
         school_address = Q3.6_1_TEXT,
         work_address   = Q3.7_1_TEXT) |>
  filter(ParticipantID %in% lk_analysis$ParticipantID) |>
  left_join(lk_analysis |> select(ParticipantID, app), by = "ParticipantID") |>
  mutate(
    has_home   = !is.na(home_address),
    has_school = !is.na(school_address),
    has_work   = !is.na(work_address)
  )

address_summary <- address_check |>
  group_by(app) |>
  summarise(
    n          = n(),
    pct_home   = mean(has_home)   * 100,
    pct_school = mean(has_school) * 100,
    pct_work   = mean(has_work)   * 100
  )

address_summary

##### 5. GEOCODE ADDRESSES (CACHED) #####
# Uses OpenStreetMap (Nominatim). Only addresses not already present in the
# cached geocoded_addresses.rds are sent to the geocoder — protects against
# hitting rate limits on every re-run of this script.

addresses_to_geocode <- address_check |>
  select(ParticipantID, app, home_address, school_address, work_address) |>
  pivot_longer(
    cols      = c(home_address, school_address, work_address),
    names_to  = "address_type",
    values_to = "address"
  ) |>
  filter(!is.na(address)) |>
  mutate(address_type = str_remove(address_type, "_address"))

cache_path <- "cleaned_data/geocoded_addresses_cache.rds"

if (file.exists(cache_path)) {
  geocode_cache <- readRDS(cache_path)
} else {
  geocode_cache <- tibble(
    ParticipantID = character(), address_type = character(), address = character(),
    lat_geocoded = double(), lon_geocoded = double()
  )
}

# Addresses already successfully cached (non-NA coordinates) don't need re-geocoding.
already_cached <- geocode_cache |>
  filter(!is.na(lat_geocoded), !is.na(lon_geocoded)) |>
  select(ParticipantID, address_type, address)

to_geocode_now <- addresses_to_geocode |>
  anti_join(already_cached, by = c("ParticipantID", "address_type", "address"))

if (nrow(to_geocode_now) > 0) {
  
  newly_geocoded <- to_geocode_now |>
    tidygeocoder::geocode(address = address, method = "osm", lat = "lat_geocoded", long = "lon_geocoded")
  
  geocoded_addresses <- geocode_cache |>
    anti_join(newly_geocoded, by = c("ParticipantID", "address_type")) |>
    bind_rows(newly_geocoded)
  
} else {
  
  message("All addresses already cached — skipping geocode() call entirely.")
  geocoded_addresses <- geocode_cache |>
    semi_join(addresses_to_geocode, by = c("ParticipantID", "address_type", "address"))
  
}

# Persist the cache immediately so a later failed run doesn't lose progress.
saveRDS(geocoded_addresses, cache_path)

# Check failed geocodes — these need manual correction below
geocoded_addresses |>
  filter(is.na(lat_geocoded)) |>
  select(ParticipantID, address_type, address)

##### 6. MANUAL CORRECTIONS #####
# Addresses that failed OSM geocoding or returned wrong coordinates.
# Coordinates verified manually via Google Maps.

manual_corrections <- tribble() #Removed for Anonymising.

geocoded_final <- geocoded_addresses |>
  anti_join(
    manual_corrections |> select(ParticipantID, address_type),
    by = c("ParticipantID", "address_type")
  ) |>
  bind_rows(
    manual_corrections |>
      left_join(
        addresses_to_geocode |> select(ParticipantID, address_type, address),
        by = c("ParticipantID", "address_type")
      )
  ) |>
  select(-any_of("app")) |>
  filter(ParticipantID %in% lk_analysis$ParticipantID) |>
  left_join(lk_analysis |> select(ParticipantID, app), by = "ParticipantID") |>
  arrange(ParticipantID, address_type)

##### SAVE #####

saveRDS(EMA_locations,     "cleaned_data/EMA_locations_prepped.rds")
saveRDS(address_summary,   "cleaned_data/address_summary.rds")
saveRDS(geocoded_final,    "cleaned_data/geocoded_addresses.rds")
# geocoded_addresses_cache.rds already saved above (section 5), ahead of
# manual corrections, so cache integrity survives even if this script
# errors partway through the manual-correction step.

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "EMA_locations", "address_check", "address_summary",
  "geocoded_addresses", "geocoded_final", "manual_corrections", "lk_analysis"
)

rm(list = setdiff(ls(), keep))
