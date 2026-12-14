### CAPSULE PILOT - 07_EMA_GPS_correspondence.R ###
# Matches EMA self-reported locations to GPS data, validates inferred
# locations against geocoded addresses, and classifies all GPS points by
# inferred location.
#
# Depends on 01_clean.R (lk_analysis), 03_GPS.R (GPS_clean) and
# 06_EMA_location_geocoding.R (EMA_locations_prepped, geocoded_addresses).
#
# "Response" = a completed EMA entry with a self-reported location.
# response_time is the completion time in UTC (response_time_utc, see 01).

##### 0. PACKAGES #####

lapply(c("tidyverse", "geosphere", "lubridate"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD DATA #####

setwd()

GPS_clean      <- readRDS("cleaned_data/GPS_clean.rds")
EMA_locations  <- readRDS("cleaned_data/EMA_locations_prepped.rds")
geocoded_final <- readRDS("cleaned_data/geocoded_addresses.rds")
lk_analysis    <- readRDS("cleaned_data/lk_analysis.rds")

# Geocoded addresses with the same label names as the EMA location labels
geocoded_ref <- geocoded_final |>
  mutate(location_SR_label = case_when(
    address_type == "school" ~ "school_university",
    TRUE                     ~ address_type
  )) |>
  select(ParticipantID, location_SR_label,
         lon_geo = lon_geocoded, lat_geo = lat_geocoded)

ref_labels <- c("home", "school_university", "work")

##### 2. SPLIT GPS BY APP #####

MP_gps_clean <- GPS_clean |> filter(app == "m-Path")
AV_gps_clean <- GPS_clean |> filter(app == "Avicenna")

##### 3. MATCH EMA RESPONSE -> NEAREST GPS POINT #####
# For each response, find the closest GPS point in time within +/-30 minutes.
# m-Path is event-driven (10 m movement trigger), Avicenna is periodic; both
# are matched identically via the unified gps_time column in GPS_clean.

find_nearest_gps <- function(ema_df, gps_df, window_min = 30) {
  gps_by_id <- split(gps_df, gps_df$ParticipantID)
  
  map_dfr(seq_len(nrow(ema_df)), function(i) {
    
    response_time <- ema_df$response_time[i]
    nearby <- gps_by_id[[as.character(ema_df$ParticipantID[i])]]
    
    if (!is.null(nearby)) {
      nearby <- nearby |>
        filter(
          gps_time >= response_time - minutes(window_min),
          gps_time <= response_time + minutes(window_min)
        )
    }
    
    if (is.null(nearby) || nrow(nearby) == 0) {
      return(ema_df[i, ] |>
               mutate(gps_lat = NA_real_, gps_lon = NA_real_, n_gps_points = 0L))
    }
    
    nearest <- nearby |>
      mutate(td = abs(difftime(gps_time, response_time, units = "mins"))) |>
      arrange(td) |>
      slice(1)
    
    ema_df[i, ] |>
      mutate(
        gps_lat      = nearest$lat,
        gps_lon      = nearest$lon,
        n_gps_points = nrow(nearby)
      )
  })
}

EMA_gps_all <- bind_rows(
  find_nearest_gps(EMA_locations |> filter(app == "m-Path"),   MP_gps_clean),
  find_nearest_gps(EMA_locations |> filter(app == "Avicenna"), AV_gps_clean)
)

overall_summary <- EMA_gps_all |>
  group_by(app) |>
  summarise(
    n_responses = n(),
    matched_GPS = sum(!is.na(gps_lat)),
    pct_matched = 100 * matched_GPS / n_responses
  )

overall_summary

# Pooled over home / school / work responses (weighted, not mean-of-categories)
label_summary <- EMA_gps_all |>
  filter(location_SR_label %in% ref_labels) |>
  group_by(app) |>
  summarise(
    n_responses = n(),
    matched_GPS = sum(!is.na(gps_lat)),
    pct_matched = 100 * matched_GPS / n_responses,
    .groups = "drop"
  )

label_summary

##### 4. DISTANCE PER EMA RESPONSE (DQI-4012, RESPONSE LEVEL) #####
# For each response with a GPS match, compute distance to the geocoded address.

EMA_gps_distance <- EMA_gps_all |>
  filter(
    n_gps_points > 0,
    location_SR_label %in% ref_labels
  ) |>
  left_join(
    geocoded_ref,
    by = c("ParticipantID", "location_SR_label"),
    relationship = "many-to-many"
  ) |>
  filter(!is.na(lat_geo)) |>
  mutate(
    distance_m = distHaversine(
      cbind(gps_lon, gps_lat),
      cbind(lon_geo, lat_geo)
    )
  ) |>
  # Participants with multiple addresses of the same type (e.g. P046):
  # keep the closest one.
  group_by(ParticipantID, location_SR_label, response_time) |>
  slice_min(distance_m, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    agree_location = case_when(
      location_SR_label == "school_university" ~ distance_m <= 1000,
      TRUE                                      ~ distance_m <= 200
    )
  )

# Diagnostic: matched home/school/work responses without a geocoded address
# (excluded from the distance analysis)
dqi_4012_no_address <- EMA_gps_all |>
  filter(n_gps_points > 0, location_SR_label %in% ref_labels) |>
  anti_join(geocoded_ref, by = c("ParticipantID", "location_SR_label")) |>
  count(app, location_SR_label, name = "n_responses_no_address")

dqi_4012_no_address

dqi_4012_by_location <- EMA_gps_distance |>
  group_by(app, location_SR_label) |>
  summarise(
    n_matched     = n(),
    median_dist_m = median(distance_m, na.rm = TRUE),
    mean_dist_m   = mean(distance_m,   na.rm = TRUE),
    q25_dist_m    = quantile(distance_m, 0.25),
    q75_dist_m    = quantile(distance_m, 0.75),
    pct_agree     = mean(agree_location, na.rm = TRUE) * 100,
    .groups = "drop"
  )

dqi_4012_by_location

dqi_4012_overall <- EMA_gps_distance |>
  group_by(app) |>
  summarise(
    n_matched     = n(),
    median_dist_m = median(distance_m, na.rm = TRUE),
    q25_dist_m    = quantile(distance_m, 0.25),
    q75_dist_m    = quantile(distance_m, 0.75),
    mean_dist_m   = mean(distance_m,   na.rm = TRUE),
    pct_agree     = mean(agree_location, na.rm = TRUE) * 100,
    .groups = "drop"
  )

dqi_4012_overall

dqi_4012_per_participant <- EMA_gps_distance |>
  group_by(ParticipantID, app) |>
  summarise(
    n_matched     = n(),
    median_dist_m = median(distance_m, na.rm = TRUE),
    q25_dist_m    = quantile(distance_m, 0.25),
    q75_dist_m    = quantile(distance_m, 0.75),
    pct_agree     = mean(agree_location, na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  left_join(lk_analysis |> select(ParticipantID, onboarding_group, phone_os),
            by = "ParticipantID") |>
  arrange(app, desc(pct_agree))

dqi_4012_per_participant |> print(n = 26)

dqi_4012_match_rate <- EMA_gps_all |>
  filter(location_SR_label %in% ref_labels) |>
  group_by(app, location_SR_label) |>
  summarise(
    n_responses = n(),
    n_gps_found = sum(n_gps_points > 0),
    pct_matched = mean(n_gps_points > 0) * 100,
    .groups = "drop"
  )

dqi_4012_match_rate

##### 5. INFER REFERENCE LOCATIONS #####
# For home/work/school: median GPS coordinate across all matched responses per
# participant serves as the inferred reference location.

ref_locations_inferred <- EMA_gps_all |>
  filter(n_gps_points > 0,
         location_SR_label %in% ref_labels) |>
  group_by(ParticipantID, location_SR_label) |>
  summarise(
    lon_ref  = median(gps_lon, na.rm = TRUE),
    lat_ref  = median(gps_lat, na.rm = TRUE),
    n_points = n(),
    .groups  = "drop"
  )

##### 6. VALIDATE INFERRED VS GEOCODED #####
# Thresholds: 200 m for home/work, 1000 m for school (larger campus areas).

ref_comparison <- ref_locations_inferred |>
  inner_join(geocoded_ref,
             by = c("ParticipantID", "location_SR_label"),
             relationship = "many-to-many") |>
  mutate(
    distance_m = distHaversine(cbind(lon_ref, lat_ref), cbind(lon_geo, lat_geo)),
    agree = case_when(
      location_SR_label == "school_university" ~ distance_m <= 1000,
      TRUE                                      ~ distance_m <= 200
    )
  ) |>
  # Multiple addresses per type: keep closest.
  group_by(ParticipantID, location_SR_label) |>
  slice_min(distance_m, with_ties = FALSE) |>
  ungroup()

ref_comparison_summary <- ref_comparison |>
  left_join(lk_analysis |> select(ParticipantID, app), by = "ParticipantID") |>
  group_by(app, location_SR_label) |>
  summarise(
    n_participants = n(),
    median_dist_m  = median(distance_m),
    pct_agree      = mean(agree) * 100,
    .groups = "drop"
  )

ref_comparison_summary

##### 7. CLASSIFY ALL GPS POINTS #####
# Each GPS point gets a location label based on distance to the participant's
# inferred reference locations (200 m home/work, 1000 m school).

classify_gps <- function(gps_df, ref_df) {
  gps_df |>
    left_join(ref_df, by = "ParticipantID", relationship = "many-to-many") |>
    mutate(dist = distHaversine(cbind(lon, lat), cbind(lon_ref, lat_ref))) |>
    group_by(ParticipantID, gps_time) |>
    slice_min(dist, with_ties = FALSE) |>
    ungroup() |>
    mutate(gps_location = case_when(
      location_SR_label == "school_university" & dist <= 1000 ~ "school_university",
      location_SR_label != "school_university" & dist <= 200  ~ location_SR_label,
      TRUE ~ "other"
    ))
}

gps_classified <- bind_rows(
  classify_gps(MP_gps_clean, ref_locations_inferred) |> mutate(app = "m-Path"),
  classify_gps(AV_gps_clean, ref_locations_inferred) |> mutate(app = "Avicenna")
)

gps_summary <- gps_classified |>
  count(app, gps_location, name = "n") |>
  group_by(app) |>
  mutate(pct = n / sum(n) * 100) |>
  arrange(app, desc(pct))

gps_summary

# Coordinate-free version for figures and sharing: labels only
gps_classified_labels <- gps_classified |>
  select(ParticipantID, app, gps_time, gps_location)

##### SAVE #####
# Files with coordinates (EMA_gps_all, EMA_gps_distance, ref_locations_inferred,
# ref_comparison) stay in the restricted data folder and are not shared.

saveRDS(overall_summary,          "cleaned_data/EMA_gps_overall_match_summary.rds")
saveRDS(label_summary,            "cleaned_data/EMA_gps_label_match_summary.rds")
saveRDS(EMA_gps_all,              "cleaned_data/EMA_gps_all.rds")
saveRDS(EMA_gps_distance,         "cleaned_data/EMA_gps_distance.rds")
saveRDS(dqi_4012_no_address,      "cleaned_data/dqi_4012_no_address.rds")
saveRDS(dqi_4012_by_location,     "cleaned_data/dqi_4012_by_location.rds")
saveRDS(dqi_4012_overall,         "cleaned_data/dqi_4012_overall.rds")
saveRDS(dqi_4012_per_participant, "cleaned_data/dqi_4012_per_participant.rds")
saveRDS(dqi_4012_match_rate,      "cleaned_data/dqi_4012_match_rate.rds")
saveRDS(ref_locations_inferred,   "cleaned_data/ref_locations_inferred.rds")
saveRDS(ref_comparison,           "cleaned_data/ref_comparison.rds")
saveRDS(ref_comparison_summary,   "cleaned_data/ref_comparison_summary.rds")
saveRDS(gps_classified_labels,    "cleaned_data/gps_classified_labels.rds")
saveRDS(gps_summary,              "cleaned_data/gps_summary.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "overall_summary", "label_summary",
  "EMA_gps_all", "EMA_gps_distance", "dqi_4012_no_address",
  "dqi_4012_by_location", "dqi_4012_overall",
  "dqi_4012_per_participant", "dqi_4012_match_rate",
  "ref_locations_inferred", "ref_comparison", "ref_comparison_summary",
  "gps_classified_labels", "gps_summary",
  "lk_analysis"
)

rm(list = setdiff(ls(), keep))