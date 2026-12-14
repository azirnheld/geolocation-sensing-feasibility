### CAPSULE PILOT - 03_GPS.R ###
# GPS data quality assessment (DQI analysis), following Schmidt et al. (2021).
#
# Input : cleaned_data/MP_location.rds                     (00_setup.R)
#         cleaned_data/av_sensors.rds  (list element Location) (00_setup.R)
#         cleaned_data/lk_analysis.rds                     (01_clean.R, final)
# Output: cleaned_data/GPS_clean.rds   (read by 04, 05, 07)
#         cleaned_data/gps_hourly.rds  (read by 05)
#         cleaned_data/gps_dqi.rds     (list with all DQI/cleaning tables)
#
# TIME: m-Path and Avicenna sensor timestamps are true UTC. gps_time is UTC.
#
# CLEANING STEPS (sequential)
#   1. Duplicates                       DQI-1003
#   2. Missing / invalid values         DQI-2001, DQI-3008
#      (NA fields, (0,0), coordinates out of range, timestamps outside the
#       plausible study period)
#   3. Horizontal accuracy > 500 m      DQI-3008
#   4. Implausible jumps                DQI-3009
#      Each record is compared with the record immediately before it (same
#      participant). The later record is flagged when ALL four hold:
#        time gap >= 30 s AND <= 3600 s, distance > combined accuracy of both
#        records, implied speed > 83 m/s (300 km/h).

##### 0. PACKAGES AND SETTINGS #####

lapply(c("tidyverse", "lubridate"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")
conflict_prefer("lag",    "dplyr")

MAX_ACCURACY_M <- 500
JUMP_MAX_SPEED <- 83      # m/s
JUMP_MIN_GAP_S <- 30
JUMP_MAX_GAP_S <- 3600
EARTH_R        <- 6378137 

# Plausible study period for timestamps (recruitment start - data export).
STUDY_PERIOD <- as.POSIXct(c("2025-12-01 00:00:00", "2026-04-08 00:00:00"), tz = "UTC")

haversine_m <- function(lat1, lon1, lat2, lon2) {
  rad  <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  a <- pmin(a, 1)
  EARTH_R * 2 * atan2(sqrt(a), sqrt(1 - a))
}

##### 1. LOAD DATA #####

setwd()

MP_location     <- readRDS("cleaned_data/MP_location.rds")
AV_location_raw <- readRDS("cleaned_data/av_sensors.rds")$Location
lk_analysis     <- readRDS("cleaned_data/lk_analysis.rds")

##### 2. UNIFY RAW GPS DATA #####
# Resolve app-specific IDs to ParticipantID, standardise column names and bind
# into one GPS_raw table for all downstream steps.

GPS_raw <- bind_rows(
  MP_location |>
    mutate(
      time_sec = substr(time, 1, 8),
      gps_time = as.POSIXct(paste(date, time_sec), tz = "UTC"),
      app      = "m-Path",
      user_id  = as.character(participant_id)
    ) |>
    left_join(lk_analysis |> select(ParticipantID, mPathID),
              by = c("user_id" = "mPathID")) |>
    select(ParticipantID, app, gps_time,
           lat = latitude, lon = longitude,
           accuracy, speed, altitude),
  
  AV_location_raw |>
    mutate(
      app      = "Avicenna",
      user_id  = as.character(user_id),
      gps_time = as.POSIXct(record_time, tz = "UTC")
    ) |>
    left_join(lk_analysis |> select(ParticipantID, AvicennaID),
              by = c("user_id" = "AvicennaID")) |>
    select(ParticipantID, app, gps_time,
           lat, lon,
           accuracy = accu, speed, altitude = alt)
) |>
  arrange(ParticipantID, gps_time)

# Every GPS record must belong to a completer
stopifnot(sum(is.na(GPS_raw$ParticipantID)) == 0)

##### 3. RAW OVERVIEW AND DQI-1001: UNEXPECTED DATA ELEMENTS #####

GPS_raw |> count(app, name = "total_records")

required_fields <- c("lat", "lon", "gps_time", "accuracy", "altitude", "speed")
stopifnot(all(required_fields %in% names(GPS_raw)))

col_types <- function(df, label) {
  tibble(source = label, column = names(df), type = map_chr(df, ~ class(.x)[1]))
}

dqi_1001 <- bind_rows(
  col_types(MP_location,     "MP_location (raw)"),
  col_types(AV_location_raw, "AV_location_raw (raw)"),
  col_types(GPS_raw,         "GPS_raw (unified)")
)
dqi_1001

##### 4. STEP 1 - DQI-1003: DUPLICATE RECORDS #####
# Second-level precision; keep the most accurate reading per
# participant x timestamp x coordinate.

GPS_dedup <- GPS_raw |>
  arrange(ParticipantID, app, gps_time, accuracy) |>
  distinct(ParticipantID, app, gps_time, lat, lon, .keep_all = TRUE)

dqi_1003 <- GPS_raw |>
  count(app, name = "total_records") |>
  left_join(GPS_dedup |> count(app, name = "after_dedup"), by = "app") |>
  mutate(
    n_duplicates   = total_records - after_dedup,
    pct_duplicates = n_duplicates / total_records * 100
  )
dqi_1003

##### 5. DQI-2001: MISSING VALUES #####

dqi_2001 <- GPS_dedup |>
  group_by(app) |>
  summarise(
    total_records    = n(),
    missing_lat      = sum(is.na(lat)),
    missing_lon      = sum(is.na(lon)),
    missing_time     = sum(is.na(gps_time)),
    missing_accuracy = sum(is.na(accuracy)),
    missing_altitude = sum(is.na(altitude)),
    missing_speed    = sum(is.na(speed)),
    zero_coords      = sum(lat == 0 & lon == 0, na.rm = TRUE)
  )
dqi_2001

##### 6. DQI-3008: LOGICAL CONTRADICTIONS (COUNTS BEFORE EXCLUSION) #####

dqi_3008 <- GPS_dedup |>
  mutate(
    f_invalid_coord = !is.na(lat) & !is.na(lon) &
      (lat < -90 | lat > 90 | lon < -180 | lon > 180),
    f_zero_coord    = !is.na(lat) & !is.na(lon) & lat == 0 & lon == 0,
    f_time_period   = !is.na(gps_time) &
      (gps_time < STUDY_PERIOD[1] | gps_time > STUDY_PERIOD[2]),
    f_accuracy      = !is.na(accuracy) & accuracy > MAX_ACCURACY_M
  ) |>
  group_by(app) |>
  summarise(
    total                 = n(),
    n_invalid_coord       = sum(f_invalid_coord),
    n_zero_coord          = sum(f_zero_coord),
    n_time_outside_period = sum(f_time_period),
    n_accuracy_over_500   = sum(f_accuracy),
    n_accuracy_negative   = sum(accuracy < 0, na.rm = TRUE),   # diagnostic only
    n_flag_any            = sum(f_invalid_coord | f_zero_coord | f_time_period | f_accuracy),
    pct_flagged           = n_flag_any / total * 100
  )
dqi_3008

##### 7. STEPS 2 AND 3: MISSING/INVALID VALUES, THEN ACCURACY #####

GPS_valid <- GPS_dedup |>
  filter(
    !is.na(lat), !is.na(lon), !is.na(gps_time), !is.na(accuracy),
    !(lat == 0 & lon == 0),
    lat >= -90,  lat <= 90,
    lon >= -180, lon <= 180,
    gps_time >= STUDY_PERIOD[1], gps_time <= STUDY_PERIOD[2]
  )

GPS_filtered <- GPS_valid |>
  filter(accuracy <= MAX_ACCURACY_M)

##### 8. STEP 4 - DQI-3009: EMPIRICAL CONTRADICTIONS (JUMPS) #####
# Pairwise rule: each record vs. the record immediately before it (same participant, sorted by time). The later record of an impossible pair is flagged.

GPS_jumps <- GPS_filtered |>
  arrange(ParticipantID, app, gps_time) |>
  group_by(ParticipantID, app) |>
  mutate(
    dt_prev        = as.numeric(gps_time) - as.numeric(lag(gps_time)),
    jump_dist_m    = haversine_m(lag(lat), lag(lon), lat, lon),
    jump_speed_ms  = jump_dist_m / dt_prev,
    jump_flag      = coalesce(
      dt_prev >= JUMP_MIN_GAP_S & dt_prev <= JUMP_MAX_GAP_S &
        jump_dist_m > accuracy + lag(accuracy) &
        jump_speed_ms > JUMP_MAX_SPEED,
      FALSE)
  ) |>
  ungroup()

max_run <- GPS_jumps |>
  group_by(ParticipantID, app) |>
  summarise(max_run = { r <- rle(jump_flag); if (any(r$values)) max(r$lengths[r$values]) else 0L },
            .groups = "drop") |>
  group_by(app) |>
  summarise(max_consecutive_flagged = max(max_run), .groups = "drop")

dqi_3009 <- GPS_jumps |>
  group_by(app) |>
  summarise(
    total           = n(),
    n_jumps         = sum(jump_flag),
    pct_jumps       = mean(jump_flag) * 100,
    median_dist_km  = if (any(jump_flag)) median(jump_dist_m[jump_flag]) / 1000 else NA_real_,
    max_dist_km     = if (any(jump_flag)) max(jump_dist_m[jump_flag])    / 1000 else NA_real_,
    median_speed_ms = if (any(jump_flag)) median(jump_speed_ms[jump_flag]) else NA_real_,
    max_speed_ms    = if (any(jump_flag)) max(jump_speed_ms[jump_flag])    else NA_real_,
    .groups = "drop"
  ) |>
  left_join(max_run, by = "app")
dqi_3009

dqi_3009_per_participant <- GPS_jumps |>
  group_by(ParticipantID, app) |>
  summarise(
    n_jumps = sum(jump_flag),
    total   = n(),
    pct     = mean(jump_flag) * 100,
    .groups = "drop"
  ) |>
  filter(n_jumps > 0) |>
  arrange(app, desc(n_jumps))
dqi_3009_per_participant

##### 9. FINAL CLEAN GPS DATASET #####

GPS_clean <- GPS_jumps |>
  filter(!jump_flag) |>
  select(ParticipantID, app, gps_time, lat, lon, accuracy, speed, altitude)

##### 10. CLEANING SUMMARY #####

cleaning_summary <- tibble(app = c("m-Path", "Avicenna")) |>
  mutate(
    raw_records      = map_int(app, ~ sum(GPS_raw$app      == .x)),
    after_dedup      = map_int(app, ~ sum(GPS_dedup$app    == .x)),
    after_validity   = map_int(app, ~ sum(GPS_valid$app    == .x)),
    after_accuracy   = map_int(app, ~ sum(GPS_filtered$app == .x)),
    after_jumps      = map_int(app, ~ sum(GPS_clean$app    == .x)),
    removed_dedup    = raw_records    - after_dedup,
    removed_validity = after_dedup    - after_validity,
    removed_accuracy = after_validity - after_accuracy,
    removed_jumps    = after_accuracy - after_jumps,
    total_removed    = raw_records - after_jumps,
    pct_removed      = total_removed / raw_records * 100
  )
cleaning_summary

# Per participant, starting from all completers so that anyone without GPS shows up
gps_removed_per_participant <- lk_analysis |>
  select(ParticipantID, app) |>
  left_join(GPS_raw   |> count(ParticipantID, name = "n_raw"),   by = "ParticipantID") |>
  left_join(GPS_clean |> count(ParticipantID, name = "n_clean"), by = "ParticipantID") |>
  mutate(
    n_raw       = replace_na(n_raw, 0L),
    n_clean     = replace_na(n_clean, 0L),
    n_removed   = n_raw - n_clean,
    pct_removed = if_else(n_raw > 0, 100 * n_removed / n_raw, NA_real_)
  ) |>
  arrange(app, desc(pct_removed))
gps_removed_per_participant

# Completers with no cleaned GPS data at all
gps_removed_per_participant |> filter(n_clean == 0)

##### 11. GPS HOURLY PRESENCE (UTC) #####
# From the CLEANED data, floored identically to the sensor coverage in 04.

gps_hourly <- GPS_clean |>
  mutate(hour_bin = floor_date(gps_time, "hour")) |>
  distinct(ParticipantID, hour_bin) |>
  mutate(gps_present = TRUE)

##### SAVE #####

gps_dqi <- list(
  dqi_1001                    = dqi_1001,
  dqi_1003                    = dqi_1003,
  dqi_2001                    = dqi_2001,
  dqi_3008                    = dqi_3008,
  dqi_3009                    = dqi_3009,
  dqi_3009_per_participant    = dqi_3009_per_participant,
  cleaning_summary            = cleaning_summary,
  gps_removed_per_participant = gps_removed_per_participant
)

saveRDS(GPS_clean,  "cleaned_data/GPS_clean.rds")
saveRDS(gps_hourly, "cleaned_data/gps_hourly.rds")
saveRDS(gps_dqi,    "cleaned_data/gps_dqi.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c("GPS_clean", "gps_hourly", "gps_dqi",
          "dqi_1001", "dqi_1003", "dqi_2001", "dqi_3008", "dqi_3009",
          "dqi_3009_per_participant", "cleaning_summary",
          "gps_removed_per_participant")

rm(list = setdiff(ls(), keep))
