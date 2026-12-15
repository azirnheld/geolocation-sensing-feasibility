## Geolocation Sensing Feasibility Codebook 

Study_Materials containts the installation guides.

This codebook describes the scripts, the data objects they create, the variables in those objects, and the analytic rules and thresholds applied.
_This codebook was created with the aid of AI (Claude Sonnet), and manually reviewed for correctness by AZ._

> **Data access.** Raw sensor data, GPS coordinates, geocoded addresses and the linkage key are not included in this repository. They cannot be anonymised and are available only under the conditions stated in the Data Availability statement of the article. Objects marked **Restricted** below are therefore not shared.

---

## 1. Conventions

| Topic | Convention |
|---|---|
| Participant identifier | `ParticipantID` (format `P###`). Study-level ID used in all analysis objects. |
| App-specific identifiers | `mPathID` (m-Path Sense `participant_id`) and `AvicennaID` (Avicenna `user_id`). Resolved to `ParticipantID` through `lk_analysis` / `linkage_key`. |
| Application | `app`: `"m-Path"` (m-Path Sense) or `"Avicenna"`. |
| Operating system | `phone_os`: `"iOS"` or `"Android"`. |
| Onboarding condition | `onboarding_group`: `"Guided"` or `"Independent"`. |
| Timestamps | All sensor timestamps are treated as UTC (`tz = "UTC"`). m-Path Sense timestamps are built from separate `date` and `time` columns; Avicenna uses `record_time`. |
| Hourly bin | `hour_bin` = timestamp floored to the hour (`lubridate::floor_date(x, "hour")`). Used identically across all sensors. |
| Observation window | `all_hours`: one row per participant per expected hourly bin. This is the denominator for all hourly coverage measures. |
| Percentages | Stored on a 0–100 scale (suffix `_pct` or prefix `pct_`). |
| File format | Intermediate objects are saved as `.rds` in `cleaned_data/`. |

---

## 2. Pipeline overview

Scripts are run in numerical order. Each script reads its inputs from `cleaned_data/` and writes its outputs there.

| Script | Purpose | Main inputs | Main outputs |
|---|---|---|---|
| `00_setup.R`| Import raw app exports, build the linkage key and observation window | Raw m-Path Sense database (via `mpathsenser`), Avicenna exports, questionnaire exports | `linkage_key`, `lk_analysis`, `all_hours`, `valid_mpath_ids`, `MP_location`, `AV_location_raw`, `MP_activity`, `AV_activity_raw`, `AV_battery_raw`, `av_sensors`, `av_dates`, `mp_dates` |
| `01_clean.R` | Clean questionnaire and EMA data | Survey exports | `baseline_analysis`, `Contact_Log`, `MP_Daily`, `MP_Evening`, `MP_EndOfStudy`, `AV_daily`, `AV_evening`, `AV_end` |
| `02_participant.R` | Participant flow, completers, EMA adherence, ATI, SUS, user experience | Outputs of 00 and 01 | `completers`, `EMA_adherence`, `SUS_clean`, `UX_clean`, summaries |
| `03_GPS.R` | GPS record-level quality checks and cleaning (DQI-1001, 1002, 2001, 3008, 3009) | `MP_location`, `AV_location_raw`, `lk_analysis` | `GPS_clean`, `gps_hourly`, DQI tables, `cleaning_summary` |
| `04_sensor_coverage.R`| Hourly coverage per sensor and participant (DQI-2002) | Sensor data, `GPS_clean`, `all_hours` | `sensor_coverage_long`, `sensor_pp`, `gps_pp`, `sensor_coverage_summary` |
| `05_heartbeatcoverage.R` | Attribution of missing GPS hours (DQI-2005), missing-data windows, GPS heatmaps | `all_hours`, `gps_hourly`, heartbeat, activity and battery data | `panel` (saved as `gps_explained`), mechanism tables, `missing_windows`, Figure (GPS coverage and missingness) |
| `06_EMA_location_geocoding.R`  | Prepare EMA self-reported locations and geocode self-reported addresses (`tidygeocoder`) | EMA data, address data | `EMA_locations_prepped`, `geocoded_addresses` |
| `07_EMA_GPS_correspondence.R` | EMA-GPS linkage and location agreement (DQI-4012) | `GPS_clean`, `EMA_locations_prepped`, `geocoded_addresses` | `EMA_gps_all`, `EMA_gps_distance`, DQI-4012 tables, `gps_classified` |
| `08_SetUpSuccess.R` | Setup success (time from start date to first sensor record) | `av_sensors`, `av_dates`, `mp_dates`, `completers`, m-Path Sense database | `setup_success` and summaries |
| `09_JMIR_figures.R` | GPS classification decision tree figure | None (layout only) | Decision tree figure (PNG, PDF) |
| `10_JMIR_sensor_coverage_figure.R` | Sensor coverage figure by application, OS and sampling method | `sensor_pp`, `lk_analysis` | Sensor coverage figure (PNG, PDF) |

---

## 3. Data quality indicators

Indicators follow an adapted version of the data quality framework by Schmidt et al (2021).

| DQI | Dimension | Script | Output object(s) |
|---|---|---|---|
| DQI-1001 | Unexpected data elements (column types) | 03 | printed only |
| DQI-1002 | Duplicate records | 03 | `dqi_1002` |
| DQI-2001 | Missing values and (0,0) coordinates | 03 | `dqi_2001` |
| DQI-2002 | Hourly sensor coverage per participant | 04 | `sensor_pp`, `sensor_coverage_summary` |
| DQI-2005 | Attribution of missing GPS hours; missing-data windows | 05 | `gps_mechanism_by_app`, `missing_windows`, `missing_windows_summary` |
| DQI-3008 | Logical contradictions (accuracy, speed, altitude) | 03 | `dqi_3008_accuracy`, `dqi_3008_speed`, `dqi_3008_altitude`, `dqi_3008_flags` |
| DQI-3009 | Empirical contradictions (implausible jumps) | 03 | `dqi_3009`, `dqi_3009_per_participant` |
| DQI-4012 | EMA-GPS linkage and location agreement | 07 | `overall_summary`, `dqi_4012_overall`, `dqi_4012_by_location` |

---

## 4. Analytic parameters and thresholds

| Parameter | Value | Script | Rationale / note |
|---|---|---|---|
| Expected hours per participant | 336 (14 days × 24 h) | 02 | Used for `hours_PP` |
| Duplicate definition | Same `ParticipantID`, `app`, `gps_time`, `lat`, `lon`; most accurate record kept | 03 | Second-level precision |
| Accuracy exclusion | `accuracy > 500` m removed | 03 | DQI-3008 |
| Zero-coordinate exclusion | `lat == 0 & lon == 0` removed | 03 | Known GPS failure mode |
| Jump flag (all must hold) | time gap 30–3600 s; distance > sum of both accuracies; implied speed > 83 m/s (≈300 km/h) | 03 | DQI-3009 |
| Activity: movement (m-Path Sense) | `WALKING`, `RUNNING`, `ON_BICYCLE`, `IN_VEHICLE` | 05 | |
| Activity: still (m-Path Sense) | `STILL` | 05 | |
| Activity: movement (Avicenna) | codes 3–7 | 05 | Avicenna activity coding |
| Activity: still (Avicenna) | codes 1–2 | 05 | Code 0 excluded |
| Activity state per hour | Last event in the hour | 05 | "Last event wins" |
| Forward fill | Only `STILL` is carried forward; chain breaks at a movement hour or an hour with neither heartbeat nor activity | 05 | Stale state not trusted across outages |
| System indicator (m-Path Sense) | Heartbeat sensor, `device_role_name == "Primary Phone"` | 05 | |
| System indicator (Avicenna) | Any battery record in the hour | 05 | Battery used as heartbeat proxy |
| Missing-data window | Consecutive missing hours (gap ≤ 1 h between bins) | 05 | `gap_id` |
| Long gap | `gap_duration_h > 4` | 05 | |
| EMA-GPS linkage window | ±30 min around EMA response time; nearest GPS point kept | 07 | `find_nearest_gps(window_min = 30)` |
| Location agreement threshold | ≤ 200 m (home, work); ≤ 1000 m (school/university) | 07 | Dutch campus footprints |
| Multiple addresses of one type | Closest geocoded address kept | 07 | e.g. two home addresses |
| Setup success | First sensor record ≤ 2 days after `start_date` | 08 | Avicenna accelerometer excluded from first-record search |
| EMA completed | At least one of `phone_with_youSR`, `current_location_SR`, `battery_percentage_SR` non-missing | 02 | |
| Figure export | ≤ 1200 × 1200 px, white background | 05, 09, 10 | JMIR figure limits |

---

## 5. GPS missingness classification (script 05)

Each hourly bin in `panel` is assigned one value of `gps_explanation`, evaluated in this order:

| Code | Label used in tables and figures | Rule |
|---|---|---|
| `gps_observed` | GPS observed | ≥1 retained GPS observation in the hour |
| `no_movement` | No movement: expected GPS absence | GPS missing and activity state `STILL` |
| `movement_missing` | Movement detected: unexpected GPS missing (potential data loss) | GPS missing and activity state `MOVEMENT` |
| `system_down` | System indicator absent: potential device/app communication interruption | GPS missing, no activity state, no system indicator |
| `no_activity` | No activity data: cannot attribute missingness | GPS missing, no activity state, system indicator present |
| `unclassified` | Unclassified | Any other combination (expected to be empty) |

---

## 6. Variables by object

### 6.1 Linkage and observation window (script 00) — Restricted

| Object | Variable | Type | Description |
|---|---|---|---|
| `linkage_key` / `lk_analysis` | `ParticipantID` | chr | Study ID |
| | `mPathID` | chr | m-Path Sense participant ID |
| | `AvicennaID` | chr | Avicenna user ID |
| | `app` | chr | Assigned application |
| | `onboarding_group` | chr | Guided / Independent |
| | `phone_os` | chr | iOS / Android |
| `all_hours` | `ParticipantID`, `hour_bin` | chr, POSIXct | One row per expected hourly bin |

### 6.2 Participant outcomes (script 02)

| Object | Variable | Type | Description |
|---|---|---|---|
| `completers` | `ParticipantID` | chr | Participants with `STATUS == "completed"` in `Contact_Log` |
| | `age`, `gender`, `phone_os` | num, chr, chr | Baseline characteristics |
| | `Q4.1_1`–`Q4.1_9` | num (1–6) | ATI items; items 3, 6, 8 reverse-scored |
| | `ATI_score` | num | Mean of the 9 ATI items |
| `hours_PP` | `n_hours` | int | Hourly bins in observation window |
| | `n_hours_missing` | num | 336 − `n_hours` |
| | `pct_coverage` | num | `n_hours` / 336 × 100 |
| `EMA_adherence` | `n_sent` | int | EMA prompts delivered |
| | `n_completed` | int | Prompts completed (see definition in section 4) |
| | `n_missing` | int | `n_sent` − `n_completed` |
| | `adherence` | num | `n_completed` / `n_sent` × 100 |
| `SUS_clean` | `app` | chr | Application rated |
| | `SUS_score` | num (0–100) | Standard SUS scoring: odd items − 1, 5 − even items, sum × 2.5; only if all 10 items answered |
| `UX_clean` | `burden_overall` | num | Overall perceived burden |
| | `privacy` | num | Privacy concern (app-specific item `privacy_AV` / `privacy_MP`) |
| | `battery_impact` | chr | Significant / Moderate / None / Unsure |

### 6.3 GPS cleaning (script 03)

| Object | Variable | Type | Description | Access |
|---|---|---|---|---|
| `GPS_raw`, `GPS_dedup`, `GPS_filtered`, `GPS_clean` | `ParticipantID` | chr | Study ID | Restricted |
| | `app` | chr | Application | |
| | `gps_time` | POSIXct (UTC) | Record timestamp | |
| | `lat`, `lon` | num | WGS84 coordinates | |
| | `accuracy` | num (m) | Reported horizontal accuracy | |
| | `speed` | num (m/s) | Reported speed; −1 = unavailable | |
| | `altitude` | num (m) | Reported altitude | |
| `GPS_jumps` (intermediate) | `dist_m` | num (m) | Haversine distance to previous point | Restricted |
| | `time_diff_s` | num (s) | Time since previous point | |
| | `implied_speed_ms` | num (m/s) | `dist_m` / `time_diff_s` | |
| | `acc_margin` | num (m) | Sum of current and previous accuracy | |
| | `flag_jump` | lgl | DQI-3009 flag | |
| `gps_hourly` | `hour_bin`, `gps_present` | POSIXct, lgl | Hour has ≥1 clean GPS point | Restricted |
| `cleaning_summary` | `raw_records`, `after_dedup`, `after_accuracy`, `after_jumps`, `total_removed`, `pct_removed` | int/num | Records per cleaning step, by app | Shareable |
| `gps_removed_per_participant` | `n_raw`, `n_clean`, `n_removed`, `pct_removed` | int/num | Records removed per participant | Shareable (pseudonymised) |

### 6.4 Sensor coverage (script 04)

| Object | Variable | Type | Description |
|---|---|---|---|
| `sensor_coverage_long` | `ParticipantID`, `app`, `sensor`, `hour_bin`, `has_data` | | One row per participant × hour × sensor; Location uses `GPS_clean` |
| `sensor_pp` / `gps_pp` | `coverage_pct` | num | `mean(has_data) × 100` per participant and sensor (`gps_pp` = Location only) |
| `sensor_coverage_summary` | `n`, `mean_pct`, `sd_pct`, `median_pct`, `q1_pct`, `q3_pct`, `min_pct`, `max_pct` | | Across-participant summary by `app` × `sensor` (Multimedia Appendix, Table S2) |

Sensors: Accelerometer, Activity, AppUsage, Battery, Location, Pedometer, Screen. App usage was collected on Android only for both apps, and screen on Android only for m-Path Sense.

Sampling method per sensor and app (`sampling_lookup`, script 10):

| Sensor | m-Path Sense | Avicenna |
|---|---|---|
| Accelerometer | Periodic | Periodic |
| Activity | Event-based | Periodic |
| App usage | Periodic | Event-based |
| Battery | Event-based | Periodic |
| Location | Event-based on iOS, periodic on Android | Periodic |
| Pedometer | Periodic | Periodic |
| Screen | Event-based | Event-based |

### 6.5 GPS missingness attribution (script 05)

| Object | Variable | Type | Description |
|---|---|---|---|
| `heartbeat_hourly_full` | `heartbeat_present` | lgl | System indicator present in the hour |
| | `n_heartbeats` | int | Number of indicator records |
| `activity_hourly_full` | `last_state` | chr | Last activity event in the hour (`STILL` / `MOVEMENT`) |
| | `any_moving`, `any_still`, `was_mixed` | lgl | Event types occurring in the hour |
| | `n_activity_events` | int | Activity events in the hour |
| | `activity_state` | chr | `last_state`, or forward-filled `STILL` |
| `panel` (saved as `gps_explained.rds`) | `gps_present` | lgl | From `gps_hourly` |
| | `gps_explanation` | chr | Code from section 5 |
| `gps_explanation_per_participant` | `total_bins`, `gps_observed`, `system_down`, `expected_missing`, `movement_missing`, `no_activity_data`, `unclassified` | int | Hour counts per category (`expected_missing` = `no_movement`) |
| `gps_mechanism_by_app` | `n`, `pct` | int, num | Hours per category; `pct` = % of all hours for that app (Table 5). % of missing hours is computed by excluding `gps_observed`. |
| `missing_windows` | `gap_id`, `gap_start`, `gap_end`, `gap_duration_h`, `dominant_reason`, `n_system_down`, `n_no_movement`, `n_no_activity`, `n_movement_miss` | | One row per continuous missing-GPS window |
| `missing_windows_summary` | `n_gaps`, `total_missing_h`, `mean_gap_h`, `median_gap_h`, `q25_hours`, `q75_hours`, `n_over_4h`, `pct_over_4h`, `pct_total_missing` | | By app |
| `EMA_events` | `response_time`, `hour_of_day`, `study_day` | | EMA responses aligned to heatmap axes (m-Path Sense: `session_start_time`; Avicenna: `record_time`) |

The heatmaps use `anon_label` (`phone_os · onboarding_group · #n`) instead of `ParticipantID`. 

### 6.6 EMA-GPS linkage and agreement (script 07)

| Object | Variable | Type | Description | Access |
|---|---|---|---|---|
| `EMA_gps_all` | `response_time` | POSIXct | EMA response time | Restricted |
| | `location_SR_label` | chr | Self-reported location (`home`, `school_university`, `work`, other) | |
| | `gps_lat`, `gps_lon` | num | Nearest GPS point within ±30 min (NA if none) | |
| | `n_gps_points` | int | GPS points within the window | |
| `EMA_gps_distance` | `lat_geocoded`, `lon_geocoded` | num | Geocoded reference address | Restricted |
| | `distance_m` | num (m) | Haversine distance GPS–reference | |
| | `agree_location` | lgl | Within agreement threshold | |
| `overall_summary` | `total_EMAs`, `matched_GPS`, `pct_matched` | | Linkage rate by app (all EMA responses) | Shareable |
| `dqi_4012_overall`, `dqi_4012_by_location` | `n_matched`, `median_dist_m`, `q25_dist_m`, `q75_dist_m`, `mean_dist_m`, `pct_agree` | | Location agreement among linked pairs (Table 6) | Shareable |
| `dqi_4012_match_rate` | `n_beeps`, `n_gps_found`, `pct_matched` | | Linkage rate among home/school/work responses | Shareable |
| `ref_locations_inferred` | `lat_ref`, `lon_ref`, `n_points` | | Median GPS coordinate per participant and location type | Restricted |
| `ref_comparison` | `distance_m`, `agree` | | Inferred versus geocoded reference location | Restricted |
| `gps_classified` | `gps_location` | chr | Each GPS point labelled `home` / `school_university` / `work` / `other` | Restricted |
| `gps_summary` | `n`, `pct` | | Share of GPS points per location label, by app | Shareable |

Terminology: "linkage" = an EMA response has a GPS observation within ±30 min; "location agreement" = a linked GPS observation lies within the threshold of the self-reported reference location.

### 6.7 Setup success (script 08)

| Object | Variable | Type | Description |
|---|---|---|---|
| `setup_success` | `start_date` | POSIXct | Study start date |
| | `first_sensor` | POSIXct | Earliest record across sensors |
| | `days_to_first` | num | Days from `start_date` to `first_sensor` |
| | `setup_success` | lgl | `days_to_first <= 2` |
| `setup_success_by_onboarding`, `setup_success_by_os` | `n`, `n_success`, `pct_success` | | By app × onboarding group / OS |

---

## 7. Software

R with the packages `tidyverse`, `lubridate`, `geosphere` (haversine distances), `mpathsenser` (m-Path Sense import), `tidygeocoder` (geocoding, v1.0.6), `psych` (Cronbach alpha), `ggplot2`, `ggbeeswarm`, `patchwork`, `conflicted`. 
