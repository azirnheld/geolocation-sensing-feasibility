### CAPSULE PILOT - 05_heartbeat_coverage.R ###
# GPS coverage explanation (DQI-2005).
# Unit of analysis: hourly bin (UTC). Plots are shown in Europe/Amsterdam time.
#   1. GPS: has_data = 1/0 (cleaned GPS from 03_GPS.R)
#   2. System-activity indicator ("heartbeat"): was the app communicating in this hour?
#   3. Activity: LAST-EVENT-WINS per hour, then STILL forward-filled across
#      gaps. MOVEMENT is transient and never forward-filled; a heartbeat
#      outage also breaks the fill chain (stale activity is never trusted
#      across a period the app wasn't communicating).
#
# Input : lk_analysis (01), all_hours, valid_mpath_ids, MP_activity,
#         AV_activity_raw, AV_battery_raw (00), gps_hourly (03),
#         m-Path sensor database (Heartbeat)
# Output: gps_explained, gps_explanation_per_participant, gps_mechanism_by_app,
#         gps_mechanism_by_os_app, missing_windows(+_summary, +_by_reason),
#         gps_explanation_lookup (.rds) and two JMIR figures (one per app)
#
# LABELS: one lookup table (section 0b) is the single source of truth for the
# category names, order and colours (tables, legends; same wording as Figure 2).

##### 0. PACKAGES #####

lapply(c("tidyverse", "lubridate", "mpathsenser", "stringr"),
       require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 0b. GPS EXPLANATION CATEGORIES (SINGLE SOURCE OF TRUTH) #####
# label_short  : legends, figure panels, table row labels
# label_long   : label_short + detail (same wording as the decision-tree figure)
# \u2013 is an en dash written as an escape so file re-encoding cannot corrupt it.

gps_explanation_lookup <- tribble(
  ~gps_explanation,   ~label_short,              ~label_detail,                                          ~colour,   ~order,
  "gps_observed",     "GPS observed",            NA_character_,                                          "#4DA257", 1,
  "system_down",      "System indicator absent", "Potential application\u2013device communication interruption", "#F12F1C", 2,
  "no_movement",      "No movement",             "Expected GPS absence",                                 "#B3E2BF", 3,
  "movement_missing", "Movement detected",       "Unexpected GPS missing (potential data loss)",         "#DFAE00", 4,
  "no_activity",      "No activity data",        "Cannot attribute missingness",                         "#555555", 5
) |>
  mutate(
    label_long = if_else(
      is.na(label_detail),
      label_short,
      paste0(label_short, " (", str_to_lower(str_sub(label_detail, 1, 1)),
             str_sub(label_detail, 2), ")")
    )
  )

explanation_levels  <- gps_explanation_lookup$gps_explanation
explanation_colours <- setNames(gps_explanation_lookup$colour, explanation_levels)
explanation_labels  <- setNames(gps_explanation_lookup$label_short, explanation_levels)

tz_local <- "Europe/Amsterdam"

##### 1. LOAD DATA #####

setwd()

output_dir <- "PLOTPATH/Figures And Plots"

lk_analysis <- readRDS("cleaned_data/lk_analysis.rds")
all_hours   <- readRDS("cleaned_data/all_hours.rds") |>
  filter(ParticipantID %in% lk_analysis$ParticipantID)

valid_mpath_ids <- readRDS("cleaned_data/valid_mpath_ids.rds")

MP_activity     <- readRDS("cleaned_data/MP_activity.rds")
av_sensors      <- readRDS("cleaned_data/av_sensors.rds")
AV_activity_raw <- av_sensors$Activity
AV_battery_raw  <- av_sensors$Battery

gps_hourly <- readRDS("cleaned_data/gps_hourly.rds")

db_path <- "DB/PATH"
db <- open_db(db_path, db_name = "DB/NAME")

MP_heartbeat <- get_data(db, sensor = "Heartbeat", participant_id = valid_mpath_ids) |> collect()

close_db(db)

mp_id_map <- lk_analysis |> filter(app == "m-Path")  |> select(ParticipantID, mPathID)
av_id_map <- lk_analysis |> filter(app == "Avicenna") |> select(ParticipantID, AvicennaID)

##### 2. HEARTBEAT HOURLY PRESENCE #####

MP_heartbeat_hourly <- MP_heartbeat |>
  filter(device_role_name == "Primary Phone") |>
  mutate(
    datetime = as.POSIXct(paste(date, time), tz = "UTC"),
    hour_bin = floor_date(datetime, "hour")
  ) |>
  inner_join(mp_id_map, by = c("participant_id" = "mPathID")) |>
  group_by(ParticipantID, hour_bin) |>
  summarise(heartbeat_present = TRUE, n_heartbeats = n(), .groups = "drop")

AV_heartbeat_hourly <- AV_battery_raw |>
  mutate(
    user_id     = as.character(user_id),
    record_time = as.POSIXct(record_time, tz = "UTC"),
    hour_bin    = floor_date(record_time, "hour")
  ) |>
  inner_join(av_id_map, by = c("user_id" = "AvicennaID")) |>
  group_by(ParticipantID, hour_bin) |>
  summarise(heartbeat_present = n() > 0, n_heartbeats = n(), .groups = "drop")

heartbeat_hourly <- bind_rows(MP_heartbeat_hourly, AV_heartbeat_hourly)

heartbeat_hourly_full <- all_hours |>
  left_join(heartbeat_hourly, by = c("ParticipantID", "hour_bin")) |>
  mutate(
    heartbeat_present = replace_na(heartbeat_present, FALSE),
    n_heartbeats      = replace_na(n_heartbeats, 0)
  )

# Check: heartbeat coverage per participant
heartbeat_hourly_full |>
  group_by(ParticipantID) |>
  summarise(coverage_pct = mean(heartbeat_present) * 100, .groups = "drop") |>
  print(n = 26)

##### 3. ACTIVITY HOURLY BINS #####

# Check which activity types occur (only the types below count as movement/still)
MP_activity     |> count(type,          sort = TRUE)
AV_activity_raw |> count(activity_type, sort = TRUE)

mp_moving_types <- c("WALKING", "RUNNING", "ON_BICYCLE", "IN_VEHICLE")
av_moving_types <- c(3, 4, 5, 6, 7)
av_still_types  <- c(1, 2)

MP_activity_events <- MP_activity |>
  mutate(
    datetime      = as.POSIXct(paste(date, time), tz = "UTC"),
    hour_bin      = floor_date(datetime, "hour"),
    activity_type = case_when(
      type %in% mp_moving_types ~ "MOVEMENT",
      type == "STILL"           ~ "STILL",
      TRUE                      ~ NA_character_
    )
  ) |>
  filter(!is.na(activity_type)) |>
  inner_join(mp_id_map, by = c("participant_id" = "mPathID")) |>
  select(ParticipantID, hour_bin, datetime, activity_type)

AV_activity_events <- AV_activity_raw |>
  filter(activity_type != 0) |>
  mutate(
    datetime      = as.POSIXct(record_time, tz = "UTC"),
    hour_bin      = floor_date(datetime, "hour"),
    user_id       = as.character(user_id),
    activity_type = case_when(
      activity_type %in% av_moving_types ~ "MOVEMENT",
      activity_type %in% av_still_types  ~ "STILL",
      TRUE                               ~ NA_character_
    )
  ) |>
  filter(!is.na(activity_type)) |>
  inner_join(av_id_map, by = c("user_id" = "AvicennaID")) |>
  select(ParticipantID, hour_bin, datetime, activity_type)

activity_events <- bind_rows(MP_activity_events, AV_activity_events)

# Last event of each hour defines that hour's state
activity_last_per_hour <- activity_events |>
  arrange(ParticipantID, datetime) |>
  group_by(ParticipantID, hour_bin) |>
  slice_tail(n = 1) |>
  ungroup() |>
  transmute(ParticipantID, hour_bin, last_state = activity_type)

# Informational overview: did BOTH states occur in the hour, how many events
activity_hour_overview <- activity_events |>
  group_by(ParticipantID, hour_bin) |>
  summarise(
    any_moving        = any(activity_type == "MOVEMENT"),
    any_still         = any(activity_type == "STILL"),
    n_activity_events = n(),
    .groups = "drop"
  ) |>
  mutate(was_mixed = any_moving & any_still)

# Forward-fill on top of last-event-wins state.
# Rule: only a "still" hour is fillable. A "moving" hour is transient and
# resets the fill chain, same as a heartbeat outage.
activity_hourly_full <- all_hours |>
  left_join(activity_last_per_hour, by = c("ParticipantID", "hour_bin")) |>
  left_join(activity_hour_overview, by = c("ParticipantID", "hour_bin")) |>
  left_join(heartbeat_hourly_full |> select(ParticipantID, hour_bin, heartbeat_present),
            by = c("ParticipantID", "hour_bin")) |>
  mutate(activity_observed = !is.na(last_state)) |>
  arrange(ParticipantID, hour_bin) |>
  group_by(ParticipantID) |>
  mutate(
    any_moving        = replace_na(any_moving, FALSE),
    any_still         = replace_na(any_still, FALSE),
    n_activity_events = replace_na(n_activity_events, 0),
    heartbeat_present = replace_na(heartbeat_present, FALSE)
  ) |>
  mutate(
    no_activity = !any_moving & !any_still & (n_activity_events == 0),
    break_chain = (!heartbeat_present & no_activity) |
      (last_state == "MOVEMENT" & !is.na(last_state)),
    fill_group  = cumsum(break_chain),
    fillable    = if_else(last_state == "STILL", "STILL", NA_character_)
  ) |>
  group_by(ParticipantID, fill_group) |>
  fill(fillable, .direction = "down") |>
  ungroup() |>
  mutate(
    activity_state = case_when(
      !is.na(last_state) ~ last_state,
      TRUE               ~ fillable
    )
  ) |>
  select(ParticipantID, hour_bin, activity_observed, last_state, any_moving,
         any_still, was_mixed, n_activity_events, activity_state)

##### 4. CLASSIFY EACH BIN #####

panel <- all_hours |>
  left_join(heartbeat_hourly_full, by = c("ParticipantID", "hour_bin")) |>
  left_join(activity_hourly_full,  by = c("ParticipantID", "hour_bin")) |>
  left_join(gps_hourly,            by = c("ParticipantID", "hour_bin")) |>
  left_join(lk_analysis |> select(ParticipantID, app, onboarding_group, phone_os),
            by = "ParticipantID") |>
  mutate(gps_present = replace_na(gps_present, FALSE))

gps_explain <- function(df) {
  df |>
    mutate(
      gps_explanation = case_when(
        gps_present ~ "gps_observed",
        
        # GPS missing: classify by inferred activity state first
        !gps_present & activity_state == "STILL"    ~ "no_movement",
        !gps_present & activity_state == "MOVEMENT" ~ "movement_missing",
        
        # GPS missing and activity state unknown
        !gps_present & is.na(activity_state) & !heartbeat_present ~ "system_down",
        !gps_present & is.na(activity_state) &  heartbeat_present ~ "no_activity",
        
        TRUE ~ "unclassified"
      )
    )
}

panel <- panel |> gps_explain()

# Every bin must fall into one of the five categories
stopifnot(!anyNA(panel$app),
          all(panel$gps_explanation %in% explanation_levels))

##### 5. PER-PARTICIPANT SUMMARY #####
# Column names = category codes (same names as everywhere else)

gps_explanation_per_participant <- panel |>
  count(ParticipantID, app, onboarding_group, phone_os, gps_explanation) |>
  mutate(gps_explanation = factor(gps_explanation, levels = explanation_levels)) |>
  complete(nesting(ParticipantID, app, onboarding_group, phone_os),
           gps_explanation, fill = list(n = 0L)) |>
  pivot_wider(names_from = gps_explanation, values_from = n) |>
  mutate(total_bins = rowSums(across(all_of(explanation_levels)))) |>
  relocate(total_bins, .after = phone_os)

gps_explanation_per_participant

##### 6. MECHANISM TABLES #####
# pct            = share of ALL hourly bins
# pct_of_missing = share of the bins WITHOUT GPS (NA for "gps_observed")

panel_with_total <- bind_rows(panel, panel |> mutate(app = "Both apps"))

gps_mechanism_by_app <- panel_with_total |>
  count(app, gps_explanation, name = "n") |> complete(app, gps_explanation = explanation_levels, fill = list(n = 0L)) |>
  group_by(app) |>
  mutate(
    pct            = 100 * n / sum(n),
    pct_of_missing = if_else(gps_explanation == "gps_observed", NA_real_,
                             100 * n / sum(n[gps_explanation != "gps_observed"]))
  ) |>
  ungroup() |>
  left_join(gps_explanation_lookup |> select(gps_explanation, label_short, label_long, order),
            by = "gps_explanation") |>
  arrange(app, order) |>
  select(-order)

gps_mechanism_by_app

gps_mechanism_by_os_app <- panel |>
  count(app, phone_os, gps_explanation, name = "n") |> complete(app, phone_os, gps_explanation = explanation_levels, fill = list(n = 0L)) |>
  group_by(app, phone_os) |>
  mutate(
    pct            = 100 * n / sum(n),
    pct_of_missing = if_else(gps_explanation == "gps_observed", NA_real_,
                             100 * n / sum(n[gps_explanation != "gps_observed"]))
  ) |>
  ungroup() |>
  left_join(gps_explanation_lookup |> select(gps_explanation, label_short, label_long, order),
            by = "gps_explanation") |>
  arrange(app, phone_os, order) |>
  select(-order)

gps_mechanism_by_os_app

##### 7. MISSING DATA WINDOWS (DQI-2005) #####
# All missing GPS bins, then gaps characterised by dominant reason.
# Ties for the dominant reason are resolved alphabetically by category code.

missing_windows <- panel |>
  filter(gps_explanation != "gps_observed") |>
  arrange(ParticipantID, hour_bin) |>
  group_by(ParticipantID) |>
  mutate(gap_id = cumsum(c(1, diff(as.numeric(hour_bin)) > 3600))) |>
  group_by(ParticipantID, gap_id) |>
  summarise(
    app               = first(app),
    gap_start         = min(hour_bin),
    gap_end           = max(hour_bin),
    gap_duration_h    = as.numeric(difftime(max(hour_bin), min(hour_bin), units = "hours")) + 1,
    dominant_reason   = names(sort(table(gps_explanation), decreasing = TRUE))[1],
    n_system_down     = sum(gps_explanation == "system_down"),
    n_no_movement     = sum(gps_explanation == "no_movement"),
    n_movement_missing = sum(gps_explanation == "movement_missing"),
    n_no_activity     = sum(gps_explanation == "no_activity"),
    .groups = "drop"
  ) |>
  left_join(gps_explanation_lookup |>
              select(gps_explanation, dominant_reason_label = label_short),
            by = c("dominant_reason" = "gps_explanation"))

missing_windows_summary <- missing_windows |>
  group_by(app) |>
  summarise(
    n_gaps          = n(),
    total_missing_h = sum(gap_duration_h),
    mean_gap_h      = mean(gap_duration_h),
    median_gap_h    = median(gap_duration_h),
    min_gap_h       = min(gap_duration_h),
    max_gap_h       = max(gap_duration_h),
    q25             = quantile(gap_duration_h, 0.25),
    q75             = quantile(gap_duration_h, 0.75),
    n_over_4h       = sum(gap_duration_h > 4),
    pct_over_4h     = mean(gap_duration_h > 4) * 100,
    .groups = "drop"
  ) |>
  left_join(
    panel |> group_by(app) |> summarise(total_bins = n(), .groups = "drop"),
    by = "app"
  ) |>
  mutate(pct_total_missing = total_missing_h / total_bins * 100)

missing_windows_summary

missing_windows_by_reason <- missing_windows |>
  group_by(app, dominant_reason, dominant_reason_label) |>
  summarise(
    n_gaps       = n(),
    mean_gap_h   = mean(gap_duration_h),
    median_gap_h = median(gap_duration_h),
    q25          = quantile(gap_duration_h, 0.25),
    q75          = quantile(gap_duration_h, 0.75),
    max_gap_h    = max(gap_duration_h),
    .groups = "drop"
  ) |>
  arrange(app, desc(n_gaps))

missing_windows_by_reason


##### 8. HEATMAP DATA (EUROPE/AMSTERDAM TIME) #####
# Classification uses UTC bins; for plotting, each bin is converted to local
# time so the vertical axis reads as clock time (EMA prompts at 09/13/17/21).
participant_labels <- lk_analysis |>
  select(ParticipantID, app, onboarding_group, phone_os) |>
  arrange(app, phone_os, onboarding_group, ParticipantID) |>
  group_by(app, phone_os, onboarding_group) |>
  mutate(group_index = row_number()) |>
  ungroup() |>
  mutate(anon_label = paste0(phone_os, " \u00b7 ", onboarding_group, " \u00b7 #", group_index))

heatmap_data <- panel |>
  mutate(
    gps_explanation = factor(gps_explanation, levels = explanation_levels),
    hour_local      = with_tz(hour_bin, tz_local),
    date            = as.Date(hour_local, tz = tz_local),
    hour_of_day     = hour(hour_local)
  ) |>
  group_by(ParticipantID) |>
  mutate(study_day = as.integer(date - min(date)) + 1L) |>
  ungroup() |>
  left_join(participant_labels |> select(ParticipantID, anon_label), by = "ParticipantID")

stopifnot(!anyNA(heatmap_data$gps_explanation), !anyNA(heatmap_data$anon_label))

# Identical horizontal range for both figures
day_limits <- range(heatmap_data$study_day) + c(-0.5, 0.5)

##### 9. FIGURES: ONE PER APPLICATION #####
participant_levels <- function(data) {
  str_sort(unique(as.character(data$anon_label)), numeric = TRUE)
}

plot_gps_heatmap <- function(data, app_label, panel_title, ncol = 3) {
  
  app_data <- data |>
    filter(app == app_label)
  
  app_data <- app_data |>
    mutate(anon_label = factor(as.character(anon_label), levels = participant_levels(app_data)))
  
  ggplot(app_data, aes(x = study_day, y = hour_of_day)) +
    geom_tile(aes(fill = gps_explanation), width = 1, height = 1) +
    facet_wrap(vars(anon_label), ncol = ncol, dir = "h") +
    scale_fill_manual(
      values = explanation_colours,
      limits = explanation_levels,
      breaks = explanation_levels,
      labels = \(x) unname(explanation_labels[x]),
      drop   = FALSE,
      name   = NULL
    ) +
    scale_x_continuous(
      breaks = c(1, 5, 10, 15),
      limits = day_limits,
      expand = expansion(mult = 0)
    ) +
    scale_y_reverse(
      breaks = c(0, 6, 12, 18, 23),
      labels = c("00:00", "06:00", "12:00", "18:00", "23:00"),
      limits = c(23.5, -0.5),
      expand = expansion(mult = 0)
    ) +
    labs(title = panel_title, x = "Study day", y = "Hour of day (local time)") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(size = 15, face = "bold", margin = margin(b = 8)),
      strip.text       = element_text(size = 10, colour = "black", margin = margin(t = 3, b = 3)),
      axis.text        = element_text(size = 9, colour = "black"),
      axis.title       = element_text(size = 11),
      panel.grid       = element_blank(),
      panel.background = element_rect(fill = "grey96", colour = NA),
      panel.spacing    = grid::unit(0.7, "lines"),
      legend.position  = "bottom",
      legend.text      = element_text(size = 10),
      legend.key.width  = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.5, "cm"),
      plot.background  = element_rect(fill = "white", colour = NA),
      plot.margin      = margin(8, 10, 8, 8)
    )
}

gps_plot_avicenna <- plot_gps_heatmap(heatmap_data, "Avicenna", "Avicenna")
gps_plot_mpath    <- plot_gps_heatmap(heatmap_data, "m-Path",   "m-Path Sense")

gps_plot_avicenna
gps_plot_mpath

# Width 10 in x 120 dpi = 1200 px (JMIR maximum); height scales with panel rows
fig_height <- function(n_participants, ncol = 3) {
  2.3 + 1.45 * ceiling(n_participants / ncol)
}

save_gps_figure <- function(plot, file_name, n_participants) {
  path <- file.path(output_dir, file_name)
  ggsave(filename = path, plot = plot, device = "png",
         width = 10, height = fig_height(n_participants), units = "in",
         dpi = 120, bg = "white")
  stopifnot(file.exists(path), file.info(path)$size > 0)
  message("Saved: ", normalizePath(path))
}

save_gps_figure(gps_plot_avicenna, "gps_coverage_missingness_avicenna_JMIR.png",
                n_distinct(heatmap_data$ParticipantID[heatmap_data$app == "Avicenna"]))
save_gps_figure(gps_plot_mpath,    "gps_coverage_missingness_mpath_JMIR.png",
                n_distinct(heatmap_data$ParticipantID[heatmap_data$app == "m-Path"]))

##### SAVE #####
saveRDS(explanation_colours, "cleaned_data/explanation_colours.rds")
saveRDS(gps_explanation_lookup,          "cleaned_data/gps_explanation_lookup.rds")
saveRDS(panel,                           "cleaned_data/gps_explained.rds")
saveRDS(gps_explanation_per_participant, "cleaned_data/gps_explanation_per_participant.rds")
saveRDS(gps_mechanism_by_app,            "cleaned_data/gps_mechanism_by_app.rds")
saveRDS(gps_mechanism_by_os_app,         "cleaned_data/gps_mechanism_by_os_app.rds")
saveRDS(missing_windows,                 "cleaned_data/missing_windows.rds")
saveRDS(missing_windows_summary,         "cleaned_data/missing_windows_summary.rds")
saveRDS(missing_windows_by_reason,       "cleaned_data/missing_windows_by_reason.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "gps_explanation_lookup", "panel", "gps_explanation_per_participant",
  "gps_mechanism_by_app", "gps_mechanism_by_os_app",
  "missing_windows", "missing_windows_summary", "missing_windows_by_reason",
  "gps_plot_avicenna", "gps_plot_mpath", "lk_analysis"
)

rm(list = setdiff(ls(), keep))
