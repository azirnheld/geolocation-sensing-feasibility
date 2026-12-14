### CAPSULE PILOT - 08_setup_success.R ###
# Setup success: time from app installation (start_date) to first sensor
# data received, per participant. setup_success = TRUE if <= 2 days.
# Participants with no sensor data at all count as setup failures.
# Same seven sensors for both apps (incl. Accelerometer).
#
# Depends on 00_setup.R (av_sensors, av_dates, mp_dates, AV_acc_hourly) and
# 01_clean.R (lk_analysis).

##### 0. PACKAGES #####

lapply(c("tidyverse", "mpathsenser", "ggplot2", "patchwork"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD DATA #####

setwd()

lk_analysis   <- readRDS("cleaned_data/lk_analysis.rds")
av_dates      <- readRDS("cleaned_data/av_dates.rds")
mp_dates      <- readRDS("cleaned_data/mp_dates.rds")
av_sensors    <- readRDS("cleaned_data/av_sensors.rds")
av_acc_hourly <- readRDS("cleaned_data/AV_acc_hourly.rds")

# `db` is a live connection and cannot be saved/loaded via RDS - reopen here.
db_path <- "DB/PATH"
db <- open_db(db_path, db_name = "DB/NAME")

# Same seven sensors for both apps. Avicenna's accelerometer is only available
# as hourly bins (AV_acc_hourly), so its first record is the first hour bin.
setup_sensors_av <- c("Activity", "AppUsage", "Battery", "Location", "Pedometer", "Screen")
setup_sensors_mp <- c("Accelerometer", setup_sensors_av)
stopifnot(all(setup_sensors_av %in% names(av_sensors)))

##### 2. AVICENNA SETUP SUCCESS #####

av_first_dates <- bind_rows(
  setup_sensors_av |>
    purrr::map_dfr(~{
      av_sensors[[.x]] |>
        mutate(AvicennaID = as.character(user_id)) |>
        group_by(AvicennaID) |>
        summarise(first_record = min(record_time, na.rm = TRUE), .groups = "drop")
    }),
  av_acc_hourly |>
    mutate(AvicennaID = as.character(user_id)) |>
    group_by(AvicennaID) |>
    summarise(first_record = min(hour_bin, na.rm = TRUE), .groups = "drop")
) |>
  group_by(AvicennaID) |>
  summarise(first_sensor = min(first_record, na.rm = TRUE), .groups = "drop")

av_setup <- lk_analysis |>
  filter(app == "Avicenna") |>
  select(ParticipantID, AvicennaID, app, onboarding_group, phone_os) |>
  mutate(AvicennaID = as.character(AvicennaID)) |>
  left_join(av_first_dates, by = "AvicennaID") |>
  left_join(av_dates |> select(ParticipantID, start_date), by = "ParticipantID") |>
  mutate(
    days_to_first = as.numeric(difftime(first_sensor, start_date, units = "days")),
    setup_success = !is.na(days_to_first) & days_to_first <= 2
  )

av_setup

##### 3. MPATH SETUP SUCCESS #####

mp_first_dates <- setup_sensors_mp |>
  purrr::map_dfr(~{
    get_data(db, sensor = .x) |>
      collect() |>
      mutate(datetime = as.POSIXct(paste(date, time), tz = "UTC")) |>
      group_by(participant_id) |>
      summarise(first_record = min(datetime, na.rm = TRUE), .groups = "drop") |>
      mutate(sensor = .x)
  }) |>
  group_by(participant_id) |>
  summarise(first_sensor = min(first_record, na.rm = TRUE), .groups = "drop") |>
  mutate(participant_id = as.character(participant_id))

mp_first_dates

mp_setup <- lk_analysis |>
  filter(app == "m-Path") |>
  select(ParticipantID, mPathID, app, onboarding_group, phone_os) |>
  mutate(mPathID = as.character(mPathID)) |>
  left_join(mp_first_dates, by = c("mPathID" = "participant_id")) |>
  left_join(mp_dates |> select(ParticipantID, start_date), by = "ParticipantID") |>
  mutate(
    days_to_first = as.numeric(difftime(first_sensor, start_date, units = "days")),
    setup_success = !is.na(days_to_first) & days_to_first <= 2
  )

mp_setup

##### 4. COMBINE #####

setup_success <- bind_rows(av_setup, mp_setup) |>
  select(ParticipantID, app, onboarding_group, phone_os,
         start_date, first_sensor, days_to_first, setup_success)

# Denominator check: should be 26 completers
stopifnot(nrow(setup_success) == nrow(lk_analysis))

##### 5. SUMMARY TABLES #####

summarise_setup <- function(df, ...) {
  df |>
    group_by(...) |>
    summarise(
      n           = n(),
      n_success   = sum(setup_success),
      pct_success = n_success / n * 100,
      .groups = "drop"
    )
}

setup_success_by_app        <- summarise_setup(setup_success, app)
setup_success_by_onboarding <- summarise_setup(setup_success, app, onboarding_group)
setup_success_by_os         <- summarise_setup(setup_success, app, phone_os)

setup_success_by_app
setup_success_by_onboarding
setup_success_by_os

# Timing of first data (days from start_date)
setup_days_summary <- setup_success |>
  group_by(app) |>
  summarise(
    n           = n(),
    n_no_data   = sum(is.na(days_to_first)),
    n_negative  = sum(days_to_first < 0, na.rm = TRUE),
    median_days = median(days_to_first, na.rm = TRUE),
    q25_days    = quantile(days_to_first, 0.25, na.rm = TRUE),
    q75_days    = quantile(days_to_first, 0.75, na.rm = TRUE),
    max_days    = max(days_to_first, na.rm = TRUE),
    .groups = "drop"
  )

setup_days_summary

##### 6. PLOTS #####

app_cols <- c("Avicenna" = "#4dac26", "m-Path" = "#2b83ba")

p1 <- setup_success_by_onboarding |>
  ggplot(aes(x = onboarding_group, y = pct_success, fill = app)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = app_cols) +
  ylim(0, 100) +
  labs(title = "Setup Success by App and Onboarding", x = "", y = "% Successful Setup", fill = "App") +
  theme_minimal()

p2 <- setup_success_by_os |>
  ggplot(aes(x = phone_os, y = pct_success, fill = app)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = app_cols) +
  ylim(0, 100) +
  labs(title = "Setup Success by App and OS", x = "", y = "% Successful Setup", fill = "App") +
  theme_minimal()

setup_success_plot <- p1 + p2 + plot_layout(guides = "collect") +
  plot_annotation(title = "Setup Success Rates")

setup_success_plot

ggsave(
  "PLOT/PATH/setup_success.png",
  setup_success_plot, width = 12, height = 6, dpi = 150
)

##### SAVE #####

saveRDS(setup_success,               "cleaned_data/setup_success.rds")
saveRDS(setup_success_by_app,        "cleaned_data/setup_success_by_app.rds")
saveRDS(setup_success_by_onboarding, "cleaned_data/setup_success_by_onboarding.rds")
saveRDS(setup_success_by_os,         "cleaned_data/setup_success_by_os.rds")
saveRDS(setup_days_summary,          "cleaned_data/setup_days_summary.rds")
saveRDS(av_first_dates,              "cleaned_data/av_first_dates.rds")
saveRDS(mp_first_dates,              "cleaned_data/mp_first_dates.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "setup_success", "setup_success_by_app", "setup_success_by_onboarding",
  "setup_success_by_os", "setup_days_summary",
  "av_setup", "mp_setup", "av_first_dates", "mp_first_dates",
  "setup_success_plot", "lk_analysis"
)

rm(list = setdiff(ls(), keep))