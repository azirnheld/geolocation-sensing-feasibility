### CAPSULE PILOT - 04_sensor_coverage.R ###
# Descriptive sensor statistics (raw record counts) and hourly-binned sensor
# coverage across all sensors, both apps.
#
# Input : cleaned_data/lk_analysis.rds (01), all_hours.rds, valid_*_ids.rds,
#         av_sensors.rds, AV_acc_totals.rds, AV_acc_hourly.rds (00),
#         GPS_clean.rds (03), m-Path sensor database
# Output: avicenna_descriptives, mpath_descriptives, raw_volume,
#         sensor_coverage_long, sensor_coverage_summary, sensor_pp,
#         gps_hours_pooled (.rds) and the JMIR sensor coverage figure
#
# TIME: all sensor timestamps and the all_hours grid are true UTC.

##### 0. PACKAGES #####

lapply(c("tidyverse", "lubridate", "mpathsenser"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD DATA #####

setwd()

output_dir <- "PLOTPATH/Figures And Plots"

lk_analysis <- readRDS("cleaned_data/lk_analysis.rds")
all_hours   <- readRDS("cleaned_data/all_hours.rds")

valid_mpath_ids    <- readRDS("cleaned_data/valid_mpath_ids.rds")
valid_avicenna_ids <- readRDS("cleaned_data/valid_avicenna_ids.rds")

av_sensors    <- readRDS("cleaned_data/av_sensors.rds")
GPS_clean     <- readRDS("cleaned_data/GPS_clean.rds")
AV_acc_totals <- readRDS("cleaned_data/AV_acc_totals.rds")
AV_acc_hourly <- readRDS("cleaned_data/AV_acc_hourly.rds")

# `db` is a live connection and cannot be saved/loaded via RDS: reopen here.
db_path <- "DB/PATH"
db <- open_db(db_path, db_name = "DB/NAME")

##### 2. RESTRICT ALL_HOURS TO COMPLETERS + HELPERS #####

all_hours_analysis <- all_hours |>
  filter(ParticipantID %in% lk_analysis$ParticipantID)

stopifnot(n_distinct(all_hours_analysis$ParticipantID) == nrow(lk_analysis),
          !anyNA(lk_analysis$phone_os))

mp_sensors <- c("Accelerometer", "Activity", "AppUsage", "Battery",
                "Location", "Pedometer", "Screen")

# Sensors that do not exist on iOS: App Usage (both apps), Screen (m-Path)
not_available <- function(app, sensor, phone_os) {
  phone_os == "iOS" &
    ((app == "m-Path"   & sensor %in% c("AppUsage", "Screen")) |
       (app == "Avicenna" & sensor == "AppUsage"))
}

describe_counts <- function(x, app, sensor) {
  tibble(
    app = app, sensor = sensor,
    n_participants     = length(x),
    total_observations = sum(x),
    mean   = mean(x),
    median = median(x),
    sd     = sd(x),
    min    = min(x),
    max    = max(x),
    q25    = unname(quantile(x, 0.25)),
    q75    = unname(quantile(x, 0.75))
  )
}

to_hours <- function(df, time_col) {
  df |>
    mutate(hour_bin = floor_date({{ time_col }}, "hour")) |>
    distinct(ParticipantID, hour_bin)
}

##### 3. M-PATH: ONE PULL PER SENSOR (RAW COUNTS + HOURLY PRESENCE) #####
# Raw counts come from the database; Location hourly presence comes from GPS_clean
# (03_GPS.R) so GPS quality control happens exactly once, upstream.

mp_id_map <- lk_analysis |>
  filter(app == "m-Path") |>
  select(ParticipantID, mPathID)

mp_sensor_data <- map(set_names(mp_sensors), function(sensor) {
  
  raw <- get_data(db, sensor = sensor, participant_id = valid_mpath_ids) |> collect()
  
  counts <- raw |> count(participant_id, name = "sensor_count")
  
  hours <- if (sensor == "Location") {
    GPS_clean |>
      filter(app == "m-Path") |>
      to_hours(gps_time)
  } else {
    raw |>
      mutate(datetime = as.POSIXct(paste(date, time), tz = "UTC")) |>
      left_join(mp_id_map, by = c("participant_id" = "mPathID")) |>
      filter(!is.na(ParticipantID)) |>
      to_hours(datetime)
  }
  
  list(counts = counts, hours = hours)
})

mpath_descriptives <- imap_dfr(mp_sensor_data, function(x, sensor) {
  participant_level <- lk_analysis |>
    filter(app == "m-Path") |>
    select(mPathID, phone_os) |>
    left_join(x$counts, by = c("mPathID" = "participant_id")) |>
    mutate(sensor_count = coalesce(sensor_count, 0)) |>
    filter(!not_available("m-Path", sensor, phone_os))
  describe_counts(participant_level$sensor_count, "m-Path", sensor)
}) |>
  arrange(sensor)

mpath_descriptives

# The m-Path connection is not needed any more
close_db(db)

##### 4. AVICENNA: RAW COUNTS + HOURLY PRESENCE #####

av_id_map <- lk_analysis |>
  filter(app == "Avicenna") |>
  select(ParticipantID, AvicennaID)

av_sensor_data <- map(set_names(names(av_sensors)), function(sensor) {
  
  x <- av_sensors[[sensor]] |>
    mutate(AvicennaID = as.character(user_id),
           datetime   = as.POSIXct(record_time, tz = "UTC")) |>
    filter(AvicennaID %in% as.character(valid_avicenna_ids))
  
  counts <- x |> count(AvicennaID, name = "sensor_count")
  
  hours <- if (sensor == "Location") {
    GPS_clean |>
      filter(app == "Avicenna") |>
      to_hours(gps_time)
  } else {
    x |>
      left_join(av_id_map, by = "AvicennaID") |>
      filter(!is.na(ParticipantID)) |>
      to_hours(datetime)
  }
  
  list(counts = counts, hours = hours)
})

# Accelerometer: pre-aggregated out-of-core in 00_setup.R (already hourly, UTC)
av_sensor_data[["Accelerometer"]] <- list(
  counts = AV_acc_totals |> transmute(AvicennaID = as.character(user_id), sensor_count),
  hours  = AV_acc_hourly |>
    transmute(AvicennaID = as.character(user_id),
              datetime   = as.POSIXct(hour_bin, tz = "UTC")) |>
    left_join(av_id_map, by = "AvicennaID") |>
    filter(!is.na(ParticipantID)) |>
    to_hours(datetime)
)

avicenna_descriptives <- imap_dfr(av_sensor_data, function(x, sensor) {
  participant_level <- lk_analysis |>
    filter(app == "Avicenna") |>
    select(AvicennaID, phone_os) |>
    left_join(x$counts, by = "AvicennaID") |>
    mutate(sensor_count = coalesce(sensor_count, 0)) |>
    filter(!not_available("Avicenna", sensor, phone_os))
  describe_counts(participant_level$sensor_count, "Avicenna", sensor)
}) |>
  arrange(sensor)

avicenna_descriptives

# Total raw volume per app (cross-check with the manuscript)
raw_volume <- bind_rows(avicenna_descriptives, mpath_descriptives) |>
  group_by(app) |>
  summarise(n_sensors = n(), total_observations = sum(total_observations), .groups = "drop")
raw_volume

##### 5. SENSOR COVERAGE (HOURLY BINNING) #####
# has_data = 1 if at least one record in that hour; computed over the
# participant's observation window (all_hours grid).

build_coverage <- function(hours_list, app_label) {
  grid <- all_hours_analysis |>
    filter(ParticipantID %in% (lk_analysis |> filter(app == app_label) |> pull(ParticipantID)))
  
  imap_dfr(hours_list, function(x, sensor) {
    x$hours |>
      mutate(has_data = 1) |>
      right_join(grid, by = c("ParticipantID", "hour_bin")) |>
      mutate(has_data = replace_na(has_data, 0),
             sensor   = sensor,
             app      = app_label)
  })
}

sensor_coverage_long <- bind_rows(
  build_coverage(mp_sensor_data, "m-Path"),
  build_coverage(av_sensor_data, "Avicenna")
)

##### 6. COVERAGE SUMMARY #####

participant_coverage <- sensor_coverage_long |>
  left_join(lk_analysis |> select(ParticipantID, phone_os), by = "ParticipantID") |>
  filter(!not_available(app, sensor, phone_os)) |>
  group_by(app, sensor, ParticipantID) |>
  summarise(coverage_pct = mean(has_data) * 100, .groups = "drop")

sensor_coverage_summary <- participant_coverage |>
  group_by(app, sensor) |>
  summarise(
    n          = n(),
    mean_pct   = mean(coverage_pct),
    sd_pct     = sd(coverage_pct),
    median_pct = median(coverage_pct),
    q1_pct     = quantile(coverage_pct, 0.25),
    q3_pct     = quantile(coverage_pct, 0.75),
    min_pct    = min(coverage_pct),
    max_pct    = max(coverage_pct),
    .groups    = "drop"
  )
sensor_coverage_summary

# Pooled GPS hours (all participant-hours of an app together)
gps_hours_pooled <- sensor_coverage_long |>
  filter(sensor == "Location") |>
  group_by(app) |>
  summarise(
    total_hours   = n(),
    hours_present = sum(has_data == 1),
    hours_absent  = sum(has_data == 0),
    pct_present   = hours_present / total_hours * 100,
    pct_absent    = hours_absent  / total_hours * 100,
    .groups = "drop"
  )
gps_hours_pooled

sensor_pp <- participant_coverage |>
  mutate(
    sensor = recode(sensor, AppUsage = "App Usage"),
    sensor = factor(sensor, levels = c(
      "Accelerometer", "Activity", "App Usage",
      "Battery", "Location", "Pedometer", "Screen"
    ))
  )

##### 7. FIGURE: SENSOR COVERAGE BY APPLICATION (JMIR) #####

sensor_plot_data <- sensor_pp |>
  mutate(app = factor(as.character(app), levels = c("Avicenna", "m-Path")))

stopifnot(
  !anyNA(sensor_plot_data$app),
  !anyNA(sensor_plot_data$sensor),
  all(is.finite(sensor_plot_data$coverage_pct)),
  all(sensor_plot_data$coverage_pct >= 0),
  all(sensor_plot_data$coverage_pct <= 100)
)

app_colours <- c("Avicenna" = "#0072B2", "m-Path" = "#D55E00")
app_shapes  <- c("Avicenna" = 16, "m-Path" = 17)   # circle, triangle
app_labels  <- c("Avicenna" = "Avicenna", "m-Path" = "m-Path Sense")

sensor_labels <- c(
  "Accelerometer" = "Accelero-\nmeter",
  "Activity"      = "Activity",
  "App Usage"     = "App\nusage",
  "Battery"       = "Battery",
  "Location"      = "Location",
  "Pedometer"     = "Pedo-\nmeter",
  "Screen"        = "Screen"
)

sensor_coverage_plot <- ggplot(
  sensor_plot_data,
  aes(x = sensor, y = coverage_pct, colour = app, group = interaction(sensor, app))
) +
  geom_boxplot(
    position = position_dodge(width = 0.75), width = 0.48,
    outlier.shape = NA, fill = "white", linewidth = 0.8, show.legend = FALSE
  ) +
  geom_point(
    aes(shape = app),
    position = position_jitterdodge(jitter.width = 0.14, jitter.height = 0,
                                    dodge.width = 0.75, seed = 42),
    size = 2.8, alpha = 0.8
  ) +
  scale_colour_manual(name = "Application", values = app_colours,
                      breaks = names(app_colours),
                      labels = unname(app_labels[names(app_colours)])) +
  scale_shape_manual(name = "Application", values = app_shapes,
                     breaks = names(app_shapes),
                     labels = unname(app_labels[names(app_shapes)])) +
  scale_x_discrete(labels = sensor_labels, drop = FALSE) +
  scale_y_continuous(breaks = seq(0, 100, by = 25), minor_breaks = NULL,
                     limits = c(0, 100), expand = expansion(add = c(3, 3))) +
  labs(x = "Sensor", y = "Hourly coverage (%)") +
  guides(
    colour = guide_legend(nrow = 1, override.aes = list(size = 4, alpha = 1)),
    shape  = guide_legend(nrow = 1)
  ) +
  theme_minimal(base_size = 15) +
  theme(
    text = element_text(family = "sans", colour = "black"),
    axis.title   = element_text(size = 18),
    axis.title.x = element_text(margin = margin(t = 12)),
    axis.title.y = element_text(margin = margin(r = 12)),
    axis.text.x  = element_text(size = 12, colour = "black", lineheight = 0.95,
                                margin = margin(t = 8)),
    axis.text.y  = element_text(size = 14, colour = "black"),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "grey85", linewidth = 0.4),
    panel.grid.minor   = element_blank(),
    legend.position  = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 15),
    legend.text  = element_text(size = 15),
    legend.key.width = grid::unit(0.7, "cm"),
    legend.spacing.x = grid::unit(0.3, "cm"),
    legend.margin    = margin(b = 10),
    plot.background  = element_rect(fill = "white", colour = NA),
    plot.margin      = margin(t = 12, r = 15, b = 12, l = 12)
  )

sensor_coverage_plot

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

figure_png <- file.path(output_dir, "sensor_coverage_by_application.png")
figure_pdf <- file.path(output_dir, "sensor_coverage_by_application_master.pdf")

# 8 in x 150 dpi = 1200 x 1200 px
ggsave(filename = figure_png, plot = sensor_coverage_plot, device = "png",
       width = 8, height = 8, units = "in", dpi = 150, bg = "white")

# Scalable vector master for editing
ggsave(filename = figure_pdf, plot = sensor_coverage_plot, device = "pdf",
       width = 8, height = 8, units = "in", bg = "white")

stopifnot(file.exists(figure_png), file.exists(figure_pdf))

file_size_mb <- file.info(figure_png)$size / 1e6
message("Saved: ", normalizePath(figure_png),
        "\nFile size: ", round(file_size_mb, 2), " MB")
if (file_size_mb > 5) warning("The PNG exceeds the 5 MB figure limit.")

##### SAVE #####

saveRDS(avicenna_descriptives,   "cleaned_data/avicenna_descriptives.rds")
saveRDS(mpath_descriptives,      "cleaned_data/mpath_descriptives.rds")
saveRDS(raw_volume,              "cleaned_data/raw_volume.rds")
saveRDS(sensor_coverage_long,    "cleaned_data/sensor_coverage_long.rds")
saveRDS(sensor_coverage_summary, "cleaned_data/sensor_coverage_summary.rds")
saveRDS(sensor_pp,               "cleaned_data/sensor_pp.rds")
saveRDS(gps_hours_pooled,        "cleaned_data/gps_hours_pooled.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "avicenna_descriptives", "mpath_descriptives", "raw_volume",
  "sensor_coverage_long", "sensor_coverage_summary", "sensor_pp",
  "gps_hours_pooled", "lk_analysis", "all_hours_analysis"
)

rm(list = setdiff(ls(), keep))
