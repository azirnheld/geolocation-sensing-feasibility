### CAPSULE PILOT - 09_JMIR_figures.R ###
# GPS missingness decision tree (JMIR figure).
# Logic follows 05_heartbeat_coverage.R:
#   GPS observed? -> activity state (still / movement / unknown)
#   unknown -> system-activity indicator present? (yes / no)
#
# Needs from 05:
#   saveRDS(explanation_colours,    "cleaned_data/explanation_colours.rds")
#   saveRDS(gps_explanation_lookup, "cleaned_data/gps_explanation_lookup.rds")

library(ggplot2)
library(tibble)
library(dplyr)

setwd())

##### 1. COLOURS FROM 05 #####

cols   <- readRDS("cleaned_data/explanation_colours.rds")
lookup <- readRDS("cleaned_data/gps_explanation_lookup.rds")

codes <- c("gps_observed", "no_movement", "movement_missing", "no_activity", "system_down")
stopifnot(all(codes %in% lookup$gps_explanation), all(codes %in% names(cols)))

##### 2. BOXES #####
# x, y = centre; w, h = size

boxes <- tribble(
  ~x,   ~y,  ~w,  ~h,  ~label,                                                                          ~fill,                   ~txt,
  6.5,  10,  4.4, 1.3, "At least one retained GPS\nobservation in this hour?",                           "white",                 "black",
  11.1, 10,  3.0, 1.3, "GPS observed",                                                                   cols[["gps_observed"]],  "white",
  6.5,  7.2, 4.8, 1.3, "Activity state for this hour?\n(reported, or carried forward\nfrom an earlier still state)", "white",     "black",
  6.5,  4.0, 3.8, 1.0, "System-activity\nindicator present?",                                            "white",                 "black",
  1.9,  1.0, 3.0, 2.0, "No movement\n\nExpected GPS\nabsence",                                           cols[["no_movement"]],   "black",
  5.0,  1.0, 2.8, 2.0, "No activity data\n\nCannot attribute\nmissingness",                              cols[["no_activity"]],   "white",
  8.0,  1.0, 2.8, 2.0, "System indicator\nabsent\n\nPotential app\u2013device\ncommunication\ninterruption", cols[["system_down"]], "white",
  11.1, 1.0, 3.0, 2.0, "Movement detected\n\nUnexpected GPS missing\n(potential data loss)",             cols[["movement_missing"]], "black"
)

##### 3. CONNECTORS #####

# Plain lines
lines_df <- tribble(
  ~x,  ~y,   ~xend, ~yend,
  6.5, 6.55, 6.5,  5.6,    # activity question down
  1.9, 5.6,  11.1, 5.6,    # still / unknown / movement branch line
  6.5, 3.5,  6.5,  2.8,    # system question down
  5.0, 2.8,  8.0,  2.8     # yes / no branch line
)

# Lines with arrowheads
arrows_df <- tribble(
  ~x,  ~y,   ~xend, ~yend,
  8.7, 10,   9.5,  10,     # GPS present -> observed
  6.5, 9.35, 6.5,  7.85,   # GPS absent -> activity question
  1.9, 5.6,  1.9,  2.0,    # still
  6.5, 5.6,  6.5,  4.5,    # unknown -> system question
  11.1, 5.6, 11.1, 2.0,    # movement
  5.0, 2.8,  5.0,  2.0,    # indicator present
  8.0, 2.8,  8.0,  2.0     # indicator absent
)

# Branch labels
labels_df <- tribble(
  ~x,   ~y,    ~label,
  9.1,  10.35, "Yes",
  6.95, 8.6,   "No",
  1.9,  4.6,   "Still",
  6.5,  5.05,  "Unknown",
  11.1, 4.6,   "Movement",
  5.0,  2.4,   "Yes",
  8.0,  2.4,   "No"
)

##### 4. DRAW #####

gps_decision_tree <- ggplot() +
  geom_segment(data = lines_df,
               aes(x = x, y = y, xend = xend, yend = yend),
               linewidth = 0.65, colour = "grey30", lineend = "round") +
  geom_segment(data = arrows_df,
               aes(x = x, y = y, xend = xend, yend = yend),
               linewidth = 0.65, colour = "grey30",
               arrow = grid::arrow(length = grid::unit(2.4, "mm"), type = "closed")) +
  geom_rect(data = boxes,
            aes(xmin = x - w / 2, xmax = x + w / 2,
                ymin = y - h / 2, ymax = y + h / 2, fill = fill),
            colour = "grey25", linewidth = 0.65) +
  geom_text(data = boxes,
            aes(x = x, y = y, label = label, colour = txt),
            size = 3.6, lineheight = 1.05) +
  geom_label(data = labels_df,
             aes(x = x, y = y, label = label),
             size = 3.5, fill = "white", colour = "grey20", linewidth = 0,
             label.padding = grid::unit(0.16, "lines"),
             label.r = grid::unit(0, "lines")) +
  scale_fill_identity() +
  scale_colour_identity() +
  coord_fixed(xlim = c(0, 13), ylim = c(-0.35, 11), expand = FALSE, clip = "off") +
  theme_void(base_family = "sans") +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(15, 15, 15, 15))

gps_decision_tree

##### 5. SAVE #####

output_dir <- paste0("FIGURE/PATH/Figures And Plots")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

png_file <- file.path(output_dir, "gps_classification_decision_tree_JMIR.png")
pdf_file <- file.path(output_dir, "gps_classification_decision_tree_master.pdf")

# Export at the intended size: text fit depends on this canvas.
ggsave(png_file, gps_decision_tree, device = "png",
       width = 8, height = 8, units = "in", dpi = 150, bg = "white")
ggsave(pdf_file, gps_decision_tree, device = "pdf",
       width = 8, height = 8, units = "in", bg = "white")

stopifnot(file.exists(png_file), file.exists(pdf_file),
          file.info(png_file)$size > 0, file.info(pdf_file)$size > 0)


### CAPSULE PILOT - JMIR_sensor_coverage_figure.R ###
# Sensor coverage per application (JMIR figure).
# Colour + symbol = application and phone OS
#   (circle = Avicenna, triangle = m-Path Sense; filled = iOS, open = Android)
# Box shading = sampling type (white periodic, grey event-based)
#
# Depends on 04_sensor_coverage.R (saves sensor_pp.rds) and 01_clean.R (lk_analysis).

library(dplyr)
library(tibble)
library(ggplot2)

##### 1. DATA #####

sensor_pp   <- readRDS("cleaned_data/sensor_pp.rds")
lk_analysis <- readRDS("cleaned_data/lk_analysis.rds")

# m-Path Location is event-based on iOS (12/14 participants), periodic on Android (2/14)
sampling_lookup <- tribble(
  ~sensor,         ~app,       ~sampling,
  "Accelerometer", "m-Path",   "Periodic",
  "Activity",      "m-Path",   "Event-based",
  "App Usage",     "m-Path",   "Periodic",
  "Battery",       "m-Path",   "Event-based",
  "Location",      "m-Path",   "Event-based",
  "Pedometer",     "m-Path",   "Periodic",
  "Screen",        "m-Path",   "Event-based",
  "Accelerometer", "Avicenna", "Periodic",
  "Activity",      "Avicenna", "Periodic",
  "App Usage",     "Avicenna", "Event-based",
  "Battery",       "Avicenna", "Periodic",
  "Location",      "Avicenna", "Periodic",
  "Pedometer",     "Avicenna", "Periodic",
  "Screen",        "Avicenna", "Event-based"
)

sensor_levels <- c("Accelerometer", "Activity", "App Usage", "Battery",
                   "Location", "Pedometer", "Screen")

sensor_plot_data <- sensor_pp |>
  mutate(app    = as.character(app),
         sensor = as.character(sensor)) |>
  left_join(lk_analysis |> select(ParticipantID, phone_os), by = "ParticipantID") |>
  left_join(sampling_lookup, by = c("sensor", "app")) |>
  mutate(
    app      = factor(app,    levels = c("Avicenna", "m-Path")),
    sensor   = factor(sensor, levels = sensor_levels),
    phone_os = factor(phone_os, levels = c("iOS", "Android")),
    app_os   = factor(paste(app, phone_os),
                      levels = c("Avicenna iOS", "Avicenna Android",
                                 "m-Path iOS", "m-Path Android")),
    sampling = factor(sampling, levels = c("Periodic", "Event-based"))
  )

stopifnot(
  !anyNA(sensor_plot_data$app), !anyNA(sensor_plot_data$sensor),
  !anyNA(sensor_plot_data$phone_os), !anyNA(sensor_plot_data$app_os),
  !anyNA(sensor_plot_data$sampling),
  all(is.finite(sensor_plot_data$coverage_pct)),
  all(sensor_plot_data$coverage_pct >= 0 & sensor_plot_data$coverage_pct <= 100)
)

# Point positions: box centre (+/-0.1875 for dodge width 0.75) plus small jitter
set.seed(42)
sensor_plot_data <- sensor_plot_data |>
  mutate(x_pos = as.numeric(sensor) +
           if_else(app == "Avicenna", -0.1875, 0.1875) +
           runif(n(), -0.06, 0.06))

stopifnot(!anyNA(sensor_plot_data$x_pos), nrow(sensor_plot_data) == 150)

##### 2. STYLE #####

app_colours <- c("Avicenna" = "#0072B2", "m-Path" = "#D55E00")

app_os_shapes <- c("Avicenna iOS" = 16, "Avicenna Android" = 1,
                   "m-Path iOS" = 17,   "m-Path Android" = 2)
app_os_labels <- c("Avicenna iOS" = "Avicenna, iOS",
                   "Avicenna Android" = "Avicenna, Android",
                   "m-Path iOS" = "m-Path Sense, iOS",
                   "m-Path Android" = "m-Path Sense, Android")

sampling_fills <- c("Periodic" = "white", "Event-based" = "grey82")

sensor_labels <- c("Accelerometer" = "Accelero-\nmeter", "Activity" = "Activity",
                   "App Usage" = "App\nusage", "Battery" = "Battery",
                   "Location" = "Location", "Pedometer" = "Pedo-\nmeter",
                   "Screen" = "Screen")

##### 3. FIGURE #####

sensor_coverage_plot <- ggplot(
  sensor_plot_data,
  aes(x = sensor, y = coverage_pct, colour = app, group = interaction(sensor, app))
) +
  geom_boxplot(
    aes(fill = sampling),
    position = position_dodge(width = 0.75), width = 0.55,
    outlier.shape = NA, linewidth = 0.8,
    show.legend = c(colour = FALSE, fill = TRUE)
  ) +
  geom_point(
    aes(x = x_pos, shape = app_os),
    size = 2.8, alpha = 0.85, stroke = 1
  ) +
  scale_colour_manual(name = "Application", values = app_colours) +
 scale_fill_manual(name = "Sampling method:", values = sampling_fills) +
scale_shape_manual(name = "Application and OS:",
                   values = app_os_shapes, labels = app_os_labels) +
  scale_x_discrete(labels = sensor_labels, drop = FALSE) +
  scale_y_continuous(breaks = seq(0, 100, by = 25), minor_breaks = NULL,
                     limits = c(0, 100), expand = expansion(add = c(3, 3))) +
  labs(x = "Sensor", y = "Hourly coverage (%)") +
  guides(
    colour = "none",
    shape  = guide_legend(order = 1, nrow = 2, title.position = "top", title.hjust = 0,
                          override.aes = list(
                            colour = unname(app_colours[c("Avicenna", "Avicenna", "m-Path", "m-Path")]),
                            size = 3, alpha = 1, stroke = 1)),
    fill   = guide_legend(order = 2, nrow = 2, title.position = "top", title.hjust = 0,
                          override.aes = list(colour = "black", shape = NA))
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
    legend.box       = "horizontal",
    legend.box.just  = "top",
    legend.justification = "left",
    legend.spacing.x = grid::unit(1, "cm"),
    legend.title = element_text(size = 13, hjust = 0, face = "bold"),
    legend.text  = element_text(size = 12),
    legend.key.width = grid::unit(0.9, "cm"),
    legend.margin = margin(b = 2),
  )

sensor_coverage_plot

##### 4. SAVE #####

output_dir <- paste0("PLOT/PATH/Figures And Plots")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

png_file <- file.path(output_dir, "sensor_coverage_by_application_JMIR.png")
pdf_file <- file.path(output_dir, "sensor_coverage_by_application_master.pdf")

ggsave(png_file, sensor_coverage_plot, device = "png",
       width = 8, height = 8, units = "in", dpi = 150, bg = "white")
ggsave(pdf_file, sensor_coverage_plot, device = "pdf",
       width = 8, height = 8, units = "in", bg = "white")

stopifnot(file.exists(png_file), file.exists(pdf_file))
size_mb <- file.info(png_file)$size / 1e6
message("Saved ", normalizePath(png_file), " (", round(size_mb, 2), " MB)")
if (size_mb > 5) warning("The PNG exceeds the 5 MB figure limit.")

