### CAPSULE PILOT - 02_participant.R ###
# Participant flow, completers, EMA adherence (m-Path + Avicenna), ATI score,
# System Usability Scale (SUS) and user-experience (burden, privacy, battery).
#
# Input : cleaned_data/*.rds written by 00_setup.R and 01_clean.R
# Output: completers.rds, EMA_adherence.rds, SUS_clean.rds, UX_clean.rds,
#         SUS_long.csv, adherence figure

##### 0. PACKAGES #####

lapply(c("tidyverse", "psych", "ggbeeswarm"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD CLEANED DATA (explicit; no "load every .rds") #####

setwd()

fig_dir <- "PATH/Figures And Plots"

baseline_analysis <- readRDS("cleaned_data/baseline_analysis.rds")
linkage_key       <- readRDS("cleaned_data/linkage_key.rds")     # all randomized
lk_analysis       <- readRDS("cleaned_data/lk_analysis.rds")     # completers only
all_hours         <- readRDS("cleaned_data/all_hours.rds")

MP_Daily      <- readRDS("cleaned_data/MP_Daily.rds")
MP_Evening    <- readRDS("cleaned_data/MP_Evening.rds")
MP_EndOfStudy <- readRDS("cleaned_data/MP_EndOfStudy.rds")
AV_daily      <- readRDS("cleaned_data/AV_daily.rds")
AV_evening    <- readRDS("cleaned_data/AV_evening.rds")
AV_end        <- readRDS("cleaned_data/AV_end.rds")

# One helper for all descriptive tables: n (non-missing), mean, sd, median, min, max
desc_stats <- function(data, value, ...) {
  data |>
    group_by(...) |>
    summarise(
      n      = sum(!is.na({{ value }})),
      mean   = mean({{ value }},   na.rm = TRUE),
      sd     = sd({{ value }},     na.rm = TRUE),
      median = median({{ value }}, na.rm = TRUE),
      min    = min({{ value }},    na.rm = TRUE),
      max    = max({{ value }},    na.rm = TRUE),
      .groups = "drop"
    )
}

##### 2. PARTICIPANT FLOW AND COMPLETERS #####

# Flow: status by app and onboarding for everyone in linkage_key
participant_flow <- linkage_key |>
  count(STATUS, app, onboarding_group)
participant_flow

# Completers = lk_analysis (STATUS == "completed"), with baseline data
completers <- baseline_analysis |>
  filter(ParticipantID %in% lk_analysis$ParticipantID) |>
  left_join(lk_analysis |> select(ParticipantID, app, onboarding_group),
            by = "ParticipantID")

stopifnot(nrow(completers) == nrow(lk_analysis))

completers |>
  summarise(
    n          = n(),
    age_mean   = mean(age, na.rm = TRUE),
    age_sd     = sd(age, na.rm = TRUE),
    age_min    = min(age, na.rm = TRUE),
    age_max    = max(age, na.rm = TRUE),
    n_male     = sum(gender == "Male",       na.rm = TRUE),
    n_female   = sum(gender == "Female",     na.rm = TRUE),
    n_nonbin   = sum(gender == "Non-Binary", na.rm = TRUE),
    n_ios      = sum(phone_os == "iOS",     na.rm = TRUE),
    n_android  = sum(phone_os == "Android", na.rm = TRUE),
    n_mPath    = sum(app == "m-Path",    na.rm = TRUE),
    n_avicenna = sum(app == "Avicenna",  na.rm = TRUE),
    n_guided      = sum(onboarding_group == "Guided",      na.rm = TRUE),
    n_independent = sum(onboarding_group == "Independent", na.rm = TRUE)
  )

# Distribution: App x Onboarding x OS, and App x Onboarding
lk_analysis |> count(app, onboarding_group, phone_os)
lk_analysis |> count(app, onboarding_group)

##### 3. HOURLY COVERAGE OF THE OBSERVATION WINDOW #####

expected_hours <- 336   # 14 days x 24 h

hours_PP <- all_hours |>
  count(ParticipantID, name = "n_hours") |>
  mutate(
    n_hours_missing = expected_hours - n_hours,
    pct_coverage    = n_hours / expected_hours * 100
  )

hours_summary <- hours_PP |>
  summarise(
    n_participants  = n(),
    mean_hours      = mean(n_hours),
    sd_hours        = sd(n_hours),
    median_hours    = median(n_hours),
    q25_hours       = quantile(n_hours, 0.25),
    q75_hours       = quantile(n_hours, 0.75),
    min_hours       = min(n_hours),
    max_hours       = max(n_hours),
    median_missing  = median(n_hours_missing),
    median_coverage = median(pct_coverage)
  )
hours_summary

##### 4. EMA ADHERENCE (BOTH APPS) #####
# adherence = completed / sent per participant. An EMA counts as completed if any of
# the three core items was answered.

ema_adherence <- function(daily, evening) {
  bind_rows(daily, evening) |>
    mutate(completed = !is.na(phone_with_youSR) |
             !is.na(current_location_SR) |
             !is.na(battery_percentage_SR)) |>
    group_by(ParticipantID) |>
    summarise(
      n_sent      = n(),
      n_completed = sum(completed),
      n_missing   = sum(!completed),
      adherence   = n_completed / n_sent * 100,
      .groups = "drop"
    )
}

EMA_adherence <- bind_rows(
  ema_adherence(MP_Daily, MP_Evening),
  ema_adherence(AV_daily, AV_evening)
) |>
  left_join(lk_analysis |> select(ParticipantID, app, onboarding_group, phone_os),
            by = "ParticipantID")

if (n_distinct(EMA_adherence$ParticipantID) != nrow(lk_analysis)) {
  warning("Not every completer has EMA rows: ",
          n_distinct(EMA_adherence$ParticipantID), " of ", nrow(lk_analysis))
}

# Sanity check on the denominator (planned: 4 prompts x 14 days = 56)
EMA_adherence |> desc_stats(n_sent, app)

desc_stats(EMA_adherence, adherence, app)
desc_stats(EMA_adherence, adherence)
desc_stats(EMA_adherence, adherence, onboarding_group)
desc_stats(EMA_adherence, adherence, phone_os)
desc_stats(EMA_adherence, adherence, app, onboarding_group)

EMA_adherence |>
  group_by(app, onboarding_group, phone_os) |>
  summarise(
    n      = n(),
    M_SD   = sprintf("%.1f (%.1f)", mean(adherence), sd(adherence)),
    Median = median(adherence),
    Range  = sprintf("%.1f\u2013%.1f", min(adherence), max(adherence)),
    .groups = "drop"
  )

# PLOT: adherence by app and onboarding (beeswarm shows overlapping points)
p_adherence <- EMA_adherence |>
  mutate(
    app_label        = if_else(app == "m-Path", "m-Path Sense", "Avicenna"),
    onboarding_group = factor(onboarding_group, levels = c("Guided", "Independent"))
  ) |>
  ggplot(aes(x = onboarding_group, y = adherence, colour = phone_os)) +
  geom_beeswarm(size = 3, alpha = 0.8, cex = 2) +
  geom_hline(yintercept = 80, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 0.6, y = 81.5, label = "80% threshold",
           size = 3, colour = "grey50") +
  scale_colour_manual(values = c("iOS" = "#2b83ba", "Android" = "#d7191c"), name = "OS") +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  facet_wrap(~app_label) +
  labs(
    title    = "EMA Adherence by App and Onboarding Group",
    subtitle = "Each point = one participant. Dashed line = 80% threshold.",
    x        = "Onboarding Group",
    y        = "EMA Adherence (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

p_adherence
ggsave(file.path(fig_dir, "ema_adherence_beeplot.png"), p_adherence,
       width = 10, height = 8, dpi = 300)

##### 5. AFFINITY FOR TECHNOLOGY INTERACTION (ATI: Q4.1_1 - Q4.1_9) #####
# 6-point scale; items 3, 6 and 8 are reverse-scored (7 - x). Raw items stay
# untouched in `completers`; only ATI_score is added.

ati_rev <- c("Q4.1_3", "Q4.1_6", "Q4.1_8")

ATI_items <- completers |>
  select(ParticipantID, Q4.1_1:Q4.1_9)

ati_range <- range(unlist(ATI_items |> select(-ParticipantID)), na.rm = TRUE)
stopifnot(ati_range[1] >= 1, ati_range[2] <= 6)

ATI_items <- ATI_items |>
  mutate(across(all_of(ati_rev), ~ 7 - .x)) |>
  mutate(ATI_score = rowMeans(across(Q4.1_1:Q4.1_9), na.rm = TRUE))

completers <- completers |>
  left_join(ATI_items |> select(ParticipantID, ATI_score), by = "ParticipantID")

mean(completers$ATI_score, na.rm = TRUE)
sd(completers$ATI_score, na.rm = TRUE)

ATI_items |> select(Q4.1_1:Q4.1_9) |> psych::alpha()

##### 6. END-OF-STUDY QUESTIONNAIRES: ONE ROW PER PARTICIPANT #####
# If a participant submitted the questionnaire more than once, keep the most
# complete submission, then the latest one (instead of an arbitrary first row).

AV_end |> count(ParticipantID) |> filter(n > 1)
MP_EndOfStudy |> count(ParticipantID) |> filter(n > 1)

AV_end_one <- AV_end |>
  mutate(n_answered = rowSums(!is.na(pick(starts_with("SUS_AV_"))))) |>
  arrange(ParticipantID, desc(n_answered), desc(response_time_utc)) |>
  distinct(ParticipantID, .keep_all = TRUE) |>
  select(-n_answered)

MP_end_one <- MP_EndOfStudy |>
  mutate(n_answered = rowSums(!is.na(pick(starts_with("SUS_MP_"))))) |>
  arrange(ParticipantID, desc(n_answered), desc(response_time_utc)) |>
  distinct(ParticipantID, .keep_all = TRUE) |>
  select(-n_answered)

stopifnot(length(intersect(AV_end_one$ParticipantID, MP_end_one$ParticipantID)) == 0)

##### 7. SYSTEM USABILITY SCALE #####

SUS_raw <- full_join(
  AV_end_one |> select(ParticipantID, starts_with("SUS_AV_")),
  MP_end_one |> select(ParticipantID, starts_with("SUS_MP_")),
  by = "ParticipantID"
)

odd_cols  <- c("SUS_AV_1","SUS_AV_3","SUS_AV_5","SUS_AV_7","SUS_AV_9",
               "SUS_MP_1","SUS_MP_3","SUS_MP_5","SUS_MP_7","SUS_MP_9")

even_cols <- c("SUS_AV_2","SUS_AV_4","SUS_AV_6","SUS_AV_8","SUS_AV_10",
               "SUS_MP_2","SUS_MP_4","SUS_MP_6","SUS_MP_8","SUS_MP_10")

# Items must be on the 1-5 response scale before scoring
sus_range <- range(unlist(SUS_raw |> select(all_of(c(odd_cols, even_cols)))), na.rm = TRUE)
stopifnot(sus_range[1] >= 1, sus_range[2] <= 5)

SUS_clean <- SUS_raw |>
  mutate(
    across(all_of(odd_cols),  ~ . - 1),
    across(all_of(even_cols), ~ 5 - .),
    SUS_AV = if_else(
      rowSums(!is.na(pick(starts_with("SUS_AV_")))) == 10,
      rowSums(pick(starts_with("SUS_AV_"))) * 2.5,
      NA_real_
    ),
    SUS_MP = if_else(
      rowSums(!is.na(pick(starts_with("SUS_MP_")))) == 10,
      rowSums(pick(starts_with("SUS_MP_"))) * 2.5,
      NA_real_
    )
  ) |>
  select(ParticipantID, SUS_AV, SUS_MP) |>
  pivot_longer(cols = c(SUS_AV, SUS_MP), names_to = "app", values_to = "SUS_score") |>
  mutate(app = recode(app, "SUS_AV" = "Avicenna", "SUS_MP" = "m-Path")) |>
  filter(!is.na(SUS_score)) |>
  left_join(lk_analysis |> select(ParticipantID, onboarding_group, phone_os),
            by = "ParticipantID")

count(SUS_clean, app)

SUS_summary <- desc_stats(SUS_clean, SUS_score, app, onboarding_group)
SUS_summary

desc_stats(SUS_clean, SUS_score, app)
desc_stats(SUS_clean, SUS_score, onboarding_group)

SUS_summary |>
  mutate(
    M_SD   = sprintf("%.1f (%.1f)", mean, sd),
    Median = median,
    Range  = sprintf("%.1f\u2013%.1f", min, max)
  ) |>
  select(app, onboarding_group, n, M_SD, Median, Range)

# Item-level SUS responses (for supplementary material)
SUS_long <- SUS_raw |>
  pivot_longer(
    cols = starts_with("SUS_"),
    names_to = c("System", ".value"),
    names_pattern = "SUS_(.+)_(\\d+)"
  ) |>
  rename_with(\(x) paste0("Question ", x), matches("^\\d+$")) |>
  select(-ParticipantID) |>
  relocate(System, .after = last_col()) |>
  filter(!if_all(starts_with("Question "), is.na))

SUS_long |> write.csv2("cleaned_data/SUS_long.csv", row.names = FALSE)

# Exploratory plot (not saved)
ggplot(SUS_clean, aes(x = app, y = SUS_score, color = app)) +
  geom_boxplot(width = 0.4, outlier.shape = NA, alpha = 0.3, color = "black") +
  geom_jitter(width = 0.1, size = 3, alpha = 0.8) +
  geom_hline(yintercept = 70, linetype = "dashed", color = "grey40") +
  labs(title = "System Usability Scores by Application", x = "", y = "SUS Score") +
  scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
  scale_color_manual(values = c("Avicenna" = "#4C72B0", "m-Path" = "#DD8452")) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(face = "bold", size = 14))

##### 8. USER EXPERIENCE (BURDEN, PRIVACY, BATTERY) #####

bat_cols <- paste0("battery_life_SR_", c("significant", "moderate", "none", "improved", "unsure"))

UX_data <- bind_rows(
  AV_end_one |> mutate(app = "Avicenna"),
  MP_end_one |> mutate(app = "m-Path")
)

UX_clean <- UX_data |>
  mutate(across(all_of(bat_cols), as.logical)) |>
  mutate(
    n_battery_selected = rowSums(across(all_of(bat_cols)), na.rm = TRUE),
    privacy = case_when(
      app == "Avicenna" ~ privacy_AV,
      app == "m-Path"   ~ privacy_MP
    ),
    battery_impact = case_when(
      battery_life_SR_significant ~ "Significant",
      battery_life_SR_moderate    ~ "Moderate",
      battery_life_SR_none        ~ "None",
      battery_life_SR_improved    ~ "Improved",
      battery_life_SR_unsure      ~ "Unsure",
      TRUE                        ~ NA_character_
    )
  )

# The battery question is multi-select: check that nobody ticked several options
count(UX_clean, n_battery_selected)

UX_long <- UX_clean |>
  select(app, burden_overall, privacy) |>
  pivot_longer(cols = c(burden_overall, privacy), names_to = "measure", values_to = "score")

desc_stats(UX_long, score, app, measure)
desc_stats(UX_long, score, measure)

UX_clean |>
  filter(!is.na(battery_impact)) |>
  count(battery_impact) |>
  mutate(pct = n / sum(n) * 100)

UX_clean |>
  filter(!is.na(battery_impact)) |>
  count(app, battery_impact) |>
  group_by(app) |>
  mutate(pct = n / sum(n) * 100) |>
  ungroup()

##### SAVE #####
# Only participant-level data that later scripts or analyses may need.
# (All summary tables above are reproduced by rerunning this script.)

saveRDS(completers,    "cleaned_data/completers.rds")      # read by 06 and 08
saveRDS(EMA_adherence, "cleaned_data/EMA_adherence.rds")
saveRDS(SUS_clean,     "cleaned_data/SUS_clean.rds")
saveRDS(UX_clean,      "cleaned_data/UX_clean.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c("completers", "EMA_adherence", "SUS_clean", "UX_clean",
          "lk_analysis", "linkage_key", "all_hours",
          "MP_Daily", "MP_Evening", "MP_EndOfStudy",
          "AV_daily", "AV_evening", "AV_end", "desc_stats")

rm(list = setdiff(ls(), keep))
