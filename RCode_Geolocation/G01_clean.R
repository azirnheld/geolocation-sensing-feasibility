### CAPSULE PILOT - 01_clean.R ###
# Cleans the Qualtrics baseline, splits personal/anonymous data, applies consent
# filtering, builds the final linkage objects (linkage_key, lk_analysis with
# phone_os), and cleans the Avicenna + m-Path EMA questionnaires.
#
# Input  : cleaned_data/*.rds written by 00_setup.R
# Output : see SAVE section at the bottom
#
# TIME CONVENTIONS (verified on this dataset):
#  - Sensor data (m-Path database, Avicenna sensor exports) are true UTC.
#  - Avicenna questionnaire times (Record Time etc.) are true UTC.
#    "Participant Start/End Time" are STUDY-level (one value per participant),
#    not per-EMA times.
#  - m-Path questionnaire timestamps (timeStampStart etc.) are participant LOCAL
#    clock time that R displays as UTC. True UTC = timestamp - timeZoneOffset.
#  - response_time_utc = completion time of an EMA, in true UTC, for both apps.

##### 0. PACKAGES #####

lapply(c("tidyverse", "lubridate"), require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. LOAD FROM 00_setup.R OUTPUTS #####

setwd()

df          <- readRDS("cleaned_data/qualtrics_df_raw_stage.rds")
linkage_key <- readRDS("cleaned_data/linkage_key_stage0.rds")   # stage file: safe to rerun

AV_daily_raw   <- readRDS("cleaned_data/AV_daily_raw.rds")
AV_evening_raw <- readRDS("cleaned_data/AV_evening_raw.rds")
AV_end_raw     <- readRDS("cleaned_data/AV_end_raw.rds")

MP_EMA_raw <- readRDS("cleaned_data/MP_EMA_raw.rds")

##### 2. DROP QUALTRICS SYSTEM/JUNK COLUMNS #####

cols_remove <- c("Status",
                 "Q3.4_5_TEXT",
                 "StudyID",
                 "Create a New Field or Choose from the Drop-down...",
                 "RecipientLastName", "RecipientFirstName", "RecipientEmail",
                 "ExternalReference",
                 "IPAddress", "LocationLatitude", "LocationLongitude",
                 "Q31", "DistributionChannel", "Q_DuplicateRespondent", "Q_BallotBoxStuffing")

df <- df |> select(-any_of(cols_remove))

# Response-level timing/completion columns: used only to drop them from the analysis data (they are quasi-identifying and are not analysed).
admin_cols <- c(
  "ParticipantID",
  "StartDate", "EndDate", "RecordedDate",
  "Duration (in seconds)",
  "Finished",
  "Progress")

##### 3. PARTICIPANT EXCLUSION: NON-COMPLETED & NON-CONSENT #####

df <- df |>
  mutate(Finished = as.integer(Finished)) |> filter(Finished == 1)

consent_mandatory <- c("Q2.1_1", "Q2.1_2", "Q2.1_3", "Q2.1_4", "Q2.1_5", "Q2.1_6", "Q2.1_7")
consent_optional  <- c("Q2.1_8", "Q2.1_9", "Q2.1_10", "Q2.1_11")

df <- df |>
  mutate(across(all_of(c(consent_mandatory, consent_optional)), as.integer),
         full_consent      = rowSums(across(all_of(consent_mandatory)), na.rm = TRUE) == 7,
         consent_quotes    = Q2.1_8  == 1,
         consent_audio     = Q2.1_9  == 1,
         consent_archiving = Q2.1_10 == 1,
         consent_sharing   = Q2.1_11 == 1)

df <- filter(df, full_consent) |> select(-full_consent)

##### 4. SPLIT PERSONAL VS ANONYMOUS DATA #####

personal_cols <- c(
  "ParticipantID",
  "Q2.2",
  "Q2.3_Is", "Q2.3_Name", "Q2.3_Size", "Q2.3_Id", "Q2.3_Type",
  "Q3.1",
  "Q3.2", "Q3.2_2_TEXT",
  "Q3.5", "Q3.5_1_TEXT",
  "Q3.6", "Q3.6_1_TEXT",
  "Q3.7", "Q3.7_1_TEXT",
  "pEmail"
)

personal_data <- df |> select(any_of(personal_cols))

df <- df |> select(-any_of(setdiff(personal_cols, "ParticipantID")))

# Data minimisation: the only downstream use is address geocoding (06), so only
# the three address fields are kept for saving. Emails, names etc. are not saved.
personal_data <- personal_data |>
  select(ParticipantID, any_of(c("Q3.5_1_TEXT", "Q3.6_1_TEXT", "Q3.7_1_TEXT")))

##### 5. BASELINE ANALYSIS DATA #####

df <- df |> select(-any_of(setdiff(admin_cols, "ParticipantID")))

baseline_analysis <- df |>
  mutate(
    age      = as.integer(Q3.3),
    gender   = recode(as.character(Q3.4),
                      "1" = "Male", "2" = "Female", "3" = "Non-Binary", "4" = "Prefer Not To Say"),
    phone_os = recode(as.character(Q3.9), "1" = "Android", "2" = "iOS")
  ) |>
  mutate(across(Q4.1_1:Q4.1_9, as.numeric))

##### 6. FINAL LINKAGE OBJECTS #####
# linkage_key = all randomized participants (use for participant flow/attrition)
# lk_analysis = completers only, with app + phone_os (use for all analyses)

linkage_key <- linkage_key |>
  select(-any_of("phone_os")) |>
  left_join(baseline_analysis |> select(ParticipantID, phone_os), by = "ParticipantID")

lk_analysis <- linkage_key |>
  mutate(app_from_ids = case_when(
    !is.na(AvicennaID) &  is.na(mPathID)    ~ "Avicenna",
    !is.na(mPathID)    &  is.na(AvicennaID) ~ "m-Path"
  )) |>
  filter(STATUS == "completed")

# Compare the app label from the ID overview with the one derived from the IDs
print(count(lk_analysis, app, app_from_ids))

lk_analysis <- lk_analysis |>
  mutate(app = app_from_ids) |>
  select(-app_from_ids)

stopifnot(
  nrow(lk_analysis) == 26,                       # completers
  !anyNA(lk_analysis$app),
  !anyNA(lk_analysis$phone_os),
  !anyNA(lk_analysis$onboarding_group),
  all(lk_analysis$ParticipantID %in% baseline_analysis$ParticipantID)
)

##### 7. AVICENNA EMA CLEANING #####
# Daily/evening/end are separate files. Multi-select questions already arrive as
# binary columns from Avicenna. All Avicenna times are true UTC.

system_cols_AV <- c(
  "Participant Label", "Unanswered Status",
  "Activity Version", "Triggering Logic ID", "Triggering Logic Type",
  "Status", "Participant Status", "UUID"
)

clean_avicenna <- function(df, source_label) {
  df |>
    rename(AvicennaID = "Participant ID") |>
    mutate(AvicennaID = as.character(AvicennaID)) |>
    left_join(
      linkage_key |>
        filter(!is.na(AvicennaID)) |>
        select(ParticipantID, AvicennaID),
      by = "AvicennaID"
    ) |>
    select(-matches("Metadata")) |>
    select(-any_of(c("Device ID", "Device Manufacturer", "Device Model",
                     "Device Last Used", "Device App Version",
                     "Device App Update Date"))) |>
    select(-any_of(system_cols_AV)) |>
    select(-AvicennaID) |>
    mutate(across(c("Session Scheduled Time", "Participant Start Time",
                    "Participant End Time", "Prompt Time",
                    "Record Time", "Expiry Time"),
                  as_datetime)) |>
    mutate(source = source_label) |>
    rename(
      duration_scheduled_to_completion_sec     = "Duration (seconds) from scheduled to completion time",
      duration_firstresponse_to_completion_sec = "Duration (seconds) from first response to completion time"
    ) |>
    relocate(ParticipantID, source)
}

# "Participant Start/End Time" are study-level (constant per participant), so they
# are NOT called session_start/stop_time. record_time = completion time of the EMA.
rename_av_timing <- function(df) {
  df |>
    rename(
      session_scheduled_time = `Session Scheduled Time`,
      participant_start_time = `Participant Start Time`,
      participant_end_time   = `Participant End Time`,
      prompt_time            = `Prompt Time`,
      record_time            = `Record Time`,
      expiry_time            = `Expiry Time`
    ) |>
    mutate(response_time_utc = record_time)
}

AV_daily <- AV_daily_raw |>
  clean_avicenna("daily") |>
  rename(
    moving_time_SR                  = moving_percentage_SR,
    appfailure_description          = `app_failure_description...52`,
    current_location_SR_other_text  = current_location_SRother,
    phone_location_SR_pocket        = `[4_MAQ_1] Pocket`,
    phone_location_SR_bag           = `[4_MAQ_2] Bag/Purse`,
    phone_location_SR_inhand        = `[4_MAQ_3] In Hand`,
    phone_location_SR_body          = `[4_MAQ_4] Attached to body`,
    phone_location_SR_other         = `[4_MAQ_5] Other namely`,
    phone_location_SR_desk          = `[4_MAQ_6] Close to me (on desk dinner table etc)`,
    phone_location_SR_other_text    = phone_location_SRother,
    mobility_activity_SR_walking    = `[7_MAQ_1] Walking`,
    mobility_activity_SR_running    = `[7_MAQ_2] Running`,
    mobility_activity_SR_cycling    = `[7_MAQ_3] Cycling`,
    mobility_activity_SR_driving    = `[7_MAQ_4] Driving a car`,
    mobility_activity_SR_sitting    = `[7_MAQ_5] Sitting`,
    mobility_activity_SR_other      = `[7_MAQ_6] Other namely`,
    mobility_activity_SR_other_text = mobility_activity_SRother,
    app_usage_SR_social             = `[9_MAQ_1] Communication & Social (e.g. WhatsApp Instagram Ti`,
    app_usage_SR_productivity       = `[9_MAQ_2] Productivity & Work (e.g. Calendar Google Docs Sla`,
    app_usage_SR_media              = `[9_MAQ_3] Media & Entertainment (e.g. YouTube Spotify Netfli`,
    app_usage_SR_navigation         = `[9_MAQ_4] Navigation & Travel (e.g. Google Maps Uber public`,
    app_usage_SR_health             = `[9_MAQ_5] Health & Fitness (e.g. Fitbit Headspace Strava App`,
    app_usage_SR_shopping           = `[9_MAQ_6] Shopping & Finance (e.g. Amazon PayPal food delive`,
    app_usage_SR_games              = `[9_MAQ_7] Games (e.g. Candy Crush Clash of Clans)`,
    app_usage_SR_utilities          = `[9_MAQ_8] Utilities Administration & Tools (e.g. Camera Cloc`,
    app_usage_SR_other              = `[9_MAQ_9] Other namely`,
    app_usage_SR_none               = `[9_MAQ_10] I did not use any apps`,
    app_usage_SR_other_text         = app_usage_SRother
  ) |>
  select(-`app_failure_description...53`) |>
  rename_av_timing()

AV_evening <- AV_evening_raw |>
  clean_avicenna("evening") |>
  rename(
    moving_time_SR                  = moving_percentage_SR,
    appfailure_description          = `app_failure_description...52`,
    daily_stress_level              = `[17_VAS] Stress_level_day`,
    positive_event                  = `positive_event...63`,
    current_location_SR_other_text  = current_location_SRother,
    phone_location_SR_pocket        = `[4_MAQ_1] Pocket`,
    phone_location_SR_bag           = `[4_MAQ_2] Bag/Purse`,
    phone_location_SR_inhand        = `[4_MAQ_3] In Hand`,
    phone_location_SR_body          = `[4_MAQ_4] Attached to body`,
    phone_location_SR_desk          = `[4_MAQ_5] Close to me (on desk dinner table etc)`,
    phone_location_SR_other         = `[4_MAQ_6] Other namely`,
    phone_location_SR_other_text    = phone_location_SRother,
    mobility_activity_SR_walking    = `[7_MAQ_1] Walking`,
    mobility_activity_SR_running    = `[7_MAQ_2] Running`,
    mobility_activity_SR_cycling    = `[7_MAQ_3] Cycling`,
    mobility_activity_SR_driving    = `[7_MAQ_4] Driving a car`,
    mobility_activity_SR_sitting    = `[7_MAQ_5] Sitting`,
    mobility_activity_SR_other      = `[7_MAQ_6] Other namely`,
    mobility_activity_SR_other_text = mobility_activity_SRother,
    app_usage_SR_social             = `[9_MAQ_1] Communication & Social (e.g. WhatsApp Instagram Ti`,
    app_usage_SR_productivity       = `[9_MAQ_2] Productivity & Work (e.g. Calendar Google Docs Sla`,
    app_usage_SR_media              = `[9_MAQ_3] Media & Entertainment (e.g. YouTube Spotify Netfli`,
    app_usage_SR_navigation         = `[9_MAQ_4] Navigation & Travel (e.g. Google Maps Uber public`,
    app_usage_SR_health             = `[9_MAQ_5] Health & Fitness (e.g. Fitbit Headspace Strava App`,
    app_usage_SR_shopping           = `[9_MAQ_6] Shopping & Finance (e.g. Amazon PayPal food delive`,
    app_usage_SR_games              = `[9_MAQ_7] Games (e.g. Candy Crush Clash of Clans)`,
    app_usage_SR_utilities          = `[9_MAQ_8] Utilities Administration & Tools (e.g. Camera Cloc`,
    app_usage_SR_other              = `[9_MAQ_9] Other namely`,
    app_usage_SR_none               = `[9_MAQ_10] I did not use any apps`,
    app_usage_SR_other_text         = app_usage_SRother,
    stress_contributor_events       = `[18_MAQ_1] Click here to describe what contributed to your st`,
    stress_contributor_none         = `[18_MAQ_2] I did not feel stressed today`,
    stress_contributor_unknown      = `[18_MAQ_3] I don't know why I was/am stressed`,
    stress_contributor_followup     = `[22_AUT] Stress_contributor_followup`,
    stress_coping_ext_nothing       = `[21_MAQ_1] Nothing`,
    stress_coping_ext_solution      = `[21_MAQ_2] Came up with a solution`,
    stress_coping_ext_ruminating    = `[21_MAQ_3] Worried or kept ruminating`,
    stress_coping_ext_positive      = `[21_MAQ_4] Looked at it from a positive angle`,
    stress_coping_ext_accept        = `[21_MAQ_5] Tried to accept it`,
    stress_coping_ext_talked        = `[21_MAQ_6] Talked about it (in person by phone or on social m`,
    stress_coping_ext_distracted    = `[21_MAQ_7] Distracted myself (eg. by doing something else)`,
    stress_coping_ext_relaxed       = `[21_MAQ_8] Tried to calm/relax myself`,
    stress_coping_ext_expressed     = `[21_MAQ_9] Expressed my feelings (e.g. cried or swore)`,
    stress_coping_ext_hid           = `[21_MAQ_10] Hid my feelings`,
    stress_coping_ext_substance     = `[21_MAQ_11] I ate drank or smoked something`,
    stress_coping_ext_other         = `[21_MAQ_12] Other namely...`,
    stress_coping_ext_other_text    = `[23_FFT] Coping_ext_other`
  ) |>
  select(
    -`app_failure_description...53`,
    -`positive_event...64`,
    -`[22_AUT] Stress_contributor_followup - Response File Local Relative Path`
  ) |>
  rename_av_timing()

# TapCounter items (SUS*_T, bothered_T) are not analysed and are dropped here.
AV_end <- AV_end_raw |>
  clean_avicenna("end") |>
  select(-matches("^SUS[0-9]+_T$"), -starts_with("bothered_T")) |>
  rename(
    SUS_AV_1  = SUS1_A,  SUS_AV_2  = SUS2_A,
    SUS_AV_3  = SUS3_A,  SUS_AV_4  = SUS4_A,
    SUS_AV_5  = SUS5_A,  SUS_AV_6  = SUS6_A,
    SUS_AV_7  = SU7_A,
    SUS_AV_8  = SUS8_A,  SUS_AV_9  = SUS9_A,
    SUS_AV_10 = SUS10_A,
    bothered_AV = `bothered_avicenna...50`,
    privacy_AV  = privacy_av
  ) |>
  rename_with(
    ~ case_when(
      startsWith(., "[31_MAQ_1]") ~ "battery_life_SR_significant",
      startsWith(., "[31_MAQ_2]") ~ "battery_life_SR_moderate",
      startsWith(., "[31_MAQ_3]") ~ "battery_life_SR_none",
      startsWith(., "[31_MAQ_4]") ~ "battery_life_SR_improved",
      startsWith(., "[31_MAQ_5]") ~ "battery_life_SR_unsure",
      TRUE ~ .
    )
  ) |>
  select(
    -`bothered_avicenna...51`,
    -`[30_FFT] Closure`,
    -Location
  ) |>
  rename_av_timing()

##### 8. M-PATH EMA CLEANING #####

expand_mc_to_binary <- function(df, index_col, new_col_prefix, index_map) {
  for (idx in names(index_map)) {
    col_name <- paste0(new_col_prefix, "_", index_map[idx])
    df <- df |>
      mutate(!!col_name := map_lgl(
        .data[[index_col]],
        ~if (is.null(.x) || all(is.na(.x))) NA
        else as.integer(idx) %in% .x
      ))
  }
  df
}

extract_other_text <- function(index_col, string_col, other_index) {
  map2_chr(index_col, string_col, function(idx, str) {
    if (is.null(idx) || all(is.na(idx))) return(NA_character_)
    pos <- which(idx == other_index)
    if (length(pos) == 0) NA_character_ else str[[pos]]
  })
}

extract_single <- function(index_col) {
  map_int(index_col, ~if (is.null(.x) || all(is.na(.x))) NA_integer_ else .x[[1]])
}

phone_location_map <- c(
  "1" = "pocket", "2" = "bag",     "3" = "inhand",
  "4" = "body",   "5" = "desk",    "6" = "other"
)

mobility_activity_map <- c(
  "1" = "walking", "2" = "running",  "3" = "cycling",
  "4" = "driving", "5" = "sitting",  "6" = "other"
)

app_usage_map <- c(
  "1" = "social",       "2" = "productivity", "3" = "media",
  "4" = "navigation",   "5" = "health",       "6" = "shopping",
  "7" = "games",        "8" = "utilities",    "9" = "other",
  "10" = "none"
)

stress_contributor_map <- c(
  "1" = "events", "2" = "none", "3" = "unknown"
)

stress_coping_ext_map <- c(
  "1"  = "nothing",    "2"  = "solution",   "3"  = "ruminating",
  "4"  = "positive",   "5"  = "accept",     "6"  = "talked",
  "7"  = "distracted", "8"  = "relaxed",    "9"  = "expressed",
  "10" = "hid",        "11" = "substance",  "12" = "other"
)

battery_life_map <- c(
  "1" = "significant", "2" = "moderate", "3" = "none",
  "4" = "improved",    "5" = "unsure"
)

# m-Path timestamps are participant-LOCAL clock time displayed as UTC.
# True UTC = timestamp - timeZoneOffset (verified against GPS timestamps).
mp_to_utc <- function(ts, offset) as_datetime(ts - offset)

MP_EMA <- MP_EMA_raw |>
  left_join(
    linkage_key |> select(ParticipantID, mPathID) |> mutate(mPathID = as.integer(mPathID)),
    by = c("connectionId" = "mPathID")
  ) |>
  filter(!is.na(ParticipantID)) |>
  relocate(ParticipantID) |>
  mutate(
    session_scheduled_time = mp_to_utc(timeStampScheduled, timeZoneOffset),
    prompt_time            = mp_to_utc(timeStampSent,      timeZoneOffset),
    session_start_time     = mp_to_utc(timeStampStart,     timeZoneOffset),
    session_stop_time      = mp_to_utc(timeStampStop,      timeZoneOffset),
    response_time_utc      = session_stop_time
  ) |>
  mutate(
    # explicit units: as.integer() on a bare difftime would silently use mins/hours
    duration_scheduled_to_completion_sec     = as.integer(difftime(session_stop_time, session_scheduled_time, units = "secs")),
    duration_firstresponse_to_completion_sec = as.integer(difftime(session_stop_time, session_start_time,     units = "secs"))
  ) |>
  mutate(
    current_location_SR   = extract_single(current_location_SR_multipleChoice_index),
    moving_time_SR        = extract_single(moving_time_SR_multipleChoice_index),
    phone_connectivity_SR = extract_single(phone_connectivity_SR_multipleChoice_index)
  ) |>
  mutate(
    current_location_SR_other_text  = extract_other_text(
      current_location_SR_multipleChoice_index,
      current_location_SR_multipleChoice_string, 11L),
    phone_location_SR_other_text    = extract_other_text(
      phone_location_SR_multipleChoice_index,
      phone_location_SR_multipleChoice_string, 6L),
    mobility_activity_SR_other_text = extract_other_text(
      mobility_activity_SR_multipleChoice_index,
      mobility_activity_SR_multipleChoice_string, 6L),
    app_usage_SR_other_text         = extract_other_text(
      app_usage_SR_multipleChoice_index,
      app_usage_SR_multipleChoice_string, 9L),
    stress_coping_ext_other_text    = extract_other_text(
      coping_ext_multipleChoice_index,
      coping_ext_multipleChoice_string, 12L),
    stress_contributor_followup     = map_chr(
      stressors_multipleChoice_string,
      ~if (is.null(.x) || all(is.na(.x))) NA_character_
      else paste(.x, collapse = "; "))
  ) |>
  mutate(
    bothered_MP = map_chr(bothered_MP_multipleChoice_index,
                          ~if (is.null(.x) || all(is.na(.x))) NA_character_
                          else if (.x[[1]] == 1L) "Yes" else "No")
  ) |>
  expand_mc_to_binary("phone_location_SR_multipleChoice_index",    "phone_location_SR",    phone_location_map) |>
  expand_mc_to_binary("mobility_activity_SR_multipleChoice_index", "mobility_activity_SR", mobility_activity_map) |>
  expand_mc_to_binary("app_usage_SR_multipleChoice_index",         "app_usage_SR",         app_usage_map) |>
  expand_mc_to_binary("stressors_multipleChoice_index",            "stress_contributor",   stress_contributor_map) |>
  expand_mc_to_binary("coping_ext_multipleChoice_index",           "stress_coping_ext",    stress_coping_ext_map) |>
  expand_mc_to_binary("battery_life_multipleChoice_index",         "battery_life_SR",      battery_life_map) |>
  select(-ends_with("_multipleChoice_index"),
         -ends_with("_multipleChoice_string"),
         -ends_with("_multipleChoice_likert")) |>
  select(-any_of(c(
    "connectionId", "legacyCode", "code", "alias", "initials", "accountCode",
    "participant_ID_open", "scheduledBeepId", "sentBeepId",
    "reminderForOriginalSentBeepId", "questionListLabel", "fromProtocolName",
    "timeStampScheduled", "timeStampSent", "timeStampStart", "timeStampStop",
    "originalTimeStampSent", "timeZoneOffset", "deltaUTC",
    "label_ID7b_basic", "label_55XU_basic", "label_DG50_basic",
    "label_ID7bEN_basic", "label_55XUEN_basic", "label_DG50EN_basic",
    "Intro_basic", "Instructions_basic", "What to Expect_basic",
    "CAPSULENL_followUp", "ENGLISHCAPSULE_followUp",
    "end_info_basic", "SUS_MPath_basic", "SUS_TC_basic", "done_end_basic",
    "system_devspecs_devicespecs", "system_devspecs_devicespecs-modelAndOs"
  ))) |>
  rename(
    source                 = questionListName,
    phone_with_youSR       = phone_with_youSR_yesno,
    battery_percentage_SR  = battery_percentage_SR_sliderNeutralPos,
    charging_state_SR      = charging_state_SR_yesno,
    app_failure_SR         = app_failure_yesno,
    appfailure_description = appfailure_description_open,
    daily_stress_level     = day_stress_sliderNeutralPos,
    day_stress_line        = day_stress_line_continuousLine,
    stress_coping          = handle_unpleasant_sliderNeutralPos,
    positive_event         = positive_open,
    SUS_MP_1  = SUS_MP1_sliderNeutralPos,  SUS_MP_2  = SUS_MP2_sliderNeutralPos,
    SUS_MP_3  = SUS_MP3_sliderNeutralPos,  SUS_MP_4  = SUS_MP4_sliderNeutralPos,
    SUS_MP_5  = SUS_MP5_sliderNeutralPos,  SUS_MP_6  = SUS_MP6_sliderNeutralPos,
    SUS_MP_7  = SUS_MP7_sliderNeutralPos,  SUS_MP_8  = SUS_MP8_sliderNeutralPos,
    SUS_MP_9  = SUS_MP9_sliderNeutralPos,  SUS_MP_10 = SUS_MP10_sliderNeutralPos,
    privacy_MP     = privacyInvasive_MP_sliderNeutralPos,
    burden_overall = burdensome_sliderNeutralPos,
    burden_FU      = burdensome_expl_open
  )

daily_evening_cols <- c(
  "ParticipantID", "source", "session_scheduled_time", "session_start_time",
  "session_stop_time", "prompt_time", "response_time_utc",
  "duration_scheduled_to_completion_sec", "duration_firstresponse_to_completion_sec",
  "phone_with_youSR", "current_location_SR", "current_location_SR_other_text",
  "phone_location_SR_pocket", "phone_location_SR_bag", "phone_location_SR_inhand",
  "phone_location_SR_body", "phone_location_SR_desk", "phone_location_SR_other",
  "phone_location_SR_other_text", "moving_time_SR",
  "mobility_activity_SR_walking", "mobility_activity_SR_running",
  "mobility_activity_SR_cycling", "mobility_activity_SR_driving",
  "mobility_activity_SR_sitting", "mobility_activity_SR_other",
  "mobility_activity_SR_other_text",
  "app_usage_SR_social", "app_usage_SR_productivity", "app_usage_SR_media",
  "app_usage_SR_navigation", "app_usage_SR_health", "app_usage_SR_shopping",
  "app_usage_SR_games", "app_usage_SR_utilities", "app_usage_SR_other",
  "app_usage_SR_none", "app_usage_SR_other_text",
  "phone_connectivity_SR", "battery_percentage_SR", "charging_state_SR",
  "app_failure_SR", "appfailure_description"
)

evening_only_cols <- c(
  "daily_stress_level", "day_stress_line",
  "stress_contributor_events", "stress_contributor_none",
  "stress_contributor_unknown", "stress_contributor_followup",
  "stress_coping",
  "stress_coping_ext_nothing", "stress_coping_ext_solution",
  "stress_coping_ext_ruminating", "stress_coping_ext_positive",
  "stress_coping_ext_accept", "stress_coping_ext_talked",
  "stress_coping_ext_distracted", "stress_coping_ext_relaxed",
  "stress_coping_ext_expressed", "stress_coping_ext_hid",
  "stress_coping_ext_substance", "stress_coping_ext_other",
  "stress_coping_ext_other_text", "positive_event"
)

end_cols <- c(
  "ParticipantID", "source", "session_scheduled_time", "session_start_time",
  "session_stop_time", "prompt_time", "response_time_utc",
  "duration_scheduled_to_completion_sec", "duration_firstresponse_to_completion_sec",
  "SUS_MP_1", "SUS_MP_2", "SUS_MP_3", "SUS_MP_4", "SUS_MP_5",
  "SUS_MP_6", "SUS_MP_7", "SUS_MP_8", "SUS_MP_9", "SUS_MP_10",
  "bothered_MP", "privacy_MP",
  "burden_overall", "burden_FU",
  "battery_life_SR_significant", "battery_life_SR_moderate",
  "battery_life_SR_none", "battery_life_SR_improved", "battery_life_SR_unsure"
)

# select(any_of()) drops misspelled/missing columns silently, so report them.
missing_cols <- setdiff(c(daily_evening_cols, evening_only_cols, end_cols), names(MP_EMA))
if (length(missing_cols) > 0) {
  warning("m-Path columns not found in MP_EMA: ", paste(missing_cols, collapse = ", "))
}

MP_Daily      <- MP_EMA |> filter(source == "Daily Questionnaire")        |> select(any_of(daily_evening_cols))
MP_Evening    <- MP_EMA |> filter(source == "Daily Evening")              |> select(any_of(c(daily_evening_cols, evening_only_cols)))
MP_EndOfStudy <- MP_EMA |> filter(source == "End of Study Questionnaire") |> select(any_of(end_cols))

##### 9. RESTRICT EMA TABLES TO COMPLETERS + CHECKS #####
# Analyses use the completers only (n = 26); this also removes withdrawn
# participants and any unlinked rows.

ids <- lk_analysis$ParticipantID

MP_Daily      <- MP_Daily      |> filter(ParticipantID %in% ids)
MP_Evening    <- MP_Evening    |> filter(ParticipantID %in% ids)
MP_EndOfStudy <- MP_EndOfStudy |> filter(ParticipantID %in% ids)
AV_daily      <- AV_daily      |> filter(ParticipantID %in% ids)
AV_evening    <- AV_evening    |> filter(ParticipantID %in% ids)
AV_end        <- AV_end        |> filter(ParticipantID %in% ids)

stopifnot(nrow(MP_Daily) > 0, nrow(MP_Evening) > 0, nrow(MP_EndOfStudy) > 0,
          nrow(AV_daily) > 0, nrow(AV_evening) > 0, nrow(AV_end) > 0)

# Quick overview: rows and participants per table
bind_rows(
  tibble(table = "MP_Daily",      n_rows = nrow(MP_Daily),      n_participants = n_distinct(MP_Daily$ParticipantID)),
  tibble(table = "MP_Evening",    n_rows = nrow(MP_Evening),    n_participants = n_distinct(MP_Evening$ParticipantID)),
  tibble(table = "MP_EndOfStudy", n_rows = nrow(MP_EndOfStudy), n_participants = n_distinct(MP_EndOfStudy$ParticipantID)),
  tibble(table = "AV_daily",      n_rows = nrow(AV_daily),      n_participants = n_distinct(AV_daily$ParticipantID)),
  tibble(table = "AV_evening",    n_rows = nrow(AV_evening),    n_participants = n_distinct(AV_evening$ParticipantID)),
  tibble(table = "AV_end",        n_rows = nrow(AV_end),        n_participants = n_distinct(AV_end$ParticipantID))
)

##### SAVE #####

saveRDS(personal_data,     "cleaned_data/personal_data.rds")   # addresses only (for 06)
saveRDS(baseline_analysis, "cleaned_data/baseline_analysis.rds")
saveRDS(linkage_key,       "cleaned_data/linkage_key.rds")     # FINAL (all randomized, with phone_os)
saveRDS(lk_analysis,       "cleaned_data/lk_analysis.rds")     # FINAL (completers only)

saveRDS(MP_Daily,      "cleaned_data/MP_Daily.rds")
saveRDS(MP_Evening,    "cleaned_data/MP_Evening.rds")
saveRDS(MP_EndOfStudy, "cleaned_data/MP_EndOfStudy.rds")

saveRDS(AV_daily,   "cleaned_data/AV_daily.rds")
saveRDS(AV_evening, "cleaned_data/AV_evening.rds")
saveRDS(AV_end,     "cleaned_data/AV_end.rds")

##### CLEANUP ENVIRONMENT #####

keep <- c(
  "personal_data", "baseline_analysis", "linkage_key", "lk_analysis",
  "MP_Daily", "MP_Evening", "MP_EndOfStudy",
  "AV_daily", "AV_evening", "AV_end",
  "expand_mc_to_binary", "extract_other_text", "extract_single"
)

rm(list = setdiff(ls(), keep))
