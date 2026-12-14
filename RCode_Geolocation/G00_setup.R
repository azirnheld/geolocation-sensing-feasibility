### CAPSULE PILOT - 00_setup.R ###

##### 0. PACKAGES #####

update.packages(ask = FALSE, checkBuilt = TRUE)

lapply(c("mpathsenser", "mpathr", "DBI", "tidyverse","readxl", "duckdb"),
       require, character.only = TRUE)

library(conflicted)
conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("mutate", "dplyr")

##### 1. PATHS #####

setwd()

base_path   <- "" #Insert Path Where all folders are in
raw_path    <- file.path(base_path, "RAW/PATH") #Insert the subfolder with the raw data
lab_drive   <- "/LAB/PATH" #Insert folder where lab is.

dir.create("cleaned_data", showWarnings = FALSE) #Creates a directory where the cleaned data will be saved in.

av_base_path <- file.path(
  raw_path, "FOLDER", "SUBFOLDER",
  "NAME"
)

mp_base_path <- file.path(base_path, "FOLDER", "NAME")


##### 2. QUALTRICS BASELINE #####

Baseline_Q_Raw <- read_csv(file.path(raw_path, "FOLDER",
                                     "NAME"))

df <- Baseline_Q_Raw |> slice(-(1:2))
df <- df |> arrange(StartDate) |> mutate(ParticipantID = sprintf("P%03d", row_number()))

##### 3. LINKAGE KEY #####

CAPSULE_ID_Overview <- read_delim(
  file.path(lab_drive, "FOLDERl",
            "NAME"),
  delim = ";", escape_double = FALSE, trim_ws = TRUE
)

linkage_key <- df |>
  select(ParticipantID, ResponseId, StartDate, id) |>
  mutate(
    AvicennaID   = NA_character_,
    mPathID      = NA_character_,
  ) |>
  rename(ReportId = id) |>
  left_join(
    CAPSULE_ID_Overview |>
      select(ReportId, ParticipantID,
             AvicennaID, mPathID, `Onboarding Type`, `EMA App`) |>
      mutate(across(everything(), as.character)),
    by = "ParticipantID", suffix = c("", "_new")
  ) |>
  mutate(
    ReportId         = coalesce(ReportId,     ReportId_new),
    AvicennaID       = coalesce(AvicennaID,   AvicennaID_new),
    mPathID          = coalesce(mPathID,      mPathID_new),
    onboarding_group = `Onboarding Type`,
    app              = `EMA App`
  ) |>
  select(-ends_with("_new"), -`Onboarding Type`, -`EMA App`) |>
  mutate(onboarding_group = recode(onboarding_group,
                                   "In Person" = "Guided",
                                   "Online"    = "Independent"))

df <- df |> select(-c("ResponseId", "id"))
rm(CAPSULE_ID_Overview)

##### 4. CONTACT LOG + STUDY DATES #####

Contact_Log <- read_excel(
  file.path(lab_drive, "FOLDER",
            "NAME"),
  sheet = "SHORT LOG",
  col_types = c("text", "text", "numeric", "date", "date", "date", "date",
                "text", "text", "date", "date", "text", "date", "text",
                "text", "date", "date", "date", "date", "text", "date", "date")
)

# Contact_Log start/end were typed in Amsterdam local time, but readxl labels them UTC.
# Reinterpret the clock time as Europe/Amsterdam, then convert to true UTC, so that
# all_hours, mp_dates and av_dates share the UTC clock of all sensor data.
n_na_before <- sum(is.na(Contact_Log$start_date)) + sum(is.na(Contact_Log$end_date))

Contact_Log <- Contact_Log |>
  mutate(across(c(start_date, end_date),
                ~ with_tz(force_tz(.x, tzone = "Europe/Amsterdam"), tzone = "UTC")))

stopifnot(sum(is.na(Contact_Log$start_date)) + sum(is.na(Contact_Log$end_date)) == n_na_before)

linkage_key <- linkage_key |>
  left_join(Contact_Log |> select(ParticipantID, STATUS), by = "ParticipantID")

# start_date = app installation date/time.
# mp_dates / av_dates restricted to completers only
mp_dates <- Contact_Log |>
  filter(STATUS == "completed") |>
  select(ParticipantID, start_date, end_date) |>
  left_join(linkage_key |> select(ParticipantID, mPathID), by = "ParticipantID") |>
  filter(!is.na(mPathID))

av_dates <- Contact_Log |>
  filter(STATUS == "completed") |>
  select(ParticipantID, start_date, end_date) |>
  left_join(linkage_key |> select(ParticipantID, AvicennaID), by = "ParticipantID") |>
  filter(!is.na(AvicennaID))


##### 5. AVICENNA RAW: EMA QUESTIONNAIRES #####

AV_enrollment_raw <- read_csv(file.path(av_base_path,
                                        "FOLDER",
                                        "NAME"))

AV_daily_raw <- read_csv(file.path(av_base_path,
                                   "FOLDER",
                                   "NAME"))

AV_evening_raw <- read_csv(file.path(av_base_path,
                                     "FOLDER",
                                     "NAME"))

AV_end_raw <- read_csv(file.path(av_base_path,
                                 "FOLDER",
                                 "NAME"))

AV_linkage <- AV_enrollment_raw |>
  select("Participant ID", "Device ID", "UUID") |>
  rename(AvicennaID = "Participant ID", AVDeviceID = "Device ID", AVUUID = "UUID") |>
  mutate(across(everything(), as.character))

linkage_key <- linkage_key |> left_join(AV_linkage, by = "AvicennaID")
rm(AV_linkage)

##### 6. AVICENNA RAW: SENSOR STREAMS #####
av_sensors <- list(
  Activity  = read_csv(file.path(raw_path, "Folder", "Name")),
  AppUsage  = read_csv(file.path(raw_path, "Folder", "Name")),
  Battery   = read_csv(file.path(raw_path, "Folder", "Name")),
  Location  = read_csv(file.path(raw_path, "Folder", "Name")),
  Pedometer = read_csv(file.path(raw_path, "Folder", "Name")),
  Screen    = read_csv(file.path(raw_path, "Folder", "Name"))
)


#### 6.0. Configuration ####
zip_dir <- file.path(raw_path, "Folder", "Name") 

extract_dir <- "~/av_accel_extract"

#### 6.1. Collect zips #####

zips <- list.files(zip_dir, pattern = "\\.zip$", full.names = TRUE)
print(basename(zips))            # eyeball: 9 June zips + the new one(s), no overwrites
stopifnot(length(zips) > 9)      # more than the June batch alone

n_expected_csvs <- map_dfr(zips, ~ unzip(.x, list = TRUE)) |> nrow()

### 6.2. Extract: one subfolder per zip ####

unlink(extract_dir, recursive = TRUE)
dir.create(extract_dir)
walk(zips, function(z) {
  sub <- file.path(extract_dir, tools::file_path_sans_ext(basename(z)))
  dir.create(sub)
  unzip(z, exdir = sub)
})

csvs <- list.files(extract_dir, pattern = "\\.csv$",
                   full.names = TRUE, recursive = TRUE)
stopifnot(length(csvs) == n_expected_csvs)   # guards against overwrite/collision

#### 6.3. DuckDB aggregation ####
con <- dbConnect(duckdb())
dbExecute(con, "INSTALL icu;")
dbExecute(con, "LOAD icu;")
dbExecute(con, "SET TimeZone = 'UTC';")     # record_time is +0000; bin on UTC clock

acc_glob <- file.path(path.expand(extract_dir), "**", "*.csv")

AV_acc_totals <- dbGetQuery(con, sprintf("
  SELECT CAST(user_id AS VARCHAR) AS user_id,
         COUNT(*)                 AS sensor_count
  FROM read_csv_auto('%s', union_by_name = true)
  GROUP BY 1
", acc_glob))

AV_acc_hourly <- dbGetQuery(con, sprintf("
  SELECT CAST(user_id AS VARCHAR)        AS user_id,
         date_trunc('hour', record_time) AS hour_bin,
         COUNT(*)                        AS n_obs
  FROM read_csv_auto('%s', union_by_name = true)
  GROUP BY 1, 2
", acc_glob))

dbDisconnect(con, shutdown = TRUE)

#### 6.4 Save ####

saveRDS(AV_acc_totals, "cleaned_data/AV_acc_totals.rds")
saveRDS(AV_acc_hourly, "cleaned_data/AV_acc_hourly.rds")

unlink(extract_dir, recursive = TRUE)   # reclaim disk once saved

##### 7. MPATH RAW: EMA #####

MP_EMA_raw <- read_mpath(
  file      = file.path(mp_base_path, "Name"),
  meta_data = file.path(mp_base_path, "Name")
)

##### 8. MPATH RAW: SENSOR DATABASE CONNECTION #####

db_path <- file.path(base_path, "NAME")
db <- open_db(db_path, db_name = "NAME.db")

##### 9. VALID PARTICIPANT SETS (for sensor pulls) #####

lk_analysis <- linkage_key |>
  mutate(app = case_when(
    !is.na(AvicennaID) ~ "Avicenna",
    !is.na(mPathID)    ~ "m-Path"
  )) |>
  filter(STATUS == "completed")

valid_mpath_ids    <- lk_analysis |> filter(app == "m-Path")   |> pull(mPathID)
valid_avicenna_ids <- lk_analysis |> filter(app == "Avicenna") |> pull(AvicennaID)

MP_location <- get_data(db, sensor = "Location", participant_id = valid_mpath_ids) |> collect()

MP_activity <- get_data(db, sensor = "Activity", participant_id = valid_mpath_ids) |> collect()

##### 10. HOURLY BINS GRID (all_hours) #####

all_hours <- Contact_Log |>
  filter(STATUS == "completed") |>
  select(ParticipantID, start_date, end_date) |>
  mutate(
    start_date = as.POSIXct(start_date, tz = "UTC"),
    end_date   = as.POSIXct(end_date,   tz = "UTC")
  ) |>
  filter(!is.na(start_date), !is.na(end_date)) |>
  mutate(
    start_date = floor_date(start_date, "hour"),
    end_date   = floor_date(end_date,   "hour")
  ) |>
  rowwise() |>
  mutate(hour_bin = list(seq(start_date, end_date, by = "1 hour"))) |>
  unnest(hour_bin) |>
  select(ParticipantID, hour_bin)

#### SAVE ####
saveRDS(linkage_key, "cleaned_data/linkage_key_stage0.rds")
saveRDS(Contact_Log, "cleaned_data/Contact_Log.rds")
saveRDS(all_hours,   "cleaned_data/all_hours.rds")
saveRDS(mp_dates,    "cleaned_data/mp_dates.rds")
saveRDS(av_dates,    "cleaned_data/av_dates.rds")

saveRDS(df,                "cleaned_data/qualtrics_df_raw_stage.rds")
saveRDS(AV_enrollment_raw, "cleaned_data/AV_enrollment_raw.rds")
saveRDS(AV_daily_raw,      "cleaned_data/AV_daily_raw.rds")
saveRDS(AV_evening_raw,    "cleaned_data/AV_evening_raw.rds")
saveRDS(AV_end_raw,        "cleaned_data/AV_end_raw.rds")
saveRDS(av_sensors,        "cleaned_data/av_sensors.rds")

saveRDS(MP_EMA_raw,  "cleaned_data/MP_EMA_raw.rds")
saveRDS(MP_location, "cleaned_data/MP_location.rds")
saveRDS(MP_activity, "cleaned_data/MP_activity.rds")

saveRDS(valid_mpath_ids,    "cleaned_data/valid_mpath_ids.rds")
saveRDS(valid_avicenna_ids, "cleaned_data/valid_avicenna_ids.rds")

keep <- c("linkage_key", "Contact_Log", "lk_analysis", "all_hours",
          "mp_dates", "av_dates", "df",
          "AV_enrollment_raw", "AV_daily_raw", "AV_evening_raw", "AV_end_raw",
          "av_sensors", "MP_EMA_raw", "MP_location", "MP_activity",
          "valid_mpath_ids", "valid_avicenna_ids",
          "db", "db_path", "base_path", "raw_path",
          "av_base_path", "mp_base_path", "lab_drive")

rm(list = setdiff(ls(), keep))