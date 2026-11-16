library(tidyverse)
library(haven)
library(here)
library(questionnaires)

data <- read_sav(here("0-data/raw/USE COGNET DATABASE JUNE 2026 z & tts.sav"))


# 1. calculate scores and add to dataset ----
## psqi score (ps_one_global)
# component 4: convert to string
data <- data |>
  mutate(
    ps01_one = ps01_one * 3600,
    ps01_one = seconds_to_period(ps01_one),
    ps01_one = if_else(is.na(ps01_one), NA, sprintf(
      "%02i:%02i", hour(ps01_one), minute(ps01_one)
    ))
  ) |>
  mutate(
    ps03_one = ps03_one * 3600,
    ps03_one = seconds_to_period(ps03_one),
    ps03_one = if_else(is.na(ps03_one), NA, sprintf(
      "%02i:%02i", hour(ps03_one), minute(ps03_one)
    ))
  )

# component 5: remove text to calculate score correctly
data <- data |> 
  select(-ps05j_one)

data <- psqi_compute(
  data = data,
  bedtime = ps01_one,
  min_before_sleep = ps02_one,
  risingtime = ps03_one,
  hours_sleep = ps04_one,
  no_sleep_30min = ps05a_one,
  sleepquality = ps06_one,
  medication = ps07_one,
  keep_awake = ps08_one,
  keep_enthused = ps09_one,
  sleep_troubles = matches("^ps05[b-j]2?_one$"),
  max_missing = 0,
  prefix = "ps_one_",
  keep_all = TRUE
) 

# calculate psqi score (ps_two_global) and add to dataset
# component 4: convert to string
data <- data |>
  mutate(
    ps01_two = ps01_two * 3600,
    ps01_two = seconds_to_period(ps01_two),
    ps01_two = if_else(is.na(ps01_two), NA, sprintf(
      "%02i:%02i", hour(ps01_two), minute(ps01_two)
    ))
  ) |>
  mutate(
    ps03_two = ps03_two * 3600,
    ps03_two = seconds_to_period(ps03_two),
    ps03_two = if_else(is.na(ps03_two), NA, sprintf(
      "%02i:%02i", hour(ps03_two), minute(ps03_two)
    ))
  )

# component 5: remove text to calculate score correctly
data <- data |> 
  select(-ps05j_two)

data <- psqi_compute(
  data = data,
  bedtime = ps01_two,
  min_before_sleep = ps02_two,
  risingtime = ps03_two,
  hours_sleep = ps04_two,
  no_sleep_30min = ps05a_two,
  sleepquality = ps06_two,
  medication = ps07_two,
  keep_awake = ps08_two,
  keep_enthused = ps09_two,
  sleep_troubles = matches("^ps05[b-j]2?_two$"),
  max_missing = 0,
  prefix = "ps_two_",
  keep_all = TRUE
) 

## alcohol (ce57+58+59)
data <- data |> 
  mutate(alcohol_one = ce57_one + ce58_one + ce59_one,
         alcohol_two = ce57_two + ce58_two + ce59_two)

## socioeconomic proxy (ce26/ce27)
data <- data |> 
  mutate(socioeconomic_one = ce26_one / ce27_one,
         socioeconomic_two = ce26_two / ce27_two)

# 2. select variables you need ----
## identifiers: id (record_id), wave (coggroup), age (ce15), sex (ce13), race (ce18), date (ce1)
## outcome: tremor disability score (ce54), worsened tremor in past year (ce28a)
## predictor: tremor video (tts1)
## psych covariates: depression (gds_sum), anxiety (gad7), sleep (ps_one_global), embarrassment (ce35), cognition (moca_sum)
## med covariates: current medication for tremor (ce36a), hx surgery for tremor (ce38), total meds (ce62_one), recent hospitalizations (ce71a), falls (ce69)
## social variates: livingarrangement, activity (pase_total), alcohol, smoking (ce23), fhx of tremor (ce41), socioeconomic, years of education (ce25)


data <- data |> 
  select(record_id, coggroup, ce15_one, ce15_two, ce13_one, ce18_one, ce1_one, ce1_two,
         ce54_one, ce54_two, ce28a_two, tts1, tts2, 
         gds_sum_one, gds_sum_two, gad7_one, gad7_two, ps_one_global, ps_two_global, ce35_one, ce35_two,
         moca_sum_one, moca_sum_two, ce36a_one, ce36a_two, ce38_one, ce62_one, ce62_two, 
         ce71a_one, ce71a_two, ce69_one, ce69_two,
         livingarrangement_one, livingarrangement_two, pase_total_one, pase_total_two, 
         alcohol_one, alcohol_two, ce23_one, ce41_one, socioeconomic_one, socioeconomic_two,
         ce25_one)

# 3. rename variables ----
data <- data |> 
  rename(
    id = record_id,
    wave = coggroup,
    age1 = ce15_one,
    age2 = ce15_two,
    sex = ce13_one,
    race = ce18_one,
    visit_date1 = ce1_one,
    visit_date2 = ce1_two,
    disability1 = ce54_one,
    disability2 = ce54_two,
    tremor_worse = ce28a_two,
    dep1 = gds_sum_one,
    dep2 = gds_sum_two,
    anx1 = gad7_one,
    anx2 = gad7_two,
    sleep1 = ps_one_global,
    sleep2 = ps_two_global,
    embarass1 = ce35_one,
    embarass2 = ce35_two,
    moca1 = moca_sum_one,
    moca2 = moca_sum_two,
    tremor_med1 = ce36a_one,
    tremor_med2 = ce36a_two,
    tremor_surg = ce38_one,
    total_meds1 = ce62_one,
    total_meds2 = ce62_two,
    hospitalizations1 = ce71a_one,
    hospitalizations2 = ce71a_two,
    falls1 = ce69_one,
    falls2 = ce69_one,
    living1 = livingarrangement_one,
    living2 = livingarrangement_two,
    activity1 = pase_total_one,
    activity2 = pase_total_two,
    alcohol1 = alcohol_one,
    alcohol2 = alcohol_two,
    smoking = ce23_one,
    famhx = ce41_one,
    edu = ce25_one,
    socioeconomic1 = socioeconomic_one,
    socioeconomic2 = socioeconomic_two
  )
