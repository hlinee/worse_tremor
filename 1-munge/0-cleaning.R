library(tidyverse)
library(haven)
library(here)
library(questionnaires)

data <- read_sav(here("0-data/raw/USE COGNET DATABASE JUNE 2026 z & tts.sav"))
supp_data <- read_sav(here("0-data/raw/thedata.sav"))

# 1. select variables you need ----
# identifiers: id (record_id), wave (coggroup), age (ce15), sex (ce13), race (ce18), date (ce1)
# outcome: tremor disability score (ce54), worsened tremor in past year (ce28a)
# predictor: tremor video (tts1)
# psych covariates: depression (gds_sum), anxiety (gad7), sleep (starts_with(ps)), embarrassment (ce35), cognition (moca_sum)
# med covariates: current medication for tremor (ce36a), daily med (ce37), hx surgery for tremor (ce38),
# total meds (ce62_one), recent hospitalizations (ce71a), falls (ce69)
# social variates: livingarrangement, activity (pase_total), alcohol(ce57, ce58, ce59),
# smoking (ce23), fhx of tremor (ce41), socioeconomic (ce26, 27), years of education (ce25)

data <- data |>
  select(record_id, coggroup, starts_with("ce15"), starts_with("ce13"), starts_with("ce18"), starts_with("ce1_"), 
         starts_with("ce54"), starts_with("ce28a"),
         matches("tts\\d", ignore.case = FALSE), 
         starts_with("gds_sum"), starts_with("gad7"), starts_with("ps"), starts_with("ce35"), 
         matches("^moca_sum_(one|two|three|four|five|six)$"),
         starts_with("ce36a"), starts_with("ce37"), starts_with("ce38_"), 
         starts_with("ce62_"), starts_with("ce71a_"), starts_with("ce69_"),
         starts_with("livingarrangement"), starts_with("pase_total"), matches("^ce5[7-9]"),
         starts_with("ce23"), starts_with("ce41_"), matches("ce2[6:7]"), starts_with("ce25_")
  )
         


# 2. make long ----

waves <- c("one", "two", "three", "four", "five", "six")

# give tts1...tts6 same suffix
data <- data |> 
  rename_with(~ paste0("tts_", waves[parse_number(.)]),
              matches("^tts[1-6]$")) |> 
  pivot_longer(cols = ends_with(paste0("_", waves)),
               names_to = c(".value", "visit"),
               names_pattern = paste0("^(.+)_(", paste(waves, collapse = "|"), ")$")) |> 
  mutate(visit = match(visit, waves))


# 3. calculate scores ----
# psqi score
# component 4: convert to string
data <- data |>
  mutate(
    ps01 = ps01 * 3600,
    ps01 = seconds_to_period(ps01),
    ps01 = if_else(is.na(ps01), NA, sprintf(
      "%02i:%02i", hour(ps01), minute(ps01)))
    ) |> 
  mutate(
    ps03 = ps03 * 3600,
    ps03 = seconds_to_period(ps03),
    ps03 = if_else(is.na(ps03), NA, sprintf(
      "%02i:%02i", hour(ps03), minute(ps03)
    ))
  )

# component 5: remove text to calculate score correctly
data <- data |>
  select(-ps05j)

# calculate psqi score
data <- psqi_compute(
  data = data,
  bedtime = ps01,
  min_before_sleep = ps02,
  risingtime = ps03,
  hours_sleep = ps04,
  no_sleep_30min = ps05a,
  sleepquality = ps06,
  medication = ps07,
  keep_awake = ps08,
  keep_enthused = ps09,
  sleep_troubles = matches("^ps05[b-j]2?$"),
  max_missing = 0,
  prefix = "psqi_",
  keep_all = TRUE
)

# remove psqi components
data <- data |> 
  select(-(ps01:psqi_complete),
         -(psqi_comp1_quality:psqi_comp7_tired)
  ) |> 
  relocate(psqi_global, .after = gad7)

# calculate alcohol (ce57+58+59)
data <- data |>
  mutate(alcohol = ce57 + ce58 + ce59,
         .keep = "unused",
         .after = pase_total)

# socioeconomic proxy (ce26/ce27)
data <- data |>
  mutate(socioeconomic = ce26 / ce27,
         .keep = "unused",
         .after = ce41)

# delete extra variables
data <- data |> 
  select(-(gad7_impairment:gad7_complete))

# 4. merge ucla/neo with table ----
supp_data <- supp_data |> 
  select(record_id, redcap_event_name, ucla_total, neo_n, neo_n_t)

supp_data <- supp_data |> 
  rename(visit = redcap_event_name) |> 
  mutate(visit = parse_number(visit)) 

supp_data <- supp_data |>
  summarize(across(everything(), ~ first(na.omit(.))), .by = c(record_id, visit))

# join tables
merged_data <- full_join(data, supp_data, by = c("record_id", "visit"))


# 5. rename variables ----
merged_data <- merged_data |>
  rename(
    id = record_id,
    wave = coggroup,
    age = ce15,
    sex = ce13,
    race = ce18,
    visit_date = ce1,
    disability = ce54,
    tremor_worse = ce28a,
    embarass = ce35,
    tremor_med = ce36a,
    daily_med = ce37,
    tremor_surg = ce38,
    total_meds = ce62,
    hospitalizations = ce71a,
    falls = ce69,
    smoking = ce23,
    famhx = ce41,
    edu = ce25
  )
# 6. recode variables ----
merged_data <- merged_data |>
  mutate(across(id, as.integer)) |> 
  mutate(across(c(wave, visit, sex, race, tremor_worse, embarass, tremor_med, daily_med, tremor_surg, hospitalizations, livingarrangement, famhx), as_factor))

# drop "do not know" level (n = 0)
merged_data <- merged_data |> 
  mutate(across(c(tremor_worse, embarass, tremor_med, daily_med, hospitalizations),
                fct_drop))
  
# merge variables for sparsity
merged_data <- merged_data |>
  mutate(
    tremor_med = fct_collapse(tremor_med, "No" = "No", other_level = "Yes"),
    race = fct_collapse(race, "White" = "White", other_level = "Non-White"),
    tremor_surg = fct_collapse(tremor_surg, "No" = "No", other_level = "Yes"),
    livingarrangement = fct_collapse(
      livingarrangement,
      "Independent" = c(
        "Living independently",
        "Living independently and caring for another person (e.g. spouse)",
        "Living independently with spouse"
      ),
      "Assisted" = c(
        "Living with adult family member",
        "Assisted living because of own medical issues",
        "Assisted living because of spouses medical issues"
      ),
      other_level = "Nursing home"
    ),
    famhx = fct_collapse(famhx, "No" = "No", other_level = "Yes")
  )

# apply log to falls
merged_data <- merged_data |> 
  mutate(falls = log(falls + 1))

# 7. fix missing ---- 

merged_data <- merged_data |> 
  filter(!is.na(visit_date))

merged_data <- merged_data |> 
  group_by(id) |> 
  fill(sex, race, edu, .direction = "downup") |> 
  ungroup()
  
# for famhx, if any "yes" then yes throughout
merged_data <- merged_data |> 
  group_by(id) |> 
  mutate(famhx = factor(case_when(
    any(famhx == "Yes", na.rm = TRUE) ~ "Yes",
    any(famhx == "No", na.rm = TRUE) ~ "No"),
    levels = c("No", "Yes"))) |> 
  ungroup()

# 8. new vars ----
# calculate change in disability and tremor score from prior visit
merged_data <- merged_data |>
  group_by(id) |>
  mutate(disability_change = disability - lag(disability), .after = disability) |>
  ungroup()

merged_data <- merged_data |>
  group_by(id) |>
  mutate(tts_change = tts - lag(tts), .after = tts) |>
  ungroup()

write_rds(merged_data, here("0-data/cleaned/cleaned.rds"))
