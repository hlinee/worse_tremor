library(tidyverse)
library(here)

data <- readRDS(here("0-data/cleaned/cleaned.rds"))

# 12/10/26 limiting data to first two visits
data <- data |> 
  filter(visit %in% 1:2)

# calculate change in disability score from prior visit
data <- data |>
  group_by(id) |>
  mutate(disability_change = disability - lag(disability), .after = disability) |>
  ungroup()

data <- data |>
  group_by(id) |>
  mutate(tts_change = tts - lag(tts), .after = tts) |>
  ungroup()

write_rds(data, here("0-data/cleaned/first2visits.rds"))