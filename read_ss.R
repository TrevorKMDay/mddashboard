library(tidyverse)
library(googlesheets4)

gs4_auth("trevorkmday1@gmail.com")

ss <- "15pE2hDpqWG1hB3RX9N99JkIXi3mLL0tglbT4XYSWuBk"

# Event Log ====

event_log <- read_sheet(ss, "Event Log [NEW]", range = "A3:H")

event_log_success <- event_log %>%
  filter(
    Success == "Success"
  )

players <- c("Dan", "Eli", "John", "Trevor", "Tim", "Rohin")

regions <- c("Mid-Atlantic" = "MAR", "New England" = "NER",
             "The Frontier" = "FRR", "International" = "IRR",
             "Mountain/Plains" = "MPR")

states_info <- read_sheet(ss, "States List", range = "A1:F") %>%
  rename(
    area = `Area (sq. mi)`
  )

write_csv(states_info, "states_info.csv")

# States in play and area ====

states_attacked <- unique(event_log$State)

state_owners <- event_log_success %>%
  summarize(
    .by = c(State, Region),
    current_owner = Team[1]
  ) %>%
  rename(
    name = State,
    region = Region
  ) %>%
  mutate(
    region = recode_values(region, from = names(regions), to = regions)
  )

states_in_play <- nrow(state_owners)

area_bonus <- tibble(rank = 1:6,
                     bonus = 10 * states_in_play * 0.2 * 0.75^(1:6 - 1))

area_bonus$bonus[6] <- 0

# Players ====

players_table <- tibble(p = players) %>%
  mutate(

    states = map(p,
                 ~unique(state_owners$name[str_detect(state_owners$current_owner, .x)])),

    regions = map(p,
                  ~unique(state_owners$region[str_detect(state_owners$current_owner, .x)])),

  )
