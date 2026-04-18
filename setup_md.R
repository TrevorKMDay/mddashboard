
library(tidyverse)

library(tigris)
library(canadianmaps)
library(rnaturalearth)

library(sf)

setwd("C:/Users/Trevor/Documents/WAJLA/MD/mddashboard")

# USA ====

us_states <- states(cb = TRUE, resolution = "20m") %>%
  filter(
    NAME != "Puerto Rico"
  )

## shift geometries for easy plotting
us_states_shift <- us_states %>%
  shift_geometry() %>%
  mutate(
    region = recode_values(
      STUSPS,
      c("ME", "NH", "VT", "MA", "CT", "RI") ~ "NER",
      c("NY", "PA", "NJ", "WV", "MD", "VA", "DE") ~ "MAR",
      c("KY", "TN", "NC", "MS", "AL", "MS", "GA", "SC", "FL") ~ "SER",
      c("MN", "WI", "MI", "IA", "IL", "IN", "OH", "MO") ~ "GLR",
      c("MT", "ND", "SD", "WY", "NE", "CO", "KS", "UT") ~ "MPR",
      c("WA", "OR", "ID", "CA", "NV", "HI", "AK") ~ "FRR",
      c("AZ", "NM", "TX", "OK", "AR", "LA") ~ "SWR"
    ),
  ) %>%
  rename(
    name = NAME,
    abbv = STUSPS
  )

us_states_shift %>%
  select(name, abbv, region, geometry) %>%
  saveRDS("USA.rds")

# Canada

canada <- PROV

can_atl <- canada %>%
  filter(
    PT %in% c("NB", "NS", "PE", "NL")
  ) %>%
  pull(geometry) %>%
  st_combine()

can_qc <- canada$geometry[canada$PT == "QC"]
can_bc <- canada$geometry[canada$PT == "BC"]

can_mid <- canada %>%
  filter(
    PT %in% c("ON", "MB")
  ) %>%
  pull(geometry) %>%
  st_combine()

can_plains <- canada %>%
  filter(
    PT %in% c("AB", "SK")
  ) %>%
  pull(geometry) %>%
  st_combine()

can_terr <- canada %>%
  filter(
    PT %in% c("YT", "NT", "NU")
  ) %>%
  pull(geometry) %>%
  st_combine()

canada <- tibble(
  name = c("Atl. Can.", "Quebec", "Mid. Can.", "Plains Can.", "BC",
           "Can. Terr."),
  geometry = c(can_atl, can_qc, can_mid, can_plains, can_bc, can_terr),
  region = c("NER", "NER", "GLR", "MPR", "FRR", "FRR")
)

saveRDS(canada, "Canada.rds")

# MxCA

mapping <- read_csv("https://raw.githubusercontent.com/lukes/ISO-3166-Countries-with-Regional-Codes/refs/heads/master/all/all.csv",
                    show_col_types = FALSE) %>%
  select_all(~str_remove_all(., "-"))

ne_c <- ne_countries()

mx_ca <- ne_c %>%
  filter(
    # Belize, Costa Rica, El Salvador, Guatemala, Honduras, Mexico, Nicaragua,
    # Panama
    iso_a3 %in% mapping$alpha3[mapping$intermediateregion == "Central America"]
  )

mx_ca_poly <- st_combine(mx_ca$geometry)

# This excludes a lot of very small islands anyway
# Excluded T&T so it's easier to see
caribb <- ne_c %>%
  filter(
    iso_a3 %in% mapping$alpha3[mapping$intermediateregion == "Caribbean"],
    iso_a3 != "TTO"
  )

caribb_poly <- st_combine(caribb$geometry)

other_na <- tribble(
  ~name, ~region,
  "MxCA", "SWR",
  "Caribb", "SWR"
)

other_na$geometry <- c(mx_ca_poly, caribb_poly)

saveRDS(other_na, "other_NA.rds")

# all others

continents <- ne_c %>%
  filter(
    iso_a3 %in% mapping$alpha3[mapping$subregion != "Northern America"],
    sovereignt != "Russia",
    sovereignt != "Fiji"
  )

continents2 <- continents %>%
  group_by(region_un) %>%
  summarize(
    geometry = st_combine(geometry)
  ) %>%
  mutate(
    name = region_un %>%
      replace_values("Americas" ~ "South America"),
    region = "IRR"
  )

continents2 %>%
  select(name, region, geometry) %>%
  saveRDS("IRR.rds")

