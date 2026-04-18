# USA ====

us_states <- states(cb = TRUE, resolution = "20m") %>%
  filter(
    NAME != "Puerto Rico"
  )

## shift geometries for easy plotting
us_states_shift <- us_states %>%
  shift_geometry()

saveRDS(us_states_shift, "USA.rds")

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
  poly = c(can_atl, can_qc, can_mid, can_plains, can_bc, can_terr)
)

saveRDS(canada, "Canada.rds")
