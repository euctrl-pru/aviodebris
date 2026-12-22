# ---- weighting function ----
# build reentry probability density from past debris reentries
# for a grid of 0.5 degrees on a hourly basis
library(conflicted)
library(tidyverse)
library(magrittr)
library(aviodebris)

conflicts_prefer(dplyr::filter)

# Earth equatorial radius
rE <- 6378e3
# altitude of satellite from (spherical) Earth surface, i.e. 500 km for LEO
alt <- 550e3

gcat <- reentries_gcat |>
  # not strictly needed, because there are unique rows
  filter(row_number() == 1, .by = c("jcat", "piece")) |>
  select(jcat, piece, inclination, reentry_date) |>
  mutate(
    id = str_c(jcat, "_", piece)
  )

fff <- purrr::partial(
  latitude_weights,
  delta_lat = 0.5,
  altitude = rE + alt
)

weightings_half_degree_latitude <- gcat |>
  pull(inclination) |>
  purrr::map(
    \(.x) fff(inclination_deg = .x)
  ) |>
  bind_cols() |>
  rename(lll = `lat...1`) |>
  select(-starts_with("lat")) |>
  mutate(
    # sum over objects (no division by their number): the weights add up to
    # the number of reentries, as in Wright et al. (AirspaceDebris)
    vvv = rowSums(pick(starts_with("val")))
  ) |>
  select(-starts_with("val")) |>
  rename(lat = "lll", val = "vvv")

# weightings_half_degree_latitude |>
#   write_csv(here::here(
#     "data",
#     "weightings_half_degree_latitude_2000-01-01_2025-01-01.csv"
#   ))

weightings_half_degree_latitude |>
  usethis::use_data(overwrite = TRUE)

#---- calculate weights per hex cell ----
library(here)
library(h3jsr)
library(sf)

# longitudes at half degrees
lons <- seq(0L, 719L) / 2
# interval of debris reentry considered
wef <- "2000-01-01" |> as_datetime()
til <- "2025-01-01" |> as_datetime()
hs <- difftime(til, wef, units = "hours") |> as.double()

weightings_half_degree_hourly <- weightings_half_degree_latitude |>
  mutate(lon = list(lons)) |>
  unnest(lon) |>
  mutate(
    # spread by longitude
    val = val / length(lons),
    # spread by hour
    val = val / hs,
    NULL
  ) |>
  relocate(lon, .before = lat)

weightings_half_degree_hourly |>
  usethis::use_data(overwrite = TRUE)

# expected reentries per hour in each H3 cell: average the surface density
# (per m2) of the half-degree cells whose centre falls in the hex, then
# multiply by the hex area. Summing `val` instead would depend on how many
# half-degree centres (4 to 51+) happen to fall in each hex.
# Sphere with the H3 authalic radius, so areas match h3jsr::cell_area()
r_h3 <- 6371007.180918475 # [m]
dlat <- 0.5 * pi / 180
dlon <- 2 * pi / length(lons)

weightings_h3_resolution_3_hourly <- weightings_half_degree_hourly |>
  mutate(
    half_degree_area_m2 = r_h3^2 *
      dlon *
      (sin((lat + 0.25) * pi / 180) - sin((lat - 0.25) * pi / 180)),
    val_m2 = val / half_degree_area_m2
  ) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  point_to_cell(res = 3, simple = FALSE) |>
  st_drop_geometry() |>
  summarise(
    val_m2 = mean(val_m2),
    .by = h3_resolution_3
  ) |>
  mutate(
    w = val_m2 * cell_area(h3_resolution_3, units = "m2")
  ) |>
  select("h3_resolution_3", "w") |>
  as_tibble()

weightings_h3_resolution_3_hourly |>
  usethis::use_data(overwrite = TRUE)
