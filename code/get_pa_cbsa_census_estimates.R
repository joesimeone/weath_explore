library(tidycensus)
library(tidyverse)
library(tigris)

# Variables:
# B01003_001 = Total Population
# B25001_001 = Total Housing Units

# Weath Station Nrel stuff -----------------------------------------------

pa_weath_stations <-
  read_csv(
    here::here(
      'data',
      'clean_data',
      'pa_weather_stations.csv'
    ),
    col_types = cols(
      geoid10 = col_character(),
      co_fips = col_character(),
      gisjoin = col_character()
    )
  )

nrel_tot_est <-
  readRDS('data/clean_data/nrel_totals.rds') |>
  mutate(cbsa_code = as.character(cbsacode))

summer_szn_cbsa <-
  readRDS("data/clean_data/pa_cbsaseasonal_prism_2007_2019.rds") |> 
  filter(astro_season == 'SUMMER') |> 
  select(cbsacode, cbsatitle, tmean_val_f, tmean_val_c) |> 
  mutate(cbsa_code = as.character(cbsacode))

# Get Census Stuff -------------------------------------------------------
acs_vars <- load_variables('acs5', year = 2019)

options(tigris_use_cache = TRUE)

cbsa_boundaries <-
  tigris::core_based_statistical_areas(year = 2019)

## Tidy boundaries and calculate land araa
cbsa_boundaries <-
  cbsa_boundaries |>
  filter(str_detect(NAME, ", PA|, PA-|PA-|PA,")) |>
  mutate(area = sf::st_area(geometry))


## Get population & housing units estimates for each pa cbsa
pa_cbsa <- get_acs(
  geography = "cbsa",
  variables = c(
    total_population = "B01003_001",
    total_housing_units = "B25001_001"
  ),
  survey = "acs5",
  year = 2019
) |>
  # CBSAs cross state lines, so filter to those that include Pennsylvania
  filter(str_detect(NAME, ", PA|, PA-|PA-|PA,"))

## pivot wide
pa_cbsa_wide <-
  pa_cbsa |>
  pivot_wider(
    names_from = c(variable),
    values_from = c(estimate, moe)
  )

## Calculate population and housing density
pa_cbsa_density <- cbsa_boundaries |>
  left_join(pa_cbsa_wide, by = "GEOID") |>
  mutate(
    area_sqmi = as.numeric(area) / 2589988, # convert sq meters -> sq miles
    pop_density = estimate_total_population / area_sqmi,
    housing_density = estimate_total_housing_units / area_sqmi
  ) |>
  sf::st_drop_geometry()


## =======================================================================
# Add in Joe idiosyncracies from weather station data -----
## =======================================================================

## Join nrel left lets us drop out cbsa that didn't have any of the weather
## stations
pa_cbsa_density <-
  nrel_tot_est |>
  left_join(pa_cbsa_density, by = c('cbsa_code' = 'GEOID')) |> 
  left_join(summer_szn_cbsa, by = c('cbsa_code'))


saveRDS(pa_cbsa_density, 'data/clean_data/pa_cbsa_card_estimates.rds')