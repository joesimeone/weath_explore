library(tidyverse)
library(duckdb)
library(sf)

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


ipums_co_2010 <-
  read_sf(
    here::here('data', 'ipums', 'us_county_2010.shp')
  ) |>
  st_drop_geometry() |>
  select(GEOID10, GISJOIN, ALAND10) |>
  as_tibble()

co_cbsa_crosswalk <-
  readxl::read_excel(
    here::here('data', 'nber_cbsa_crosswalk_ver_2020.xlsx')
  )

clim_zones <-
  read_csv(
    "C:/Users/js5466/OneDrive - Drexel University/heat_study_prism_data/resources/climate_zones.csv"
  ) |>
  janitor::clean_names() |>
  mutate(co_geoid = glue::glue('{state_fips}{county_fips}'))


prism_con <- dbConnect(
  duckdb(),
  'C:/Users/js5466/OneDrive - Drexel University/heat_study_prism_data/dataprism.duckdb',
  read_only = TRUE
)

nrel_con <-
  dbConnect(
    duckdb(),
    'C:/git/nrel_stuff/data/nrel.duckdb',
    read_only = TRUE
  )


## =======================================================================
# Prepare prism data ----
## =======================================================================
#' For the moment, we want to take this tract level dataset and narrow it
#' to the PA cbsas with weather station data. We'll use an NBER county
#' cbsa crosswalk that I found here to facilitate this:
#' https://www.nber.org/research/data/census-core-based-statistical-area-cbsa-federal-information-processing-series-fips-county-crosswalk
#'
#' It would probs be more accurate to get the rasters at the cbsa level, but I'm
#' not 100% sure of the request here yet...
#' ========================================================================

## Pull county fips codes from cbsas with an actual weather station

station_counties <-
  co_cbsa_crosswalk |>
  filter(cbsacode %in% pa_weath_stations$cbsafp10) |>
  mutate(
    co_fips = str_glue('{fipsstatecode}{fipscountycode}')
  ) |>
  pull(co_fips)

prism_tbl <-
  tbl(prism_con, 'prism_97_25') |>
  filter(state %in% c('PA', 'DE', 'NJ', 'MD')) |>
  mutate(
    year = year(date),
    month = month(date),
    day = day(date),
    co_fips = substr(geoid, 1, 5)
  ) |>
  filter(
    year %in% c(2007:2019),
    measure == 'tmean',
    co_fips %in% station_counties
  ) |>
  mutate(
    astro_season = case_when(
      (month == 1) | (month == 2) | (month == 3 & day <= 19) ~ "WINTER",
      (month == 12 & day >= 21) ~ "WINTER",
      (month == 3 & day >= 20) |
        (month == 4) |
        (month == 5) |
        (month == 6 & day <= 19) ~
        "SPRING",
      (month == 6 & day >= 20) |
        (month == 7) |
        (month == 8) |
        (month == 9 & day <= 21) ~
        "SUMMER",
      (month == 9 & day >= 22) |
        (month == 10) |
        (month == 11) |
        (month == 12 & day <= 20) ~
        "FALL",
      TRUE ~ "WHY"
    )
  )

nrel_tbl <- tbl(nrel_con, 'nrel_clean') |>
  select(
    in_state,
    in_ashrae_iecc_climate_zone_2004,
    ,
    in_county,
    in_county_name,
    in_metropolitan_and_micropolitan_statistical_area,
    x_hhtype,
    x_year_broad,
    weight
  ) |>
  filter(in_state %in% c('DE', 'NJ', 'PA', 'MD'))

nrel_smaller_clim_reg <-
  nrel_tbl |>
  distinct(in_county, in_ashrae_iecc_climate_zone_2004) |>
  collect()


## Relates Station ---> County ---> Prism ---> NREL Counts
#' Join keys should all work around county fips codes
pa_cbsa_crosswalk <-
  co_cbsa_crosswalk |>
  filter(cbsacode %in% pa_weath_stations$cbsafp10) |>
  mutate(
    co_fips = str_glue('{fipsstatecode}{fipscountycode}')
  ) |>
  left_join(ipums_co_2010, by = c('co_fips' = 'GEOID10'))

## Climate region crosswalk nonsense | There's definitely a better way to do this
## lol
pa_cbsa_clim_reg <-
  pa_cbsa_crosswalk |>
  left_join(
    clim_zones |> select(co_geoid, ba_climate_zone),
    by = c('co_fips' = 'co_geoid')
  ) |>
  left_join(nrel_smaller_clim_reg, by = c('GISJOIN' = 'in_county')) |>
  left_join(pa_weath_stations |> select(co_fips, koeppen), by = c('co_fips')) |>
  distinct(
    cbsacode,
    cbsatitle,
    ba_climate_zone,
    koeppen,
    in_ashrae_iecc_climate_zone_2004
  ) |>
  arrange(cbsacode) |>
  group_by(cbsacode) |>
  fill(koeppen, .direction = c('downup')) |>
  ungroup() |>
  distinct(
    cbsacode,
    cbsatitle,
    ba_climate_zone,
    koeppen,
    in_ashrae_iecc_climate_zone_2004
  ) |>
  filter(!(cbsacode == '38300' & koeppen == 'Dfb'))

## Pittsburgh Stations straddled koeppen regions. I just removed the milder observations.
## I'm not totally sure how Steve assigned Koeppen climate regions, but I don't think
## they're the best ones to use for this project anyway...

## ==========================================================================
# Seasonal Means | County & Tract  ------
## ==========================================================================
#' Ultimately, we want to summarize prism data at the PA MSA Level
#' Given tract level data, two choices to do that:
#'    1. start with county... join with NBER crosswalk ---> summarize
#'    2. summarize at tract ---> break off county ---> join & summarize
#'
#' Ideally both options are pretty similar

get_prism_summaries <- function(dat, grp_vars) {
  summary_set <-
    dat |>
    summarise(
      tmean_summary = mean(value),
      .by = all_of(grp_vars)
    ) |>
    collect()

  return(summary_set)
}

co_base_grps <-
  list(
    tract_season = c('geoid', 'astro_season'),
    tract_monthly = c('geoid', 'year', 'month')
  )

## All tract level summaries that fall within a county msa
pa_weath_summaries <-
  map(co_base_grps, ~ get_prism_summaries(dat = prism_tbl, grp_vars = .x))

station_base_grps <-
  list(
    tract_season = c('geoid', 'astro_season'),
    tract_monthly = c('geoid', 'year', 'month')
  )

## Single tracts associated with station | more reflective of station temps
pa_station_summaries <-
  map(
    station_base_grps,
    ~ prism_tbl |>
      filter(geoid %in% pa_weath_stations$geoid10) |>
      get_prism_summaries(grp_vars = .x)
  )


## =======================================================================
# Roll up averages at PA MSA Level -----
## =======================================================================

## Grouping variables
msa_grps <-
  list(
    season = c('astro_season'),
    monthly = c('year', 'month')
  )

## Get number of tracts in each cbsa
tract_counts_cbsa <-
  pa_weath_summaries$tract_season |>
  distinct(geoid) |>
  mutate(co_fips = substr(geoid, 1, 5)) |>
  left_join(pa_cbsa_crosswalk, by = c('co_fips')) |>
  summarise(
    n_tracts = n(),
    .by = c(cbsatitle, cbsacode)
  )

## WEather across each tract within crosswalked county cbsas
pa_weath_summaries_fin <-
  map2(
    pa_weath_summaries,
    msa_grps,
    ~ .x |>
      mutate(
        tmean_summary_f = (tmean_summary * 9 / 5) + 32,
        co_fips = substr(geoid, 1, 5)
      ) |>
      left_join(pa_cbsa_crosswalk, by = c('co_fips')) |>
      summarise(
        tmean_val_c = mean(tmean_summary),
        tmean_val_f = mean(tmean_summary_f),
        sd_tmean_val_c = sd(tmean_summary),
        sd_tmean_val_f = sd(tmean_summary_f),
        .by = c(cbsacode, cbsatitle, all_of(.y))
      ) |>
      left_join(tract_counts_cbsa)
  )

## Number of stations within each msa
station_cbsa_counts <-
  pa_weath_stations |>
  summarise(
    n_stations = n(),
    .by = c(cbsafp10)
  )

## Values closer to where the stations actually are
## sometimes this is single tract. sometimes this is handful.
## Not perfect at all abut something
pa_station_summaries_fin <-
  map2(
    pa_station_summaries,
    msa_grps,
    ~ .x |>
      mutate(
        tmean_summary_f = (tmean_summary * 9 / 5) + 32,
        co_fips = substr(geoid, 1, 5)
      ) |>
      left_join(pa_cbsa_crosswalk, by = c('co_fips')) |>
      summarise(
        stat_tmean_val_c = mean(tmean_summary),
        stat_tmean_val_f = mean(tmean_summary_f),
        .by = c(cbsacode, cbsatitle, all_of(.y))
      ) |>
      left_join(station_cbsa_counts, by = c('cbsacode' = 'cbsafp10'))
  )


pa_cbsa_prism_weath <-
  map2(
    pa_weath_summaries_fin,
    pa_station_summaries_fin,
    ~ left_join(.x, .y) |>
      left_join(pa_cbsa_clim_reg, by = c('cbsacode', 'cbsatitle'))
  )


## =======================================================================
# NREL Housing Counts  ----
## =======================================================================
#' For potential PA Metros of interest, we want to know how many housing units
#' NREL estimates. NREL is flat (meaning only 1 year of data), so we just count
#' up the observations in each county, along with counts of base house prototypes
#' =======================================================================

get_nrel_housing_counts <- function(grp_vars) {
  nrel_counts <-
    nrel_tbl |>
    summarise(
      n_raw = n(),
      n_wgt = sum(weight),
      .by = all_of(grp_vars)
    ) |>
    collect()

  return(nrel_counts)
}

nrel_crosstabs <-
  list(
    co_obs = c('in_county', 'in_county_name'),
    co_obs_ptt = c('in_county', 'in_county_name', 'x_hhtype', 'x_year_broad')
  )

## Counts (Totals & Stratified By Prototype)
nrel_counts <-
  map(nrel_crosstabs, ~ get_nrel_housing_counts(.x))


## Roll counts up into a cbsa / msa
nrel_totals <-
  pa_cbsa_crosswalk |>
  left_join(nrel_counts$co_obs, by = c('GISJOIN' = 'in_county')) |>
  summarise(
    nrel_n = sum(n_raw),
    nrel_wgt_n = sum(n_wgt),
    .by = c('cbsacode', 'cbsatitle')
  ) |>
  left_join(pa_cbsa_clim_reg, by = c('cbsacode', 'cbsatitle'))


nrel_ptt_counts <-
  nrel_counts$co_obs_ptt |>
  mutate(
    nrel_house_type = snakecase::to_snake_case(x_hhtype),
    nrel_year_broad = snakecase::to_snake_case(x_year_broad)
  ) |>
  select(-x_hhtype, -x_year_broad)

nrel_ptt_totals <-
  pa_cbsa_crosswalk |>
  left_join(nrel_ptt_counts, by = c('GISJOIN' = 'in_county')) |>
  summarise(
    nrel_n = sum(n_raw),
    nrel_wgt_n = sum(n_wgt),
    .by = c('cbsacode', 'cbsatitle', 'nrel_house_type', 'nrel_year_broad')
  ) |>
  left_join(pa_cbsa_clim_reg, by = c('cbsacode', 'cbsatitle'))


## =======================================================================
# Write data ---
## =======================================================================

prism_rds_names <- c(
  'pa_cbsa_seasonal_prism_2007_2019.rds',
  'pa_cbsa_monthly_prism_2007_2019.rds'
)
nrel_counts_names <- c('nrel_totals.rds', 'nrel_ptts.rds')


walk2(
  pa_cbsa_prism_weath,
  prism_rds_names,
  ~ saveRDS(.x, str_glue('data/clean_data/{.y}'))
)

saveRDS(nrel_totals, 'data/clean_data/nrel_totals.rds')
saveRDS(nrel_ptt_totals, 'data/clean_data/nrel_ptts.rds')
