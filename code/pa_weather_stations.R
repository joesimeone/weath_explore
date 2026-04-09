#' PURPOSE: Get down to PA geographic info
#'          Join nrel join key
#'          Split off county join keys for downstream analysis 
#' ========================================================================

library(tidyverse)
library(haven)
library(readxl)
library(tigris)
library(sf)


## =======================================================================
# Imports  ----
## =======================================================================


options(tigris_use_cache = TRUE)



clean_weath_station <-
read_xlsx(
  here::here('data', 
  'raw_data', 
  'ISH2023_USAcontUSclimateurbanicitycbsa.xlsx'
),
sheet = 'ISH2023_USAcontUSclimateurbanic')

cbsa_info <-
tigris::core_based_statistical_areas(year = 2010) |> 
st_drop_geometry()


## Helps us line up GEOID and GISGEOID down stream
ipums_co_2010 <-
  read_sf(
    here::here('data', 'ipums', 'us_county_2010.shp')
  ) |>
  st_drop_geometry() |>
  select(GEOID10, GISJOIN, ALAND10) |>
  as_tibble()



weath_stations_raw <- readLines("data/raw_data/ISH2023_USA.lst")



og_sas_list <- read_table(I(lines), col_names = FALSE, skip = 1,
                 col_types = cols(.default = col_character())) |>
  set_names(c("Station_Name", "StaNum", "Lat", "Lon", "Elev", 
              "Flag", "TimeZ", "Koeppen_Region", "Koeppen_Code", 'hmm')) |>
  type_convert()

head(weath_stations_raw)
head(df)

## They're the same... Difference is AK and a handful of weather stations in Texas and Arkansas and Louisana
og_sas_list |> 
anti_join(
  clean_weath_station, by = c('Station_Name')
) |> 
print(n = Inf)



pa_weath_station <-
  clean_weath_station |> 
  mutate(
    st_fips = substr(GEOID10,1,2),
    co_fips = substr(GEOID10,1,5)
  ) |> 
  filter(
    st_fips == '42'
  ) |> 
  left_join(
    ipums_co_2010,
    by = c('co_fips' = 'GEOID10')
  ) |> 
  janitor::clean_names() 



write_csv(
  pa_weath_station,
  'data/clean_data/pa_weather_stations.csv'
)