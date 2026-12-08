# Load libraries
library(readr)
library(dplyr)
library(sf)
library(deldir)
library(sp)
library(ggplot2)
library(ggthemes)
library(tigris)
library(igraph)
library(smoothr)
library(rmapshaper)
library(scales)
library(tidyr)
library(gt)
library(ggpubr)
library(webshot2)
library(purrr)
library(stringr)
library(DBI)
library(bigrquery)

project_id <- "project"
raw_data <- bq_table_download(bq_project_query(project_id,"
with base as (
  select county_fips county_fips
    , van_precinct_name as precinct_name
    , dnc_precinct_id precinct_id
    , voting_address_latitude latitude
    , voting_address_longitude longitude
    , person_id voter_id
  from `person` as base
  where
    state_code = 'OH' -- SWAP STATE_CODE
    and dnc_precinct_id is not null 
    and voting_address_latitude is not null
    and voting_address_longitude is not null
)

, threshold as (
  select
    county_fips
    , concat(precinct_id, precinct_name) as precinct_concat
    , count(distinct voter_id) as voters
  from base
  group by 1,2
)

, final as (
  select b.county_fips
    , b.precinct_id
    , b.precinct_name
    , b.latitude
    , b.longitude
    , st_geogpoint(b.longitude, b.latitude) as point_geom
  from base b
  left join threshold t
    on
      b.county_fips = t.county_fips
      and concat(b.precinct_id, b.precinct_name) = t.precinct_concat
  where t.voters >= 5
)

, la_boundary as (
  select state_geom
  from `bigquery-public-data.geo_us_boundaries.states`
  where state_name = 'Ohio' -- SWAP STATE NAME
)

select distinct
  f.county_fips
  , f.precinct_id
  , f.precinct_name
  , f.latitude
  , f.longitude
from final f
join la_boundary la
on st_within(f.point_geom, la.state_geom)
order by county_fips, precinct_id
"))

# Pre-processing: User Parameters
my_state <- "OH" -- SWAP STATE_CODE
statefp <- "39" -- SWAP STATE FIPS
raw_data$precinct_cd <- as.character(raw_data$precinct_id)

raw_data <- raw_data %>%
  mutate(
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude),
    county_fips = as.character(county_fips),
    precinct_cd = as.character(precinct_cd)
  ) %>%
  filter(!is.na(latitude), !is.na(longitude)
         )

my_counties <- counties(state = my_state, cb = TRUE) %>%
  st_transform(3857)
