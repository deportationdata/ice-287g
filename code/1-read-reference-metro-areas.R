# Each county's core-based and combined statistical area, as the ice repo's datasets assign them
# -> data/intermediate/reference-metro-areas.parquet
library(tidyverse)

shp_url <- "https://github.com/deportationdata/us-shapefiles/raw/aab0e445e70b5e103df25a5542d67ab5c8b44374/data"
# large files; R's default 60-second download timeout can be too short for them
options(timeout = 1800)

metro_areas <-
  arrow::read_parquet(
    str_c(shp_url, "/counties-sf.parquet"),
    col_select = c("geoid", "cbsa_geoid", "csa_geoid")
  ) |>
  filter(!is.na(cbsa_geoid)) |>
  select(county_fips = geoid, cbsa_geoid, csa_geoid) |>
  left_join(
    arrow::read_parquet(
      str_c(shp_url, "/cbsas-sf.parquet"),
      col_select = c("geoid", "name", "lsad")
    ) |>
      transmute(
        cbsa_geoid = geoid,
        cbsa_name = name,
        cbsa_type = recode_values(lsad, "M1" ~ "Metro", "M2" ~ "Micro")
      ),
    by = "cbsa_geoid"
  ) |>
  left_join(
    arrow::read_parquet(
      str_c(shp_url, "/csas-sf.parquet"),
      col_select = c("geoid", "name")
    ) |>
      select(csa_geoid = geoid, csa_name = name),
    by = "csa_geoid"
  ) |>
  relocate(csa_geoid, .before = csa_name)

stopifnot(
  "one row per county" = !anyDuplicated(metro_areas$county_fips),
  "every core-based statistical area has a name and a type" = !anyNA(metro_areas$cbsa_name) &&
    !anyNA(metro_areas$cbsa_type),
  "a combined statistical area name travels with its code" = identical(
    is.na(metro_areas$csa_geoid),
    is.na(metro_areas$csa_name)
  )
)

arrow::write_parquet(metro_areas, "data/intermediate/reference-metro-areas.parquet")
