# Matches PA constable agreements to Census county subdivisions and LRC wards/precincts -> data/intermediate/match-pa-constable.parquet

library(tidyverse)
library(sf)

sf_use_s2(FALSE)
options(tigris_use_cache = TRUE)

source("code/functions.R")

vintage <- 2024

pa_county_subdivisions <- county_subdivisions_reference(vintage) |>
  filter(STATEFP == "42")

lrc_voting_districts <- st_read(
  "inputs/reference/2021-pennsylvania-lrc-voting-district-boundaries/WP_VotingDistricts.shp",
  quiet = TRUE
)

lrc_wards <- st_read(
  "inputs/reference/2021-pennsylvania-lrc-voting-district-boundaries/WP_Wards.shp",
  quiet = TRUE
)

# the ward layer carries only a county FIPS, so county names for keying come from here
lrc_counties <- st_read(
  "inputs/reference/2021-pennsylvania-lrc-voting-district-boundaries/WP_Counties.shp",
  quiet = TRUE
) |>
  st_drop_geometry() |>
  transmute(FIPS, county_name = str_to_title(NAME20))

muni_type_from_lrc <- function(x) {
  case_when(
    str_to_upper(x) == "TOWNSHIP" ~ "township",
    str_to_upper(x) == "BOROUGH" ~ "borough",
    str_to_upper(x) == "CITY" ~ "city",
    TRUE ~ NA_character_
  )
}

# the ward number follows its label ("Ward 3") as digits, an ordinal, or first..tenth
parse_layer_number <- function(x, label) {
  token <- str_match(
    x,
    regex(
      paste0(
        "\\b",
        label,
        "\\s+([0-9]+(?:st|nd|rd|th)?|first|second|third|fourth|fifth|sixth|seventh|eighth|ninth|tenth)\\b"
      ),
      ignore_case = TRUE
    )
  )[, 2]
  pa_constable_ordinal_number(token)
}

# the source sheet misspells Mifflin County as "Miffin"; every layer repairs it
pa_county_key <- function(x) {
  x |>
    str_replace(regex("\\bMiffin\\b", ignore_case = TRUE), "Mifflin") |>
    norm_place()
}

cousub_lookup <- pa_county_subdivisions |>
  st_transform(4326) |>
  mutate(
    state_fips = STATEFP,
    county_fips = paste0(STATEFP, COUNTYFP),
    place_fips = COUSUBFP,
    geoid = GEOID,
    municipality_match = str_to_title(NAME),
    municipality_type = unname(lsad_type[LSAD]),
    resolved_county_key = pa_county_key(NAMELSADCO),
    municipality_key = norm_place(municipality_match)
  ) |>
  select(
    state_fips,
    county_fips,
    place_fips,
    geoid,
    resolved_county_key,
    municipality_match,
    municipality_key,
    municipality_type,
    geometry
  )

# VTDST20 ships as both place_fips and vtd_code; downstream expects both
vtd_lookup <- lrc_voting_districts |>
  st_transform(4326) |>
  mutate(
    state_fips = STATEFP20,
    county_fips = paste0(STATEFP20, COUNTYFP20),
    place_fips = VTDST20,
    geoid = GEOID20,
    municipality_match = str_to_title(MCD_NAME),
    municipality_type = muni_type_from_lrc(MCD_TYP_NM),
    precinct_number = parse_layer_number(NAME, "precinct"),
    resolved_county_key = pa_county_key(COUNTY_NME),
    municipality_key = norm_place(municipality_match)
  ) |>
  select(
    state_fips,
    county_fips,
    place_fips,
    geoid,
    resolved_county_key,
    municipality_match,
    municipality_key,
    municipality_type,
    precinct_number,
    vtd_code = VTDST20,
    vtd_name = NAME,
    geometry
  )

# the ward layer has no state FIPS field; Pennsylvania's 42 is hardcoded
ward_lookup <- lrc_wards |>
  st_transform(4326) |>
  left_join(lrc_counties, by = "FIPS") |>
  mutate(
    state_fips = "42",
    county_fips = paste0("42", FIPS),
    place_fips = as.character(FIPS_MCD),
    geoid = as.character(cou_cbt_wa),
    municipality_match = str_to_title(MUNICIPALI),
    municipality_type = case_when(
      CBT == "2" ~ "city",
      CBT == "4" ~ "township",
      CBT == "6" ~ "borough",
      TRUE ~ NA_character_
    ),
    ward_number = parse_layer_number(WARDNAME, "ward"),
    resolved_county_key = pa_county_key(county_name),
    municipality_key = norm_place(municipality_match)
  ) |>
  select(
    state_fips,
    county_fips,
    place_fips,
    geoid,
    resolved_county_key,
    municipality_match,
    municipality_key,
    municipality_type,
    ward_number,
    ward_name = WARDNAME,
    geometry
  )

# must stay the exact complement of 3-match-municipal.R's constable exclusion
pa_constables <- arrow::read_parquet("data/intermediate/agreements.parquet") |>
  filter(
    state == "Pennsylvania",
    geometry_type == "Polygon",
    jurisdiction_level %in% c("Municipal", "Constable District"),
    str_detect(str_to_lower(agency), "\\bconstables?\\b")
  ) |>
  select(agreement_id, county, agency)

pa_constables <- bind_cols(
  pa_constables,
  extract_pa_constable_parts(pa_constables$agency)
) |>
  mutate(
    municipality_key = norm_place(municipality_guess),
    # an empty county would key to "" and never match, so treat it as unknown
    source_county_key = na_if(pa_county_key(county), "")
  )

# post-join checks, not join keys: a missing county or type hint passes rather than dropping all candidates
filter_candidates <- function(candidates) {
  candidates |>
    filter(
      is.na(source_county_key) |
        source_county_key == resolved_county_key,
      is.na(municipality_type_hint) |
        municipality_type_hint == municipality_type
    )
}

# several surviving candidates fall through to unmatched rather than being assigned
select_unique_matches <- function(candidates, match_type) {
  candidates |>
    add_count(agreement_id, name = "candidate_count") |>
    filter(candidate_count == 1L) |>
    mutate(match_type = .env$match_type) |>
    select(-candidate_count)
}
# the agreements those candidates belonged to are ambiguous, not merely unmatched
ambiguous_ids <- function(candidates) {
  candidates |> count(agreement_id) |> filter(n > 1L) |> pull(agreement_id)
}

ward_matches <- pa_constables |>
  filter(pa_constable_jurisdiction == "ward") |>
  inner_join(
    ward_lookup,
    by = c("municipality_key", "ward_number"),
    relationship = "many-to-many"
  ) |>
  filter_candidates() |>
  select_unique_matches("lrc_ward")

precinct_matches <- pa_constables |>
  filter(pa_constable_jurisdiction == "precinct") |>
  inner_join(
    vtd_lookup |>
      filter(!is.na(precinct_number)),
    by = c("municipality_key", "precinct_number"),
    relationship = "many-to-many"
  ) |>
  filter_candidates() |>
  select_unique_matches("lrc_voting_district")

municipality_matches <- pa_constables |>
  filter(pa_constable_jurisdiction == "municipality") |>
  inner_join(
    cousub_lookup,
    by = "municipality_key",
    relationship = "many-to-many"
  ) |>
  filter_candidates() |>
  select_unique_matches("census_county_subdivision")

pa_matches <- bind_rows(
  ward_matches,
  precinct_matches,
  municipality_matches
) |>
  transmute(
    agreement_id,
    match_name = coalesce(vtd_name, ward_name, municipality_match),
    match_type,
    state_fips,
    county_fips,
    place_fips,
    geoid,
    vtd_code,
    geometry
  )

ambiguous <- unique(c(
  ambiguous_ids(pa_constables |> filter(pa_constable_jurisdiction == "ward") |>
                  inner_join(ward_lookup, by = c("municipality_key", "ward_number"), relationship = "many-to-many") |>
                  filter_candidates()),
  ambiguous_ids(pa_constables |> filter(pa_constable_jurisdiction == "precinct") |>
                  inner_join(vtd_lookup |> filter(!is.na(precinct_number)), by = c("municipality_key", "precinct_number"),
                             relationship = "many-to-many") |>
                  filter_candidates()),
  ambiguous_ids(pa_constables |> filter(pa_constable_jurisdiction == "municipality") |>
                  inner_join(cousub_lookup, by = "municipality_key", relationship = "many-to-many") |>
                  filter_candidates())
))

matched <- pa_constables |>
  select(agreement_id) |>
  inner_join(pa_matches, by = "agreement_id") |>
  mutate(geometry_vintage = if_else(match_type == "census_county_subdivision", as.integer(vintage), 2021L),
         geometry_unmatched = FALSE, ambiguous_candidates = FALSE)

# constables with no unique candidate ride along with empty geometries
unmatched <- pa_constables |>
  filter(!agreement_id %in% pa_matches$agreement_id) |>
  transmute(
    agreement_id,
    match_type = "unmatched_pa_constable_geometry",
    state_fips = "42",
    geometry_unmatched = TRUE,
    ambiguous_candidates = agreement_id %in% ambiguous
  )

unmatched <- st_sf(
  unmatched,
  geometry = st_sfc(
    rep(list(st_geometrycollection()), nrow(unmatched)),
    crs = st_crs(4326)
  )
)

pa_constable_sf <- bind_rows(matched, unmatched) |>
  st_as_sf() |>
  arrange(agreement_id) |>
  select(
    agreement_id,
    match_name,
    match_type,
    state_fips,
    county_fips,
    place_fips,
    geoid,
    vtd_code,
    geometry_vintage,
    geometry_unmatched,
    ambiguous_candidates,
    geometry
  )

stopifnot(
  "every PA constable agreement appears exactly once in the layer" =
    nrow(pa_constable_sf) == nrow(pa_constables)
)

sf::st_write(pa_constable_sf, dsn = "data/intermediate/match-pa-constable.parquet", driver = "Parquet", layer_options = "USE_PARQUET_GEO_TYPES=ONLY", delete_dsn = file.exists("data/intermediate/match-pa-constable.parquet"), quiet = TRUE)
