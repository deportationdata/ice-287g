# Key normalization: agency, place, county, state, ORI and pattern helpers

snap_state_name <- function(state, valid_states, max_dist = 2) {
  key <- norm_state(state)
  valid_key <- norm_state(valid_states)
  vapply(
    seq_along(key),
    function(i) {
      if (is.na(key[i]) || key[i] %in% valid_key) {
        return(state[i])
      }
      d <- stringdist::stringdist(key[i], valid_key, method = "osa")
      hits <- which(d == min(d))
      if (min(d) <= max_dist && length(hits) == 1) {
        valid_states[hits]
      } else {
        state[i]
      }
    },
    character(1)
  )
}

norm_key <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("&", " and ") |>
    str_replace_all("\\bst\\.?\\b", "saint") |>
    str_replace_all("\\bpd\\b", " ") |>
    str_replace_all(
      "\\b(county|city|town|village|borough|township|municipality)\\b",
      " "
    ) |>
    str_replace_all(
      "\\b(police|dept|department|public|safety|office)\\b",
      " "
    ) |>
    str_replace_all("\\b(of|the|and|for)\\b", " ") |>
    str_replace_all("[^a-z0-9]", "") |>
    str_squish()
}

norm_state <- function(x) {
  x |>
    str_to_lower() |>
    str_replace_all("[^a-z]", "") |>
    str_squish()
}

# delete apostrophes rather than space them, and expand "ste" before "st"
norm_place <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("'", "") |>
    str_replace_all("\\bste\\.?\\b", "sainte") |>
    str_replace_all("\\bst\\.?\\b", "saint") |>
    str_replace_all("\\bmt\\.?\\b", "mount") |>
    str_replace_all("\\btwp\\.?\\b", "township") |>
    str_replace_all(
      "\\b(county|city|town|village|borough|township|municipality)\\b",
      " "
    ) |>
    # a remaining -borough belongs to the name, so it matches the -boro spelling
    str_replace_all("borough\\b", "boro") |>
    str_replace_all("[^a-z0-9\\s]", " ") |>
    # a bare "n" is "and" once quoting is stripped
    str_replace_all("\\bn\\b", "and") |>
    str_squish()
}

# rosters drop the "Parish" suffix ICE carries; "#N/A" becomes NA so sentinels never key-match
norm_ori_county <- function(x) {
  x <- if_else(
    str_to_lower(str_squish(x)) %in% c("#na", "#n/a", "na", "n/a", ""),
    NA_character_,
    x
  )
  x |>
    norm_place() |>
    str_replace_all("\\bparish\\b", " ") |>
    str_squish()
}

# LEAIC/NCIC abbreviates heavily, so expand first; transliterate so curly-apostrophe possessives singularize
expand_leaic_abbrev <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("\\bpct\\.?\\s*", " precinct ") |>
    str_replace_all("\\bco\\.?\\b", " county ") |>
    str_replace_all("\\bregl\\.?\\b", " regional ") |>
    str_replace_all("\\btwp\\.?\\b", " township ") |>
    str_replace_all("\\bboro\\.?\\b", " borough ") |>
    str_replace_all("\\bhwy\\.?\\b", " highway ") |>
    str_replace_all("\\bdept\\.?\\b", " department ") |>
    # "departement" is an ICE typo; "departmen" survives LEAIC's 50-char truncation
    str_replace_all("\\bdepartement\\b", " department ") |>
    str_replace_all("\\bdepartmen\\b", " department ") |>
    str_replace_all("\\bpd\\b", " police department ") |>
    str_replace_all("\\buniv\\.?\\b", " university ") |>
    str_replace_all("\\b(sheriff|constable|marshal)'?s?\\b", "\\1 ") |>
    # fuse, or norm_key collapses a state department of public safety onto a city PD
    str_replace_all("\\bpublic safety\\b", " publicsafety ") |>
    # styling that differs between ICE and the rosters: "Metro" prefixes, state highway patrols, college trustees
    str_replace_all("\\bmetro(politan)?\\b", " ") |>
    str_replace_all("\\bstate highway patrol\\b", " highway patrol ") |>
    str_replace_all("\\b(district )?board of trustees( of)?\\b", " ")
}

# aggressive key: drops jurisdiction-type and filler words
norm_ori_agency <- function(x) {
  x |>
    expand_leaic_abbrev() |>
    norm_key()
}

# the body that runs a jail, as the jails census names operators, which styles authorities without "authority"
norm_operator_key <- function(x) {
  x |>
    str_to_lower() |>
    str_remove_all("\\bauthority\\b") |>
    norm_ori_agency()
}

# a town marshal's office is the town's police, except Louisiana's city marshals, which are court officers
marshal_as_police <- function(name, state_key) {
  if_else(state_key == "louisiana", name,
          str_replace_all(name, regex("\\bmarshal['’]?s?\\b", ignore_case = TRUE), "Police"))
}

# a town's department of public safety is its police
public_safety_as_police <- function(name, jurisdiction_level) {
  if_else(coalesce(jurisdiction_level == "Municipal", FALSE),
          str_replace(name, regex("\\b(department|division) of public safety\\b.*$", ignore_case = TRUE), "Police Department"),
          name)
}

# keeps every word, so a town PD and a village PD of the same root stay distinct
norm_ori_fullname <- function(x) {
  x |>
    expand_leaic_abbrev() |>
    str_replace_all("[^a-z0-9]", "")
}

# parish becomes county and the type word drops from both sides; "city" stays so Virginia independent cities stay distinct
norm_county <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("'", "") |>
    str_replace_all("\\bste\\.?\\b", "sainte") |>
    str_replace_all("\\bst\\.?\\b", "saint") |>
    str_replace_all("\\bparish\\b", "county") |>
    str_replace_all("\\bcounty\\b", " ") |>
    str_replace_all("[^a-z0-9\\s]", " ") |>
    str_squish()
}

extract_city_guess <- function(x) {
  s <- str_squish(x)
  s <- str_remove(s, regex("(?i)^\\s*(city|town|village)\\s+of\\s+"))
  s <- str_remove(
    s,
    regex(
      "(?i)\\b(police|pd|police dept\\.?|police department|department|dept|division|public safety|office|marshal['’]?s?|sheriff['’]?s?)\\b.*$"
    )
  )
  s <- str_squish(s)
  s <- na_if(s, "")
  str_to_title(s)
}

extract_facility_guess <- function(x) {
  s <- str_squish(x)

  s <- str_replace(
    s,
    regex("(?i)^(.+?)\\s+Sheriff['’]?s\\s+Office$"),
    "\\1 Jail"
  )

  s <- str_replace(
    s,
    regex("(?i)^(.+?)\\s+Police\\s+Department$"),
    "\\1 City Jail"
  )

  s <- str_replace(
    s,
    regex(
      "(?i)^(.+?)\\s+Board\\s+of\\s+County\\s+Commissioners\\s*/?\\s*(Department\\s+of\\s+Corrections|Detention\\s+Facility|Corrections)?$"
    ),
    "\\1 Jail"
  )

  s <- str_replace(
    s,
    regex("(?i)^(.+?)\\s+Department\\s+of\\s+Corrections$"),
    "\\1 Department of Corrections"
  )

  s <- str_replace_all(
    s,
    regex("(?i)corrections department"),
    "Department of Corrections"
  )

  s |>
    str_squish() |>
    str_to_title()
}

norm_match_phrase <- function(x) {
  x |>
    # fold curly apostrophes before stripping punctuation, or the two apostrophes key differently
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("&", " and ") |>
    str_replace_all("\\bst\\.?\\b", "saint") |>
    str_replace_all("'", "") |>
    str_replace_all("[^a-z0-9\\s]", " ") |>
    str_squish() |>
    str_replace_all("\\s+", " ")
}

exact_scope_root <- function(x) {
  x |>
    norm_match_phrase() |>
    str_replace_all(
      "\\b(county|parish|city|town|village|borough|township|municipality)\\b",
      " "
    ) |>
    str_squish() |>
    str_replace_all("\\s+", " ")
}

exact_county_suffix_pattern <- function() {
  paste(
    "sheriffs? office",
    "sheriffs? department",
    # possessives too: a bare sheriff's name names the jail
    "sheriffs?",
    "county jail",
    "parish jail",
    "jail",
    "detention center",
    "detention facility",
    "adult detention center",
    "adult detention facility",
    "correctional facility",
    "correctional center",
    "correctional institution",
    "correctional complex",
    "law enforcement center",
    "justice center",
    "public safety complex",
    sep = "|"
  )
}

is_exact_county_pattern <- function(name, county) {
  root <- exact_scope_root(county)
  phrase <- norm_match_phrase(name)
  suffixes <- exact_county_suffix_pattern()

  !is.na(root) &
    root != "" &
    str_detect(
      phrase,
      paste0("^", root, "\\s+(county|parish)\\s+(", suffixes, ")\\b")
    )
}

is_exact_municipal_pattern <- function(name, city) {
  root <- exact_scope_root(city)
  phrase <- norm_match_phrase(name)
  suffixes <- paste(
    "city jail",
    "jail",
    "police department",
    "police dept",
    "pd",
    sep = "|"
  )

  !is.na(root) &
    root != "" &
    str_detect(
      phrase,
      # "City of X Police Department" names the same department as "X Police Department"
      paste0("^((city|town|village) of\\s+)?", root, "\\s+(", suffixes, ")$")
    )
}

extract_university_guess <- function(x) {
  s <- str_squish(x)

  s <- str_remove(
    s,
    regex("(?i)^\\s*(district\\s+)?board\\s+of\\s+trustees\\s+of\\s+")
  )

  s <- str_remove(
    s,
    regex("(?i)\\s+board\\s+of\\s+trustees\\s*$")
  )

  s <- str_remove(
    s,
    regex(
      "(?i)\\s+((campus\\s+)?police(\\s+department)?|pd|department\\s+of\\s+public\\s+safety|public\\s+safety|security)\\s*$"
    )
  )

  s |>
    str_remove(regex("(?i)^\\s*the\\s+")) |>
    str_squish() |>
    str_to_title()
}

pa_constable_ordinal_number <- function(x) {
  s <- str_to_lower(str_squish(as.character(x)))
  case_when(
    str_detect(s, "^[0-9]+") ~ as.integer(str_extract(s, "^[0-9]+")),
    s %in% c("first", "one") ~ 1L,
    s %in% c("second", "two") ~ 2L,
    s %in% c("third", "three") ~ 3L,
    s %in% c("fourth", "four") ~ 4L,
    s %in% c("fifth", "five") ~ 5L,
    s %in% c("sixth", "six") ~ 6L,
    s %in% c("seventh", "seven") ~ 7L,
    s %in% c("eighth", "eight") ~ 8L,
    s %in% c("ninth", "nine") ~ 9L,
    s %in% c("tenth", "ten") ~ 10L,
    TRUE ~ NA_integer_
  )
}

pa_constable_clean_municipality <- function(x) {
  x |>
    str_squish() |>
    str_replace_all(regex("\\btwp\\.?\\b", ignore_case = TRUE), "Township") |>
    str_replace_all(regex("\\bboro\\.?\\b", ignore_case = TRUE), "Borough") |>
    str_replace_all(regex("\\bSo\\.?\\b", ignore_case = TRUE), "South") |>
    str_replace_all(
      regex("\\bSouthhampton\\b", ignore_case = TRUE),
      "Southampton"
    ) |>
    str_replace_all(
      regex("\\bEast Pennsylvania Township\\b", ignore_case = TRUE),
      "East Pennsboro Township"
    ) |>
    str_replace_all(regex("\\bCumberland City\\b", ignore_case = TRUE), "") |>
    str_squish() |>
    str_to_title()
}

extract_pa_constable_parts <- function(x) {
  map_dfr(as.character(x), function(agency) {
    s <- str_squish(agency)

    ward_token <- str_match(
      s,
      regex(
        "\\b([0-9]+(?:st|nd|rd|th)?|first|second|third|fourth|fifth|sixth|seventh|eighth|ninth|tenth)\\s+ward\\b",
        ignore_case = TRUE
      )
    )[, 2]
    ward_number <- pa_constable_ordinal_number(ward_token)

    precinct_token <- str_match(
      s,
      regex("\\b(?:precinct|pct\\.?)[[:space:]]*([0-9]+)", ignore_case = TRUE)
    )[, 2]
    precinct_number <- pa_constable_ordinal_number(precinct_token)

    municipality_type_hint <- case_when(
      str_detect(s, regex("\\b(township|twp\\.?)\\b", ignore_case = TRUE)) ~
        "township",
      str_detect(s, regex("\\b(borough|boro\\.?)\\b", ignore_case = TRUE)) ~
        "borough",
      str_detect(s, regex("\\bcity\\b", ignore_case = TRUE)) ~ "city",
      TRUE ~ NA_character_
    )

    municipality_guess <- s |>
      str_remove(regex(
        "^\\s*Pennsylvania\\s+State\\s+Constable'?s?\\s+Office,?\\s*",
        ignore_case = TRUE
      )) |>
      str_remove(regex("\\bPA\\s+State\\s+Constable\\b", ignore_case = TRUE)) |>
      str_remove(regex("^\\s*Office\\s+of\\s+", ignore_case = TRUE)) |>
      str_remove(regex("\\bState\\s+Constable'?s?\\b", ignore_case = TRUE)) |>
      str_remove(regex("\\bConstable'?s?\\s+Office\\b", ignore_case = TRUE)) |>
      str_remove(regex("\\bConstables\\s+Office\\b", ignore_case = TRUE)) |>
      str_remove(regex("\\bConstable\\b", ignore_case = TRUE)) |>
      str_remove(regex(
        "\\b([0-9]+(?:st|nd|rd|th)?|first|second|third|fourth|fifth|sixth|seventh|eighth|ninth|tenth)\\s+ward\\b",
        ignore_case = TRUE
      )) |>
      str_remove(regex(
        "\\b(?:precinct|pct\\.?)[[:space:]]*[0-9]+\\b",
        ignore_case = TRUE
      )) |>
      str_remove(regex("\\bOffice\\b", ignore_case = TRUE)) |>
      str_replace_all(",", " ") |>
      pa_constable_clean_municipality()

    tibble(
      municipality_guess = municipality_guess,
      municipality_type_hint = municipality_type_hint,
      ward_number = ward_number,
      precinct_number = precinct_number,
      pa_constable_jurisdiction = case_when(
        !is.na(ward_number) ~ "ward",
        !is.na(precinct_number) ~ "precinct",
        TRUE ~ "municipality"
      )
    )
  })
}

# ORIs are keyed across four rosters; only a well-formed one may ship
clean_ori <- function(x) {
  o <- str_to_upper(str_squish(x))
  if_else(str_detect(o, "^[A-Z]{2}[A-Z0-9]{7}$"), o, NA_character_)
}

# identity key normalization shared by the history scan and 1-read's joins
appearance_norm <- function(x) {
  str_squish(str_to_upper(str_replace_all(x, "[’‘]", "'")))
}

# map ICE's historical model names onto the modern ones, or a bridging agreement reads as a 2017 removal; keys only
norm_support_key <- function(x) {
  k <- appearance_norm(x)
  case_when(
    k == "JAIL ENFORCEMENT" ~ "JAIL ENFORCEMENT MODEL",
    k %in% c("TASK FORCE", "TASK FORCE OFFICER") ~ "TASK FORCE MODEL",
    k %in% c("WARRANT SERVICES OFFICER", "WARRANT SERVICE OFFICE") ~ "WARRANT SERVICE OFFICER",
    TRUE ~ k
  )
}

# drop a redundant own-state token; a leading state name only before an agency-type word, so place names survive
expand_own_state_token <- function(x, state_abbr, state_full) {
  # the names become regex, so footnote marks ("DELAWARE**") must not break them
  ab <- str_remove_all(str_to_lower(state_abbr), "[^a-z]")
  full <- str_remove_all(str_to_lower(state_full), "[^a-z ]")
  x <- str_remove(x, paste0("\\s+(", ab, "|", full, ")$"))
  x <- str_remove(x, paste0(
    "^", full,
    "\\s+(?=(department|state|highway|office|bureau|division|attorney|corrections?|police|patrol|fish|game|wildlife)\\b)"
  ))
  str_squish(x)
}

# the identity key: folds spelling, never jurisdiction
canonical_agency <- function(agency, state_abbr, state_full) {
  agency |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_remove_all("'") |>
    # a leading own-state abbreviation goes first, or "CO" reads as "county"
    str_replace(paste0("^", str_remove_all(str_to_lower(state_abbr), "[^a-z]"), "\\b"),
                str_remove_all(str_to_lower(state_full), "[^a-z ]")) |>
    str_replace_all("&", " and ") |>
    str_replace_all("\\bste\\.?\\b", " sainte ") |>
    str_replace_all("\\bst\\.?\\b", " saint ") |>
    str_replace_all("\\bft\\.?\\b", " fort ") |>
    str_replace_all("\\bmt\\.?\\b", " mount ") |>
    str_replace_all("\\b(co|cnty)\\.?\\b", " county ") |>
    str_replace_all("\\b(dept|departement|departmen)\\.?\\b", " department ") |>
    str_replace_all("\\bso\\b", " sheriffs office ") |>
    str_replace_all("\\bpd\\b", " police department ") |>
    str_replace_all("\\btwp\\.?\\b", " township ") |>
    str_replace_all("\\bboro\\.?\\b", " borough ") |>
    str_replace_all("\\bhwy\\.?\\b", " highway ") |>
    str_replace_all("\\buniv\\.?\\b", " university ") |>
    str_replace_all("\\bpct\\.?\\b", " precinct ") |>
    str_replace_all("\\bbocc\\b", " board of county commissioners ") |>
    str_replace_all("\\bdps\\b", " department of public safety ") |>
    str_replace_all("[^a-z0-9]", " ") |>
    str_squish() |>
    expand_own_state_token(state_abbr, state_full) |>
    str_remove("^(city|town|village|borough|township|county) of ") |>
    str_replace_all("\\bsheriffs?\\b", "sheriff") |>
    str_replace_all("\\bmarshals?\\b", "marshal") |>
    str_replace_all("\\bconstables?\\b", "constable") |>
    str_replace_all("\\bservices\\b", "service") |>
    str_replace_all("\\bcorrections?\\b", "correction") |>
    # a county has one sheriff, so its "department" and its "office" are one agency
    str_replace_all("\\bsheriff department\\b", "sheriff office") |>
    str_replace_all("\\bcorrection department\\b", "department of correction") |>
    # a trailing addendum marker names a document, not an agency
    str_remove("\\s+(addendum|amendment)$") |>
    str_squish()
}

# exhaustive over the nine support strings ICE has ever printed
canonical_support <- function(x) norm_support_key(x)

support_abbr <- function(support_key) {
  case_when(
    support_key == "JAIL ENFORCEMENT MODEL" ~ "JEM",
    support_key == "TASK FORCE MODEL" ~ "TFM",
    support_key == "WARRANT SERVICE OFFICER" ~ "WSO",
    support_key == "JAIL & TASK FORCE" ~ "JTF",
    TRUE ~ slug(support_key)
  )
}

slug <- function(x) {
  str_to_lower(x) |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_replace_all("[^a-z0-9]+", "-") |>
    str_remove_all("^-|-$")
}

# county keys: typed keeps the jurisdiction word (geometry joins); bare drops type words (roster joins)
county_key_typed <- function(x) {
  x <- if_else(str_to_lower(str_squish(x)) %in% c("#na", "#n/a", "na", "n/a", ""), NA_character_, x)
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_remove_all("'") |>
    str_replace_all("\\bste\\.?\\b", "sainte") |>
    str_replace_all("\\bst\\.?\\b", "saint") |>
    str_replace_all("\\bparish\\b", "county") |>
    str_replace_all("[^a-z0-9\\s]", " ") |>
    str_squish()
}

county_key_bare <- function(x) {
  county_key_typed(x) |>
    str_remove_all("\\b(county|city|town|village|borough|township|municipality)\\b") |>
    str_squish()
}

# the committed alias table, keyed the way the identity tiers key observations
read_agency_aliases <- function(xwalk, path = "inputs/manual/agency-aliases.csv") {
  cols <- c("state", "alias_agency", "canonical_agency", "relation", "scope", "evidence", "note")
  aliases <- if (file.exists(path)) {
    read_csv(path, col_types = readr::cols(.default = "c"), progress = FALSE)
  } else {
    as_tibble(setNames(rep(list(character()), length(cols)), cols))
  }
  aliases |>
    left_join(xwalk |> select(state = state_full, state_abbr), by = "state") |>
    mutate(state_key = norm_state(state),
           alias_key = canonical_agency(alias_agency, coalesce(state_abbr, ""), state),
           target_key = if_else(relation == "same",
                                canonical_agency(canonical_agency, coalesce(state_abbr, ""), state),
                                NA_character_))
}

# ICE's sheets had no TYPE column before 2025, so infer it from the name: a leading state name before an agency
# word wins, then a county or parish, then state-agency words; other public-safety departments are a town's
agency_level_from_name <- function(agency, state) {
  a <- str_to_lower(agency)
  agency_word <- "(department|state|highway|office|bureau|division|attorney|corrections?|police|patrol|fish|game|wildlife|national guard|military)"
  case_when(
    str_detect(agency, "^[A-Z]{2} (State|Department|Dept|Highway|Bureau|Division)\\b") |
      str_detect(a, paste0("^", str_to_lower(state), "\\s+", agency_word, "\\b")) |
      str_detect(a, "^department of public safety\\b") ~ "state",
    # a sheriff is a county officer even where the name omits the county
    str_detect(a, "\\b(county|parish|sheriff)\\b") ~ "county",
    str_detect(a, "\\b(state police|highway patrol|department of corrections?|department of safety|department of law enforcement|bureau of investigation|attorney general)\\b") ~ "state",
    str_detect(a, "\\b(police|marshal|constable|town|city|village|borough|township|public safety)\\b") ~ "municipal",
    TRUE ~ "unknown"
  )
}

# the eight jurisdiction levels, as published
jurisdiction_levels <- c("State", "County", "Municipal", "Regional", "Campus", "Port", "Constable District", "Judicial District")

# an educational institution's own police, whatever TYPE ICE gives it
is_campus_agency <- function(agency) {
  str_detect(str_to_lower(agency), "university|college|campus|board of trustees|\\bschools?\\b|\\bschool district\\b|\\bisd\\b")
}

# name rules for levels the hand list otherwise supplies: regional bodies, judicial districts, airport or port police
is_regional_agency <- function(agency) str_detect(str_to_lower(agency), "\\bregional\\b")
is_judicial_district_agency <- function(agency) {
  str_detect(str_to_lower(agency), "\\bjudicial\\b|\\bdistrict attorney\\b.*\\bdistrict\\b")
}
is_port_agency <- function(agency) str_detect(str_to_lower(agency), "\\bairport\\b|\\bport authority\\b")

# a Pennsylvania constable named for a ward or precinct, which is a division of a municipality, not one itself
is_pa_ward_constable <- function(agency, state) {
  is_pa <- str_detect(str_to_lower(agency), "\\bconstable") & state %in% "Pennsylvania"
  out <- rep(FALSE, length(agency))
  if (any(is_pa)) out[is_pa] <- extract_pa_constable_parts(agency[is_pa])$pa_constable_jurisdiction != "municipality"
  out
}

# a constable whose office is a division of the county (Mississippi district) or of a municipality (Pennsylvania
# ward or precinct); other states' constables are county officers, and Pennsylvania's township and borough
# constables stay municipal. A Texas precinct constable's jurisdiction is the
# whole county (Tex. Att'y Gen. Op. No. GA-0189 (2004); Rhode v. Denson, 776 F.2d 107 (5th Cir. 1985))
is_constable_district <- function(agency, state) {
  a <- str_to_lower(agency)
  is_pa_ward_constable(agency, state) |
    (str_detect(a, "\\bconstable") & state %in% "Mississippi" &
      str_detect(a, "\\b(precinct|pct|district|dist)\\b") &
      str_detect(a, "\\d|\\b(northern|southern|eastern|western)\\s+district\\b"))
}
is_county_constable <- function(agency, state) {
  str_detect(str_to_lower(agency), "\\bconstable") & state != "Pennsylvania" & !is_constable_district(agency, state)
}

# the identity family's agency key for any (state, agency) string; `qualified` lists the bare keys whose slug
# carries its county, and those need the county
agency_id_of <- function(state, agency, state_abbr, aliases, county = NULL, qualified = character()) {
  key <- canonical_agency(agency, coalesce(state_abbr, ""), coalesce(state, ""))
  same <- aliases |> filter(relation == "same") |> distinct(state_key, alias_key, target_key)
  target <- same$target_key[match(paste(norm_state(state), key), paste(same$state_key, same$alias_key))]
  id <- paste0(coalesce(state_abbr, "XX"), "-", slug(coalesce(target, key)))
  needs_county <- id %in% qualified
  county <- if (is.null(county)) rep(NA_character_, length(id)) else county
  stopifnot("an agency whose slug carries its county needs a county in the manual row" =
              !any(needs_county & is.na(county)))
  if_else(needs_county, paste0(id, "-", slug(coalesce(county, ""))), id)
}

# the agency a manual row names, through every spelling ICE printed (identity-agency-spellings.parquet). A spelling
# two agencies share takes the row's county, else the agency the spelling itself names; a spelling ICE never printed
# takes the alias-table key
manual_agency_id <- function(state, agency, county = NULL,
                             spellings = arrow::read_parquet("data/intermediate/identity-agency-spellings.parquet")) {
  xwalk <- arrow::read_parquet("data/intermediate/reference-state-codes.parquet")
  aliases <- read_agency_aliases(xwalk)
  state_abbr <- xwalk$state_abbr[match(state, xwalk$state_full)]
  county <- if (is.null(county)) rep(NA_character_, length(state)) else na_if(coalesce(county, ""), "")
  own <- agency_id_of(state, agency, state_abbr, aliases)
  rows <- tibble(.row = seq_along(state), state_key = norm_state(state),
                 observed_agency = canonical_agency(agency, coalesce(state_abbr, ""), coalesce(state, "")),
                 county_slug = slug(coalesce(county, "")), own)
  cand <- rows |>
    inner_join(spellings |> distinct(state_key, observed_agency, agency_id),
               by = c("state_key", "observed_agency"), relationship = "many-to-many") |>
    mutate(by_county = county_slug != "" & str_ends(agency_id, paste0("-", county_slug)),
           by_own = agency_id == own) |>
    group_by(.row) |>
    filter(if (any(by_county)) by_county else if (any(by_own)) by_own else TRUE) |>
    summarise(agency_id = if (n_distinct(agency_id) == 1) first(agency_id) else NA_character_, n = n_distinct(agency_id),
              .groups = "drop")
  ambiguous <- cand |> filter(n > 1) |> inner_join(rows, by = ".row")
  stopifnot("a manual row names a spelling two agencies share; give the row the county that picks one" =
              nrow(ambiguous) == 0 || stop(paste(unique(paste(ambiguous$state_key, ambiguous$observed_agency)), collapse = "; ")))
  coalesce(cand$agency_id[match(rows$.row, cand$.row)], own)
}

# a fix with an agency applies to it alone; a blank fix removes the county, a blank county fills one
read_county_name_fixes <- function(path = "inputs/manual/county-name-fixes.csv") {
  read_csv(path, col_types = "ccccc", na = character(), progress = FALSE) |>
    transmute(state, agency = na_if(agency, ""), county = na_if(county, ""), county_fixed)
}

# the county as ICE's cell reads after the name fixes: title case, #N/A-style text as missing
sheet_county <- function(raw_county, state, agency, fixes) {
  county <- str_to_title(str_squish(raw_county))
  county <- if_else(str_to_lower(county) %in% c("#na", "#n/a", "na", "n/a"), NA_character_, county)
  rows <- tibble(state, agency = str_squish(agency), county) |>
    left_join(fixes |> filter(!is.na(agency)), by = c("state", "agency", "county")) |>
    left_join(fixes |> filter(is.na(agency)) |> select(-agency), by = c("state", "county"), suffix = c("", "_any"))
  na_if(coalesce(rows$county_fixed, rows$county_fixed_any, rows$county), "")
}

# longest run of up to three words before County/Parish that is a real county of the state
county_from_agency_name <- function(agency, state, counties_ref) {
  ref <- counties_ref |> distinct(state_key, county_key, county)
  out <- rep(NA_character_, length(agency))
  for (k in 3:1) {
    pattern <- paste0("\\b((?:[A-Za-z.'-]+\\s+){", k - 1, "}[A-Za-z.'-]+)\\s+(County|Parish)\\b")
    words <- str_match(str_squish(agency), regex(pattern, ignore_case = TRUE))[, 2]
    hit <- tibble(state_key = norm_state(state), county_key = norm_county(words)) |>
      left_join(ref, by = c("state_key", "county_key")) |>
      pull(county)
    out <- coalesce(out, hit)
  }
  out
}
