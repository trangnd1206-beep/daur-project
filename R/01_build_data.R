# =============================================================================
# 01_build_data.R
# Builds the analysis sample:
#   NRW apartments for sale (2022 cross-section, RWI-GEO-RED campus file)
#   that are family-sized (3+ rooms and 60+ sqm), linked to the nearest
#   elementary school (Grundschule)
#   within 2 km, and that school's 2022 School Social Index (Sozialindexstufe).
#
# Input : data/raw/CampusFile_WK_2022.csv
#         data/raw/school_data/{distance_to_schools.csv, 2022_social_index.csv,
#                               school_data.xlsx, number_pupils.xlsx}
# Output: data/processed/apartments_ssi.rds   (analysis sample)
#         data/processed/apartments_ssi_anydist.rds (no 2 km rule, for the donut design)
#         data/processed/schools_by_cell.rds  (grid cell -> nearest school + SSI)
#         output/tables/sample_flow.csv       (observations kept at each step)
# =============================================================================

source(here::here("R", "00_setup.R"))

# Small helper that records how many listings survive each step
flow <- tibble(step = character(), n = integer())
log_step <- function(df, label) {
  n <- nrow(df)   # evaluate df first, so earlier steps in a pipe are logged first
  flow <<- add_row(flow, step = label, n = n)
  message(sprintf("%-55s %7d", label, nrow(df)))
  df
}

# Turn RWI missing-value labels / codes into NA and parse as number
to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | grepl("^-([5-9]|1[01])$", x)] <- NA
  suppressWarnings(as.numeric(x))
}
# Same for categorical variables: missing labels become NA
to_cat <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | x == ""] <- NA
  x
}

# -----------------------------------------------------------------------------
# 1. Apartments for sale, 2022
# -----------------------------------------------------------------------------
wk_raw <- read_csv(file.path(path_raw, "CampusFile_WK_2022.csv"),
                   col_types = cols(.default = col_character()),
                   progress = FALSE)

apartments <- wk_raw |>
  log_step("All apartment listings (Germany, WK 2022)") |>
  filter(blid == settings$state) |>
  log_step("In North Rhine-Westphalia") |>
  mutate(
    obid          = as.numeric(obid),
    price         = to_num(kaufpreis),
    price_sqm     = to_num(price_sqm),
    living_area   = to_num(wohnflaeche),
    rooms         = to_num(zimmeranzahl),
    year_built    = to_num(baujahr),
    floor         = to_num(etage),
    n_floors      = to_num(anzahletagen),
    bathrooms     = to_num(badezimmer),
    housing_fee   = to_num(wohngeld),
    days_online   = to_num(laufzeittage),
    balcony       = balkon == "Yes",
    elevator      = aufzug == "Yes",
    fitted_kitchen = einbaukueche == "Yes",
    cellar        = keller == "Yes",
    guest_wc      = gaestewc == "Yes",
    condition     = to_cat(objektzustand),
    equipment     = to_cat(ausstattung),
    flat_type     = to_cat(kategorie_Wohnung),
    offerer       = to_cat(anbieter),
    municipality  = as.integer(gid2019),
    district      = as.integer(kid2019),
    duplicate_of  = to_num(duplicateid),
    ad_month      = adat
  ) |>
  filter(!is.na(rooms), !is.na(living_area)) |>
  log_step("Rooms and living area known") |>
  # Family-sized flag; the filter itself is applied at the end, so that the
  # pooled sample (all apartment sizes) can be shown next to the family sample
  mutate(family = rooms >= settings$min_rooms & living_area >= settings$min_area) |>
  filter(!is.na(price_sqm), price_sqm > 0) |>
  log_step("Valid price per sqm")

# Remove listings ImmobilienScout24 flags as duplicates of one another:
# all ads pointing to the same duplicate id form one group, keep the latest ad.
apartments <- apartments |>
  mutate(dup_group = coalesce(duplicate_of, obid),
         ad_date   = as.Date(paste0(sub("m", "-", ad_month), "-01"), "%Y-%m-%d")) |>
  group_by(dup_group) |>
  arrange(desc(ad_date), desc(obid), .by_group = TRUE) |>
  slice(1) |>
  ungroup() |>
  log_step("After removing flagged duplicates")

# Grid cells are anonymised (-9 / -11) in sparsely populated areas
apartments <- apartments |>
  filter(grepl("^[0-9]+_[0-9]+$", ergg_1km)) |>
  log_step("Grid cell known (not anonymised)")

# -----------------------------------------------------------------------------
# 2. Elementary schools: nearest school per grid cell + SSI + school info
# -----------------------------------------------------------------------------
dist <- read_csv(file.path(path_schools, "distance_to_schools.csv"),
                 col_types = cols(ergg_1km = "c", school_ID = "i",
                                  school_type = "i", dist = "d", nn_order = "i"),
                 progress = FALSE)

nearest_school <- dist |>
  filter(school_type == settings$school_type, nn_order == 1) |>
  select(ergg_1km, school_ID, dist_km = dist)

# Second-nearest school (used for a robustness check later)
second_school <- dist |>
  filter(school_type == settings$school_type, nn_order == 2) |>
  select(ergg_1km, school2_ID = school_ID, dist2_km = dist)

ssi <- read_delim(file.path(path_schools, "2022_social_index.csv"), delim = ";",
                  col_types = cols(.default = "c"), progress = FALSE) |>
  rename_with(~ sub("^﻿", "", .x)) |>
  transmute(school_ID = as.integer(Schulnummer),
            ssi       = as.integer(Sozialindexstufe)) |>
  # Valid levels are 1 (least challenging) to 9 (most challenging).
  # 0 marks schools without a published index -> treat as missing.
  # Note: the 2022 file has no values for any school in the Cologne
  # government district (Bezirksregierung Köln), so that region drops out.
  mutate(ssi = if_else(ssi %in% 1:9, ssi, NA_integer_))

school_info <- read_excel(file.path(path_schools, "school_data.xlsx")) |>
  transmute(school_ID         = as.integer(school_ID),
            school_type_code  = school_type,
            school_name       = school_name_short,
            school_city       = city_name,
            school_private    = legal_form == 2,
            gov_district      = as.integer(district),
            school_mun        = as.integer(municipality_code),
            school_kreis      = school_mun %/% 1000)   # first 4-5 digits = district (Kreis)

# Median SSI of ALL elementary schools in the same municipality / district.
# Used for the binary comparison: is the nearest school above the local median?
local_median <- school_info |>
  filter(school_type_code %in% c("02", "2")) |>
  inner_join(filter(ssi, !is.na(ssi)), by = "school_ID")
mun_median   <- local_median |>
  group_by(school_mun) |>
  summarise(ssi_median_mun = median(ssi), n_schools_mun = n(), .groups = "drop")
kreis_median <- local_median |>
  group_by(school_kreis) |>
  summarise(ssi_median_kreis = median(ssi), .groups = "drop")
school_info  <- school_info |>
  select(-school_type_code) |>
  left_join(mun_median,   by = "school_mun") |>
  left_join(kreis_median, by = "school_kreis")

pupils <- read_excel(file.path(path_schools, "number_pupils.xlsx")) |>
  transmute(school_ID = as.integer(school_ID), n_pupils = as.numeric(number_pupils))

schools <- nearest_school |>
  left_join(ssi,         by = "school_ID") |>
  left_join(school_info, by = "school_ID") |>
  left_join(pupils,      by = "school_ID") |>
  left_join(second_school, by = "ergg_1km") |>
  left_join(rename(ssi, school2_ID = school_ID, ssi2 = ssi), by = "school2_ID")

# -----------------------------------------------------------------------------
# 3. Link apartments to schools, trim prices, apply the 2 km rule
# -----------------------------------------------------------------------------
linked <- apartments |>
  inner_join(schools, by = "ergg_1km") |>
  log_step("Grid cell matched to an elementary school") |>
  filter(!is.na(ssi)) |>
  log_step("Nearest school has an SSI value")

# Trim extreme prices per sqm (1st and 99th percentile)
cut <- quantile(linked$price_sqm, settings$trim_quantiles)
linked <- linked |>
  filter(between(price_sqm, cut[1], cut[2])) |>
  log_step(sprintf("Price per sqm between %.0f and %.0f EUR (1%%/99%%)", cut[1], cut[2]))

# -----------------------------------------------------------------------------
# 4. Final variables and save
# -----------------------------------------------------------------------------
linked <- linked |>
  mutate(
    log_price_sqm = log(price_sqm),
    # Binary SSI measure: nearest school above the median SSI of all
    # elementary schools in its municipality (or district, for robustness)
    high_ssi_mun   = ssi > ssi_median_mun,
    high_ssi_kreis = ssi > ssi_median_kreis,
    # Donut design: near / far from the nearest elementary school
    distance_ring = case_when(
      dist_km <= settings$donut_near_km ~ "near",
      dist_km >  settings$donut_far_km[1] & dist_km <= settings$donut_far_km[2] ~ "far",
      TRUE ~ NA_character_),
    ssi_f         = factor(ssi, levels = 1:9),
    ssi_group     = cut(ssi, c(0, 3, 6, 9),
                        labels = c("Low need (1-3)", "Medium (4-6)", "High need (7-9)")),
    building_age  = 2022 - year_built,
    age_class     = cut(year_built, c(-Inf, 1918, 1948, 1970, 1990, 2010, Inf),
                        labels = c("<1919", "1919-48", "1949-70", "1971-90", "1991-2010", ">2010")),
    big_city      = municipality %in% c(5315000, 5913000, 5112000, 5111000, 5113000)  # Cologne, Dortmund, Duisburg, Düsseldorf, Essen
  ) |>
  select(obid, family, ad_month, municipality, district, ergg_1km,
         price, price_sqm, log_price_sqm, living_area, rooms, year_built, building_age,
         age_class, floor, n_floors, bathrooms, housing_fee, balcony, elevator,
         fitted_kitchen, cellar, guest_wc, condition, equipment, flat_type, offerer,
         days_online, big_city,
         school_ID, school_name, school_city, school_private, gov_district, n_pupils,
         dist_km, distance_ring, ssi, ssi_f, ssi_group, school2_ID, dist2_km, ssi2,
         school_mun, ssi_median_mun, n_schools_mun, high_ssi_mun,
         ssi_median_kreis, high_ssi_kreis)

pooled <- linked |>
  filter(dist_km <= settings$max_dist_km) |>
  log_step("Nearest elementary school within 2 km (pooled: all sizes)")

analysis <- pooled |>
  filter(family) |>
  log_step("Family-sized: 3+ rooms and 60+ sqm (final sample)")

saveRDS(analysis, file.path(path_processed, "apartments_ssi.rds"))
saveRDS(pooled,   file.path(path_processed, "apartments_ssi_pooled.rds"))   # all sizes
saveRDS(filter(linked, family),
        file.path(path_processed, "apartments_ssi_anydist.rds"))           # no 2 km rule
saveRDS(schools,  file.path(path_processed, "schools_by_cell.rds"))   # reused by 01b
write_csv(flow, file.path(path_tables, "sample_flow.csv"))

message("\nSaved ", nrow(analysis), " apartments linked to ",
        n_distinct(analysis$school_ID), " elementary schools in ",
        n_distinct(analysis$municipality), " municipalities.")
