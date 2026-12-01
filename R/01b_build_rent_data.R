# =============================================================================
# 01b_build_rent_data.R
# Builds the same sample for apartments FOR RENT (robustness check):
# NRW, family-sized (3+ rooms, 60+ sqm), nearest elementary school within 2 km, valid SSI.
# Uses the school linkage saved by 01_build_data.R.
#
# Input : data/raw/CampusFile_WM_2022.csv, data/processed/schools_by_cell.rds
# Output: data/processed/rentals_ssi.rds
# =============================================================================

source(here::here("R", "00_setup.R"))

to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | grepl("^-([5-9]|1[01])$", x)] <- NA
  suppressWarnings(as.numeric(x))
}
to_cat <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | x == ""] <- NA
  x
}

schools <- readRDS(file.path(path_processed, "schools_by_cell.rds"))

rentals <- read_csv(file.path(path_raw, "CampusFile_WM_2022.csv"),
                    col_types = cols(.default = col_character()), progress = FALSE) |>
  filter(blid == settings$state) |>
  transmute(
    obid           = as.numeric(obid),
    ad_month       = adat,
    ergg_1km,
    municipality   = as.integer(gid2019),
    rent_sqm       = to_num(rent_sqm),
    living_area    = to_num(wohnflaeche),
    rooms          = to_num(zimmeranzahl),
    year_built     = to_num(baujahr),
    floor          = to_num(etage),
    balcony        = balkon == "Yes",
    elevator       = aufzug == "Yes",
    fitted_kitchen = einbaukueche == "Yes",
    cellar         = keller == "Yes",
    guest_wc       = gaestewc == "Yes",
    condition      = to_cat(objektzustand),
    equipment      = to_cat(ausstattung),
    flat_type      = to_cat(kategorie_Wohnung)
  ) |>
  filter(!is.na(rooms), rooms >= settings$min_rooms,
         !is.na(living_area), living_area >= settings$min_area,
         !is.na(rent_sqm), rent_sqm > 0,
         grepl("^[0-9]+_[0-9]+$", ergg_1km)) |>
  distinct(obid, .keep_all = TRUE) |>
  inner_join(schools, by = "ergg_1km") |>
  filter(dist_km <= settings$max_dist_km, !is.na(ssi))

cut <- quantile(rentals$rent_sqm, settings$trim_quantiles)
rentals <- rentals |>
  filter(between(rent_sqm, cut[1], cut[2])) |>
  mutate(log_rent_sqm = log(rent_sqm),
         ssi_f        = factor(ssi, levels = 1:9),
         age_class    = cut(year_built, c(-Inf, 1918, 1948, 1970, 1990, 2010, Inf),
                            labels = c("<1919", "1919-48", "1949-70", "1971-90", "1991-2010", ">2010")),
         big_city     = municipality %in% c(5315000, 5913000, 5112000, 5111000, 5113000))

saveRDS(rentals, file.path(path_processed, "rentals_ssi.rds"))
message("Saved ", nrow(rentals), " rental apartments linked to ",
        n_distinct(rentals$school_ID), " elementary schools.")
