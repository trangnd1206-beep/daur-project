# =============================================================================
# 10_build_all_sizes.R
# Design 1 ("family vs. small apartments in the same grid cell") needs ALL
# apartments for sale, not only family-sized ones. Small apartments (1-2 rooms)
# in the same 1 km cell serve as the comparison group.
#
# Same steps as 01_build_data.R, except that the 3+ rooms filter is replaced by
# a flag `family` (TRUE = 3 or more rooms).
#
# Input : data/raw/CampusFile_WK_2022.csv
#         data/processed/schools_by_cell.rds  (written by 01_build_data.R)
# Output: data/processed/apartments_all_ssi.rds
#         output/tables/sample_flow_all_sizes.csv
# =============================================================================

source(here::here("R", "00_setup.R"))

flow <- tibble(step = character(), n = integer())
log_step <- function(df, label) {
  n <- nrow(df)
  flow <<- add_row(flow, step = label, n = n)
  message(sprintf("%-55s %7d", label, n))
  df
}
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

schools_file <- file.path(path_processed, "schools_by_cell.rds")
if (!file.exists(schools_file)) stop("Run R/01_build_data.R first (it writes schools_by_cell.rds).")
schools <- readRDS(schools_file)

# -----------------------------------------------------------------------------
# 1. All apartments for sale in NRW (any number of rooms)
# -----------------------------------------------------------------------------
apartments <- read_csv(file.path(path_raw, "CampusFile_WK_2022.csv"),
                       col_types = cols(.default = col_character()),
                       progress = FALSE) |>
  log_step("All apartment listings (Germany, WK 2022)") |>
  filter(blid == settings$state) |>
  log_step("In North Rhine-Westphalia") |>
  mutate(
    obid           = as.numeric(obid),
    price_sqm      = to_num(price_sqm),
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
    flat_type      = to_cat(kategorie_Wohnung),
    municipality   = as.integer(gid2019),
    duplicate_of   = to_num(duplicateid),
    ad_month       = adat
  ) |>
  filter(!is.na(rooms), rooms >= 1) |>
  log_step("Number of rooms known (1 or more)") |>
  filter(!is.na(price_sqm), price_sqm > 0) |>
  log_step("Valid price per sqm") |>
  mutate(dup_group = coalesce(duplicate_of, obid),
         ad_date   = as.Date(paste0(sub("m", "-", ad_month), "-01"), "%Y-%m-%d")) |>
  group_by(dup_group) |>
  arrange(desc(ad_date), desc(obid), .by_group = TRUE) |>
  slice(1) |>
  ungroup() |>
  log_step("After removing flagged duplicates") |>
  filter(grepl("^[0-9]+_[0-9]+$", ergg_1km)) |>
  log_step("Grid cell known (not anonymised)")

# -----------------------------------------------------------------------------
# 2. Link to nearest elementary school, 2 km rule, SSI, trimming
# -----------------------------------------------------------------------------
analysis <- apartments |>
  inner_join(select(schools, ergg_1km, school_ID, dist_km, ssi, n_pupils, gov_district),
             by = "ergg_1km") |>
  filter(dist_km <= settings$max_dist_km) |>
  log_step("Nearest elementary school within 2 km") |>
  filter(!is.na(ssi)) |>
  log_step("School has an SSI value")

# Trim within each size group, so that the comparison group is not trimmed
# on the family-apartment price distribution (and vice versa)
analysis <- analysis |>
  mutate(family = rooms >= settings$min_rooms) |>
  group_by(family) |>
  filter(between(price_sqm,
                 quantile(price_sqm, settings$trim_quantiles[1]),
                 quantile(price_sqm, settings$trim_quantiles[2]))) |>
  ungroup() |>
  log_step("Price per sqm within 1%/99% (by size group)")

analysis <- analysis |>
  mutate(
    log_price_sqm = log(price_sqm),
    rooms_f       = factor(pmin(floor(rooms), 5), levels = 1:5,
                           labels = c("1", "2", "3", "4", "5+")),
    age_class     = cut(year_built, c(-Inf, 1918, 1948, 1970, 1990, 2010, Inf),
                        labels = c("<1919", "1919-48", "1949-70", "1971-90", "1991-2010", ">2010"))
  ) |>
  # Cells that contain both small and family apartments identify design 1
  group_by(ergg_1km) |>
  mutate(cell_has_both = any(family) & any(!family)) |>
  ungroup() |>
  select(obid, ad_month, municipality, ergg_1km, price_sqm, log_price_sqm,
         living_area, rooms, rooms_f, family, year_built, age_class, floor,
         balcony, elevator, fitted_kitchen, cellar, guest_wc, condition,
         equipment, flat_type, school_ID, dist_km, ssi, n_pupils, gov_district,
         cell_has_both)

flow <- add_row(flow, step = "  of which in cells with both small and family apartments",
                n = sum(analysis$cell_has_both))

saveRDS(analysis, file.path(path_processed, "apartments_all_ssi.rds"))
write_csv(flow, file.path(path_tables, "sample_flow_all_sizes.csv"))
message("\nSaved ", nrow(analysis), " apartments (", sum(analysis$family),
        " family-sized) in ", n_distinct(analysis$ergg_1km), " grid cells.")
