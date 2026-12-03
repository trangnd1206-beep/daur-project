# =============================================================================
# 04_panel_extension.R
# Extension: has the price gap between areas with low- and high-SSI elementary
# schools changed over time (2007-2022)?
#
# Data: houses for sale in large German cities (RWI-GEO-RED campus panel).
# We use the four NRW cities that have SSI data: Dortmund, Duisburg,
# Duesseldorf and Essen (Cologne is in the panel, but its SSI is missing).
#
# Caveat: the SSI is only observed in 2022, so we assume a school's social
# composition was broadly stable. The panel covers houses, not apartments.
#
#   log(price_sqm)_it = sum_t b_t * SSI_i * 1[year = t] + X_it'g
#                       + city x year FE + month FE + e_it
#
# b_t shows the % price difference per SSI level in each year.
#
# Input : data/raw/panel/CampusFile_HK_cities.csv, data/processed/schools_by_cell.rds
# Output: data/processed/houses_panel_ssi.rds
#         output/tables/tab7_panel_ssi_by_year.csv
#         output/figures/fig7_panel_price_index.png
#         output/figures/fig8_panel_ssi_gap_by_year.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr)
  library(ggplot2)
  library(scales)
})

to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | grepl("^-([5-9]|1[01])$", x)] <- NA
  suppressWarnings(as.numeric(x))
}
to_cat <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | x == ""] <- NA
  x[is.na(x)] <- "Unknown"
  x
}

nrw_cities <- c("5913000" = "Dortmund", "5112000" = "Duisburg",
                "5111000" = "Duesseldorf", "5113000" = "Essen")

schools <- readRDS(file.path(path_processed, "schools_by_cell.rds"))

# ---- Build panel sample -----------------------------------------------------
houses <- read_csv(file.path(path_raw, "panel", "CampusFile_HK_cities.csv"),
                   col_types = cols(.default = col_character()), progress = FALSE) |>
  filter(gid2019 %in% names(nrw_cities)) |>
  transmute(
    obid       = obid,
    spell      = to_num(spell),
    city       = nrw_cities[gid2019],
    year       = as.integer(substr(adat, 1, 4)),
    ad_month   = adat,
    ergg_1km,
    price_sqm  = to_num(price_sqm),
    living_area = to_num(wohnflaeche),
    plot_area  = to_num(grundstuecksflaeche),
    rooms      = to_num(zimmeranzahl),
    year_built = to_num(baujahr),
    house_type = to_cat(kategorie_Haus),
    condition  = to_cat(objektzustand)
  ) |>
  filter(!is.na(price_sqm), price_sqm > 0, !is.na(living_area),
         grepl("^[0-9]+_[0-9]+$", ergg_1km)) |>
  # the same ad can appear in several deliveries: keep its last spell per year
  group_by(obid, year) |>
  slice_max(spell, n = 1, with_ties = FALSE) |>
  ungroup() |>
  inner_join(schools, by = "ergg_1km") |>
  filter(dist_km <= settings$max_dist_km, !is.na(ssi))

# trim extreme prices within each year
houses <- houses |>
  group_by(year) |>
  filter(between(price_sqm, quantile(price_sqm, 0.01), quantile(price_sqm, 0.99))) |>
  ungroup() |>
  mutate(
    log_price_sqm = log(price_sqm),
    log_area      = log(living_area),
    log_plot      = log(pmax(coalesce(plot_area, median(plot_area, na.rm = TRUE)), 1)),
    plot_missing  = is.na(plot_area),
    age_class     = cut(year_built, c(-Inf, 1918, 1948, 1970, 1990, 2010, Inf),
                        labels = c("<1919", "1919-48", "1949-70", "1971-90", "1991-2010", ">2010")),
    age_class     = factor(if_else(is.na(age_class), "Unknown", as.character(age_class))),
    ssi_group     = cut(ssi, c(0, 3, 6, 9),
                        labels = c("Low need (1-3)", "Medium (4-6)", "High need (7-9)")),
    year_f        = factor(year),
    city_year     = interaction(city, year),
    ad_month      = factor(ad_month)
  )
saveRDS(houses, file.path(path_processed, "houses_panel_ssi.rds"))
message("Panel: ", nrow(houses), " house listings, ", n_distinct(houses$school_ID),
        " schools, ", min(houses$year), "-", max(houses$year))

# ---- Figure 7: median price per sqm over time by SSI group ---------------------
idx <- houses |>
  group_by(year, ssi_group) |>
  summarise(median_price_sqm = median(price_sqm), n = n(), .groups = "drop")
write_csv(idx, file.path(path_tables, "tab7a_panel_median_prices.csv"))

fig7 <- ggplot(idx, aes(year, median_price_sqm, colour = ssi_group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("Low need (1-3)" = "#0f4a96",
                                 "Medium (4-6)"   = "#519ced",
                                 "High need (7-9)" = "#f47230")) +
  scale_x_continuous(breaks = seq(2007, 2022, 3)) +
  scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
  labs(title = "Prices rose in every SSI group, so the gap in euros widened",
       subtitle = "Median asking price per sqm of houses, Dortmund, Duisburg, Duesseldorf and Essen",
       x = NULL, y = "Median price per sqm (EUR)", colour = NULL,
       caption = "SSI of the nearest elementary school (2022) within 2 km. Source: RWI-GEO-RED panel, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666"),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        legend.position = "top", legend.justification = "left",
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(path_figures, "fig7_panel_price_index.png"), fig7,
       width = 8, height = 5, dpi = 200, bg = "white")

# ---- Regression: SSI gradient by year -------------------------------------------
m_year <- lm_robust(
  log_price_sqm ~ ssi:year_f + log_area + log_plot + plot_missing + rooms +
    age_class + house_type + condition,
  data = houses, fixed_effects = ~ city_year + ad_month,
  clusters = school_ID, se_type = "stata")

by_year <- broom::tidy(m_year) |>
  filter(grepl("^ssi:year_f", term)) |>
  transmute(year = as.integer(sub("ssi:year_f", "", term)),
            coef = estimate, se = std.error, conf.low, conf.high,
            pct = 100 * (exp(coef) - 1),
            pct_low = 100 * (exp(conf.low) - 1),
            pct_high = 100 * (exp(conf.high) - 1)) |>
  left_join(count(houses, year, name = "n"), by = "year")
write_csv(by_year, file.path(path_tables, "tab7_panel_ssi_by_year.csv"))

# Is the gradient in 2022 different from 2007? Simple trend test:
m_trend <- lm_robust(
  log_price_sqm ~ ssi + ssi:I(year - 2007) + log_area + log_plot + plot_missing +
    rooms + age_class + house_type + condition,
  data = houses, fixed_effects = ~ city_year + ad_month,
  clusters = school_ID, se_type = "stata")
trend <- broom::tidy(m_trend) |> filter(grepl("^ssi", term))
write_csv(trend, file.path(path_tables, "tab7b_panel_trend_test.csv"))
print(trend)

fig8 <- ggplot(by_year, aes(year, pct)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_ribbon(aes(ymin = pct_low, ymax = pct_high), fill = "#b6d5f8", alpha = 0.7) +
  geom_line(colour = "#257de0", linewidth = 1) +
  geom_point(colour = "#0f4a96", size = 2.4) +
  scale_x_continuous(breaks = seq(2007, 2022, 3)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "In percent, the SSI price gap stayed stable from 2007 to 2022",
       subtitle = "% difference in house price per sqm per SSI level, by year (95% CI)\nControls: size, plot, rooms, age, type, condition; city-by-year and month FE",
       x = NULL, y = "Price difference per SSI level",
       caption = "SEs clustered by school. SSI fixed at 2022 values. Source: RWI-GEO-RED panel, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666", size = 10),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(path_figures, "fig8_panel_ssi_gap_by_year.png"), fig8,
       width = 8, height = 5, dpi = 200, bg = "white")

print(as.data.frame(select(by_year, year, n, pct, pct_low, pct_high)))
message("Panel extension written to output/.")
