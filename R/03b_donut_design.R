# =============================================================================
# 03b_donut_design.R
# Addressing neighbourhood confounding (seminar feedback, rounds 1 and 2).
#
# Problem: schools with a high SSI tend to be in poorer neighbourhoods, and the
# housing data only contain listing-level controls, so the SSI coefficient may
# partly capture neighbourhood quality rather than school quality.
#
# Part A - apartments, "near" specification
#   Most apartments are close to a school, so a near-vs-far comparison has only
#   a very small "far" group (feedback round 2: do not use it as a baseline).
#   Instead we re-estimate the main models using only apartments that are
#   clearly in the school's immediate area (grid cell centre <= 0.5 km).
#
# Part B - houses for sale, donut design
#   Houses are more spread out, so there are enough listings both near and far
#   from the same school. With school fixed effects we compare
#     near : <= 0.5 km from the nearest elementary school
#     far  : 1 to 3 km from the SAME school   (0.5-1 km = "donut hole", dropped)
#   and test whether the premium for living near differs by SSI:
#     log(price_sqm) = b1*near + b2*near x highSSI + X'g + school FE + month FE
#   We cannot use "within vs. beyond 2 km": almost all listings have a school
#   within 2 km.
#
# Input : data/processed/apartments_ssi.rds
#         data/raw/CampusFile_HK_2022.csv, data/processed/schools_by_cell.rds
# Output: output/tables/tab8_near_apartments.csv / .md
#         output/tables/tab9_donut_houses.csv / .md, tab9a_donut_counts.csv
#         output/figures/fig9_donut_houses.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr)
  library(ggplot2)
  library(knitr)
})

na_to_unknown <- function(x) { x <- as.character(x); x[is.na(x)] <- "Unknown"; factor(x) }
to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% missing_labels | grepl("^-([5-9]|1[01])$", x)] <- NA
  suppressWarnings(as.numeric(x))
}
stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
pick <- function(fit, terms, model, data) {
  broom::tidy(fit) |>
    filter(term %in% terms) |>
    transmute(model, term, coef = estimate, se = std.error, p_value = p.value,
              pct = 100 * (exp(estimate) - 1),
              pct_low = 100 * (exp(conf.low) - 1), pct_high = 100 * (exp(conf.high) - 1),
              n = fit$nobs, n_schools = n_distinct(data$school_ID))
}
fmt <- function(tab) {
  tab |> transmute(Model = model, Term = term,
                   Coefficient = sprintf("%.4f%s", coef, stars(p_value)),
                   `(SE)` = sprintf("(%.4f)", se),
                   `% effect` = sprintf("%.1f%%", pct),
                   N = format(n, big.mark = ","), Schools = n_schools)
}

# =============================================================================
# Part A: apartments within 0.5 km of their nearest school
# =============================================================================
apt <- readRDS(file.path(path_processed, "apartments_ssi.rds")) |>
  mutate(log_area    = log(living_area),
         age_class   = na_to_unknown(age_class),
         condition   = na_to_unknown(condition),
         equipment   = na_to_unknown(equipment),
         flat_type   = na_to_unknown(flat_type),
         floor_class = na_to_unknown(cut(floor, c(-Inf, 0, 2, 5, Inf),
                                         labels = c("Ground", "1-2", "3-5", "6+"))),
         municipality = factor(municipality),
         ad_month    = factor(ad_month)) |>
  filter(!is.na(municipality))
apt_near <- filter(apt, dist_km <= settings$donut_near_km)

ctrl_apt <- "log_area + rooms + age_class + condition + equipment + flat_type +
             floor_class + balcony + elevator + fitted_kitchen + cellar + guest_wc"
fit_apt <- function(rhs, d) {
  lm_robust(as.formula(paste("log_price_sqm ~", rhs, "+", ctrl_apt)), data = d,
            fixed_effects = ~ municipality + ad_month,
            clusters = school_ID, se_type = "stata")
}
tab8 <- bind_rows(
  pick(fit_apt("high_ssi_mun", apt),      "high_ssi_munTRUE", "All within 2 km (baseline)", apt),
  pick(fit_apt("high_ssi_mun", apt_near), "high_ssi_munTRUE", "Near only (<= 0.5 km)", apt_near),
  pick(fit_apt("ssi", apt),               "ssi",              "All within 2 km (baseline)", apt),
  pick(fit_apt("ssi", apt_near),          "ssi",              "Near only (<= 0.5 km)", apt_near)
) |>
  mutate(term = recode(term, "high_ssi_munTRUE" = "Above municipal median",
                       "ssi" = "Per SSI level"))
write_csv(tab8, file.path(path_tables, "tab8_near_apartments.csv"))
writeLines(kable(fmt(tab8), format = "pipe"), file.path(path_tables, "tab8_near_apartments.md"))
print(as.data.frame(fmt(tab8)))

# =============================================================================
# Part B: houses for sale 2022, donut design with school fixed effects
# =============================================================================
schools <- readRDS(file.path(path_processed, "schools_by_cell.rds"))
school_flag <- schools |>
  mutate(high_ssi_mun = ssi > ssi_median_mun)   # same definition as for apartments

houses <- read_csv(file.path(path_raw, "CampusFile_HK_2022.csv"),
                   col_types = cols(.default = col_character()), progress = FALSE) |>
  filter(blid == settings$state) |>
  transmute(obid, ad_month = adat, ergg_1km,
            dup_group  = coalesce(to_num(duplicateid), to_num(obid)),
            price_sqm  = to_num(price_sqm),
            living_area = to_num(wohnflaeche),
            plot_area  = to_num(grundstuecksflaeche),
            rooms      = to_num(zimmeranzahl),
            year_built = to_num(baujahr),
            house_type = na_to_unknown(if_else(kategorie_Haus %in% missing_labels, NA, kategorie_Haus)),
            condition  = na_to_unknown(if_else(objektzustand %in% missing_labels, NA, objektzustand))) |>
  filter(!is.na(price_sqm), price_sqm > 0, !is.na(living_area),
         grepl("^[0-9]+_[0-9]+$", ergg_1km)) |>
  group_by(dup_group) |> slice_tail(n = 1) |> ungroup() |>
  inner_join(school_flag, by = "ergg_1km") |>
  filter(!is.na(ssi))
cut_h <- quantile(houses$price_sqm, settings$trim_quantiles)
houses <- houses |>
  filter(between(price_sqm, cut_h[1], cut_h[2])) |>
  mutate(distance_ring = case_when(
           dist_km <= settings$donut_near_km ~ "near",
           dist_km >  settings$donut_far_km[1] & dist_km <= settings$donut_far_km[2] ~ "far"),
         near      = distance_ring == "near",
         near_high = near & high_ssi_mun,
         near_low  = near & !high_ssi_mun,
         log_price_sqm = log(price_sqm),
         log_area  = log(living_area),
         log_plot  = log(pmax(coalesce(plot_area, median(plot_area, na.rm = TRUE)), 1)),
         plot_missing = is.na(plot_area),
         age_class = na_to_unknown(cut(year_built, c(-Inf, 1918, 1948, 1970, 1990, 2010, Inf))),
         ad_month  = factor(ad_month)) |>
  filter(!is.na(distance_ring)) |>
  group_by(school_ID) |> filter(any(near), any(!near)) |> ungroup() |>
  mutate(school_ID = factor(school_ID))

counts <- houses |>
  mutate(ssi_type = if_else(high_ssi_mun, "High SSI", "Low SSI")) |>
  count(ssi_type, distance_ring)
write_csv(counts, file.path(path_tables, "tab9a_donut_counts.csv"))
print(counts)

ctrl_h <- "log_area + log_plot + plot_missing + rooms + age_class + house_type + condition"
fit_h <- function(rhs) {
  lm_robust(as.formula(paste("log_price_sqm ~", rhs, "+", ctrl_h)), data = houses,
            fixed_effects = ~ school_ID + ad_month,
            clusters = school_ID, se_type = "stata")
}
h1 <- fit_h("near + near_high")    # near_high = near x high SSI
h2 <- fit_h("near + near:ssi")
h3 <- fit_h("near_low + near_high")
tab9 <- bind_rows(
  pick(h1, c("nearTRUE", "near_highTRUE"), "(1) Binary SSI", houses) |>
    mutate(term = recode(term, "nearTRUE" = "Near school", "near_highTRUE" = "Near x high SSI")),
  pick(h2, c("nearTRUE", "nearTRUE:ssi"), "(2) SSI 1-9", houses) |>
    mutate(term = recode(term, "nearTRUE" = "Near school", "nearTRUE:ssi" = "Near x SSI (per level)")),
  pick(h3, c("near_lowTRUE", "near_highTRUE"), "(3) Premium by group", houses) |>
    mutate(term = recode(term, "near_lowTRUE" = "Near, low-SSI school",
                         "near_highTRUE" = "Near, high-SSI school"))
)
write_csv(tab9, file.path(path_tables, "tab9_donut_houses.csv"))
writeLines(kable(fmt(tab9), format = "pipe"), file.path(path_tables, "tab9_donut_houses.md"))
print(as.data.frame(fmt(tab9)))

fig_dat <- filter(tab9, model == "(3) Premium by group") |>
  mutate(group = factor(if_else(grepl("low", term),
                                "Low-SSI school\n(at or below municipal median)",
                                "High-SSI school\n(above municipal median)"),
                        levels = c("Low-SSI school\n(at or below municipal median)",
                                   "High-SSI school\n(above municipal median)")))
fig9 <- ggplot(fig_dat, aes(x = group, y = pct)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(ymin = pct_low, ymax = pct_high), width = 0.12,
                colour = "#257de0", linewidth = 0.9) +
  geom_point(size = 3.6, colour = "#0f4a96") +
  geom_text(aes(label = sprintf("%+.1f%%", pct)), nudge_x = 0.2, size = 4, colour = "#191919") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Houses: price premium for living close to the school",
       subtitle = "Houses within 0.5 km vs. 1-3 km from the SAME elementary school (school FE, 95% CI)",
       x = NULL, y = "Price difference, near vs. far",
       caption = paste0("N = ", format(nrow(houses), big.mark = ","), " houses, ",
                        n_distinct(houses$school_ID), " schools. Controls: size, plot, rooms, age, type, condition, month FE.\n",
                        "SEs clustered by school. 0.5-1 km ring left out. Source: RWI-GEO-RED 2022, Schulministerium NRW.")) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666", size = 10),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(path_figures, "fig9_donut_houses.png"), fig9, width = 8, height = 5,
       dpi = 200, bg = "white")
message("Near-only and donut results written to output/.")
