# =============================================================================
# 11_within_cell_model.R
# Design 1: family vs. small apartments in the same 1 km grid cell.
#
#   log(price_sqm)_icm = b * (SSI_c x Family_i) + rooms_i + X_i'g
#                        + grid-cell FE_c + month FE_m + e_icm
#
# The grid-cell fixed effects absorb everything that all apartments in a cell
# share: neighbourhood income, amenities, distance to the centre, and also the
# SSI level itself. b measures how the price premium of family-sized
# apartments (3+ rooms) changes with the SSI of the nearest elementary school.
# Small apartments (1-2 rooms) are the comparison group: their buyers are less
# likely to have school-age children.
#
# SEs are clustered by school (the level at which SSI varies).
#
# Input : data/processed/apartments_all_ssi.rds
# Output: output/tables/tab8_within_cell.csv / .md
#         output/tables/tab9_within_cell_groups.csv
#         output/figures/fig9_family_premium_by_ssi.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr); library(ggplot2); library(scales); library(knitr)
})

na_cat <- function(x) { x <- as.character(x); x[is.na(x)] <- "Unknown"; factor(x) }

d <- readRDS(file.path(path_processed, "apartments_all_ssi.rds")) |>
  mutate(
    log_area     = log(living_area),
    age_class    = na_cat(age_class),
    condition    = na_cat(condition),
    equipment    = na_cat(equipment),
    flat_type    = na_cat(flat_type),
    floor_class  = na_cat(cut(floor, c(-Inf, 0, 2, 5, Inf),
                              labels = c("Ground", "1-2", "3-5", "6+"))),
    ssi_x_family = ssi * family,
    municipality = factor(municipality),
    cell         = factor(ergg_1km),
    ad_month     = factor(ad_month),
    ssi_group    = cut(ssi, c(0, 3, 6, 9), labels = c("low", "mid", "high"))
  ) |>
  filter(!is.na(municipality), !is.na(log_area))

both <- filter(d, cell_has_both)

# Controls: room-count dummies absorb the family main effect
controls <- "rooms_f + log_area + age_class + condition + equipment + flat_type +
             floor_class + balcony + elevator + fitted_kitchen + cellar + guest_wc"

fit <- function(rhs, data, fe) {
  f <- as.formula(paste("log_price_sqm ~", rhs, "+", controls))
  eval(bquote(lm_robust(f, data = data, fixed_effects = .(as.formula(fe)),
                        clusters = school_ID, se_type = "stata")))
}
row <- function(m, label, data, term = "ssi_x_family") {
  s <- summary(m)$coefficients
  tibble(model = label, term = term,
         coef = s[term, "Estimate"], se = s[term, "Std. Error"],
         p_value = s[term, "Pr(>|t|)"],
         pct_effect = 100 * (exp(s[term, "Estimate"]) - 1),
         n = m$nobs, n_cells = n_distinct(data$ergg_1km),
         n_schools = n_distinct(data$school_ID), r2 = m$r.squared)
}

# (1) Approach A on all sizes: SSI level effect + extra slope for family flats
m1 <- fit("ssi + ssi_x_family", d, "~ municipality + ad_month")
# (2) Design 1: grid-cell FE, SSI level absorbed
m2 <- fit("ssi_x_family", d, "~ cell + ad_month")
# (3) Design 1 on cells that contain both types only (same estimate, cleaner N)
m3 <- fit("ssi_x_family", both, "~ cell + ad_month")
# (4) Large family flats (4+ rooms) only vs. small flats: stronger family signal
big <- filter(d, !family | rooms >= 4)
m4 <- fit("ssi_x_family", big, "~ cell + ad_month")
# (5) Placebo: 2-room vs. 1-room flats (neither is family-sized) -> expect ~0
plc <- filter(d, !family) |> mutate(two_room = rooms >= 2, ssi_x_two = ssi * two_room)
m5 <- fit("ssi_x_two", plc, "~ cell + ad_month")
# (6) Without the five big cities
m6 <- fit("ssi_x_family", filter(d, !municipality %in% c(5315000, 5913000, 5112000, 5111000, 5113000)),
          "~ cell + ad_month")

tab <- bind_rows(
  row(m1, "(1) Municipality FE: SSI level", d, "ssi"),
  row(m1, "(1) Municipality FE: SSI x family", d),
  row(m2, "(2) Grid-cell FE: SSI x family (main)", d),
  row(m3, "(3) Cells with both types only", both),
  row(m4, "(4) 4+ rooms vs. 1-2 rooms", big),
  row(m5, "(5) Placebo: 2 rooms vs. 1 room", plc, "ssi_x_two"),
  row(m6, "(6) Without big cities", filter(d, !municipality %in% c(5315000, 5913000, 5112000, 5111000, 5113000)))
)

stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
fmt <- function(t) t |>
  transmute(Model = model,
            Coefficient = sprintf("%.4f%s", coef, stars(p_value)),
            `(SE)` = sprintf("(%.4f)", se),
            `% per SSI level` = sprintf("%.1f%%", pct_effect),
            N = trimws(format(n, big.mark = ",")),
            Cells = n_cells, Schools = n_schools, `R²` = sprintf("%.3f", r2))

write_csv(tab, file.path(path_tables, "tab8_within_cell.csv"))
writeLines(kable(fmt(tab), format = "pipe"), file.path(path_tables, "tab8_within_cell.md"))

# -----------------------------------------------------------------------------
# Family premium by SSI group (low 1-3 = reference), grid-cell FE
# -----------------------------------------------------------------------------
d <- mutate(d, fam_mid = family & ssi_group == "mid", fam_high = family & ssi_group == "high")
m7 <- fit("fam_mid + fam_high", d, "~ cell + ad_month")
grp <- broom::tidy(m7) |>
  filter(term %in% c("fam_midTRUE", "fam_highTRUE")) |>
  transmute(group = c("SSI 4-6", "SSI 7-9"), coef = estimate, conf.low, conf.high) |>
  bind_rows(tibble(group = "SSI 1-3", coef = 0, conf.low = 0, conf.high = 0), x = _) |>
  mutate(across(c(coef, conf.low, conf.high), ~ 100 * (exp(.x) - 1)))
write_csv(grp, file.path(path_tables, "tab9_within_cell_groups.csv"))

fig9 <- ggplot(grp, aes(group, coef)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.12,
                colour = "#257de0", linewidth = 0.8) +
  geom_point(size = 3.2, colour = "#0f4a96") +
  geom_text(aes(label = if_else(group == "SSI 1-3", "Reference", sprintf("%+.1f%%", coef))),
            nudge_x = 0.25, size = 3.6, colour = "#191919") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Family-apartment premium relative to small apartments in the same 1 km cell",
       subtitle = "Change vs. cells near SSI 1-3 schools; grid-cell & month FE, controls, 95% CI clustered by school",
       x = "School Social Index of nearest elementary school", y = "Change in family premium",
       caption = "Family = 3+ rooms, small = 1-2 rooms. Source: RWI-GEO-RED 2022, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "#666666", size = 9.5),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())
ggsave(file.path(path_figures, "fig9_family_premium_by_ssi.png"), fig9,
       width = 8, height = 5, dpi = 200, bg = "white")

print(fmt(tab)); print(grp)
