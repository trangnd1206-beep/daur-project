# =============================================================================
# 03b_donut_design.R
# Donut-style design (suggested in the seminar feedback).
#
# Problem: schools with a high SSI tend to be in poorer neighbourhoods, and we
# have no fine-grained socio-economic controls, so a simple SSI coefficient can
# pick up neighbourhood quality instead of school quality.
#
# Idea: compare apartments CLOSE to a school with apartments FARTHER AWAY that
# have the SAME nearest school (school fixed effects). Both groups share the
# wider neighbourhood; only the close ones are clearly "in the school's area".
# If buyers value school quality, the premium for being close should be
# smaller (or negative) when the school has a high SSI.
#
#   log(price_sqm)_i = b1 * near_i + b2 * near_i x highSSI_s + X_i'g
#                      + school FE + month FE + e_i
#
#   near : grid cell centre within 0.5 km of the nearest elementary school
#   far  : 1 to 3 km away (0.5-1 km is the "donut hole" and is left out)
#
# Why not "within 2 km vs. beyond 2 km"? Almost all NRW apartments (98%) have
# an elementary school within 2 km, so there are too few apartments beyond.
#
# Input : data/processed/apartments_ssi_anydist.rds
# Output: output/tables/tab8_donut.csv / .md
#         output/figures/fig9_donut.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr)
  library(ggplot2)
  library(knitr)
})

na_to_unknown <- function(x) {
  x <- as.character(x); x[is.na(x)] <- "Unknown"; factor(x)
}

donut <- readRDS(file.path(path_processed, "apartments_ssi_anydist.rds")) |>
  filter(!is.na(distance_ring)) |>
  mutate(
    near        = distance_ring == "near",
    ssi_type    = if_else(high_ssi_mun, "High SSI (above municipal median)",
                          "Low SSI (at or below median)"),
    near_low    = near & !high_ssi_mun,
    near_high   = near &  high_ssi_mun,
    log_area    = log(living_area),
    age_class   = na_to_unknown(age_class),
    condition   = na_to_unknown(condition),
    equipment   = na_to_unknown(equipment),
    flat_type   = na_to_unknown(flat_type),
    floor_class = na_to_unknown(cut(floor, c(-Inf, 0, 2, 5, Inf),
                                    labels = c("Ground", "1-2", "3-5", "6+"))),
    ad_month    = factor(ad_month),
    school_ID   = factor(school_ID)
  ) |>
  # school fixed effects need schools with both near AND far apartments
  group_by(school_ID) |>
  filter(any(near), any(!near)) |>
  ungroup()

controls <- "log_area + rooms + age_class + condition + equipment + flat_type +
             floor_class + balcony + elevator + fitted_kitchen + cellar + guest_wc"

counts <- count(donut, ssi_type, distance_ring)
print(counts); cat("Donut sample:", nrow(donut), "apartments\n")

# (1) Interaction model: does the proximity premium differ by SSI?
# (near_high = near x high SSI; the high-SSI main effect is absorbed by school FE)
d1 <- lm_robust(as.formula(paste("log_price_sqm ~ near + near_high +", controls)),
                data = donut, fixed_effects = ~ school_ID + ad_month,
                clusters = school_ID, se_type = "stata")
# (2) Same, but with the SSI as a number (1-9)
d2 <- lm_robust(as.formula(paste("log_price_sqm ~ near + near:ssi +", controls)),
                data = donut, fixed_effects = ~ school_ID + ad_month,
                clusters = school_ID, se_type = "stata")
# (3) Proximity premium separately for low- and high-SSI schools (for the chart)
d3 <- lm_robust(as.formula(paste("log_price_sqm ~ near_low + near_high +", controls)),
                data = donut, fixed_effects = ~ school_ID + ad_month,
                clusters = school_ID, se_type = "stata")

pick <- function(fit, terms, model) {
  broom::tidy(fit) |>
    filter(term %in% terms) |>
    transmute(model, term, coef = estimate, se = std.error, p_value = p.value,
              pct = 100 * (exp(estimate) - 1),
              pct_low = 100 * (exp(conf.low) - 1), pct_high = 100 * (exp(conf.high) - 1),
              n = fit$nobs, n_schools = n_distinct(donut$school_ID))
}
tab8 <- bind_rows(
  pick(d1, c("nearTRUE", "near_highTRUE"),             "(1) Binary SSI"),
  pick(d2, c("nearTRUE", "nearTRUE:ssi"),              "(2) SSI 1-9"),
  pick(d3, c("near_lowTRUE", "near_highTRUE"),         "(3) Premium by group")
) |>
  mutate(term = if_else(model == "(1) Binary SSI" & term == "near_highTRUE", "interaction", term),
         term = recode(term,
    "interaction"               = "Near x high SSI",
    "nearTRUE"                  = "Near school (<= 0.5 km)",
    "nearTRUE:ssi"              = "Near x SSI (per level)",
    "near_lowTRUE"              = "Near, low-SSI school",
    "near_highTRUE"             = "Near, high-SSI school"))
write_csv(tab8, file.path(path_tables, "tab8_donut.csv"))

stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
writeLines(kable(tab8 |> transmute(Model = model, Term = term,
                                   Coefficient = sprintf("%.4f%s", coef, stars(p_value)),
                                   `(SE)` = sprintf("(%.4f)", se),
                                   `% effect` = sprintf("%.1f%%", pct),
                                   N = n, Schools = n_schools),
                 format = "pipe"),
           file.path(path_tables, "tab8_donut.md"))
print(as.data.frame(tab8 |> select(model, term, coef, se, p_value, pct)))

# ---- Figure 9 -----------------------------------------------------------------
fig_dat <- filter(tab8, model == "(3) Premium by group") |>
  mutate(group = if_else(grepl("low", term), "Low-SSI school\n(at or below municipal median)",
                         "High-SSI school\n(above municipal median)"),
         group = factor(group, levels = c("Low-SSI school\n(at or below municipal median)",
                                          "High-SSI school\n(above municipal median)")))
fig9 <- ggplot(fig_dat, aes(x = group, y = pct)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(ymin = pct_low, ymax = pct_high), width = 0.12,
                colour = "#257de0", linewidth = 0.9) +
  geom_point(size = 3.6, colour = "#0f4a96") +
  geom_text(aes(label = sprintf("%+.1f%%", pct)), nudge_x = 0.2, size = 4, colour = "#191919") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Living close to the school: small premium only for low-SSI schools",
       subtitle = "Apartments within 0.5 km vs. 1-3 km from the SAME elementary school (school FE, 95% CI)",
       x = NULL, y = "Price difference, near vs. far",
       caption = "Controls: apartment characteristics, month FE. SEs clustered by school. 0.5-1 km ring left out.\nSource: RWI-GEO-RED 2022, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666", size = 10),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(path_figures, "fig9_donut.png"), fig9, width = 8, height = 5, dpi = 200, bg = "white")
message("Donut design written to output/.")
