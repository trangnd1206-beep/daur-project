# =============================================================================
# 03_regressions.R
# Regression analysis: log asking price per sqm on the School Social Index (SSI)
# of the nearest elementary school.
#
#   log(price_sqm)_i = a + b * SSI_s(i) + X_i'g + municipality FE + month FE + e_i
#
# Standard errors are clustered by school, because all apartments near the same
# school share the same SSI value.
#
# Input : data/processed/apartments_ssi.rds, data/processed/rentals_ssi.rds
# Output: output/tables/tab4a_binary_regressions.csv / .md  (lead result)
#         output/tables/tab4_main_regressions.csv / .md
#         output/tables/tab5_robustness.csv / .md
#         output/tables/tab6_ssi_levels.csv
#         output/figures/fig6_ssi_level_effects.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr)   # lm_robust(): OLS with fixed effects + clustered SEs
  library(ggplot2)
  library(scales)
  library(knitr)      # kable() for markdown tables
})

# ---- Data and control variables --------------------------------------------
# Missing values in categorical controls get their own "Unknown" category,
# so that we do not lose a third of the sample to missing information.
prepare <- function(d) {
  d |>
    mutate(
      log_area     = log(living_area),
      age_class    = forcats_na(age_class),
      condition    = forcats_na(condition),
      equipment    = forcats_na(equipment),
      flat_type    = forcats_na(flat_type),
      floor_class  = forcats_na(cut(floor, c(-Inf, 0, 2, 5, Inf),
                                    labels = c("Ground", "1-2", "3-5", "6+"))),
      municipality = factor(municipality),
      ad_month     = factor(ad_month)
    ) |>
    filter(!is.na(municipality))
}
forcats_na <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "Unknown"
  factor(x)
}

sales   <- readRDS(file.path(path_processed, "apartments_ssi.rds")) |> prepare()
rentals <- readRDS(file.path(path_processed, "rentals_ssi.rds"))     |> prepare()

controls <- "log_area + rooms + age_class + condition + equipment + flat_type +
             floor_class + balcony + elevator + fitted_kitchen + cellar + guest_wc"

# Helper: one regression with clustered SEs
run <- function(formula, data, fe = NULL) {
  f <- as.formula(formula)
  if (is.null(fe)) {
    lm_robust(f, data = data, clusters = school_ID, se_type = "stata")
  } else {
    # lm_robust() expects fixed_effects as a literal formula, so build the call
    eval(bquote(lm_robust(f, data = data, fixed_effects = .(as.formula(fe)),
                          clusters = school_ID, se_type = "stata")))
  }
}

# Helper: pull the SSI coefficient into one row
ssi_row <- function(fit, label, data, term = "ssi") {
  s <- summary(fit)$coefficients
  tibble(
    model        = label,
    coef         = s[term, "Estimate"],
    se           = s[term, "Std. Error"],
    p_value      = s[term, "Pr(>|t|)"],
    pct_effect   = 100 * (exp(s[term, "Estimate"]) - 1),  # % change per SSI level
    n            = fit$nobs,
    n_schools    = n_distinct(data$school_ID),
    r2           = fit$r.squared
  )
}
stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
fmt_table <- function(tab) {
  tab |>
    transmute(Model = model,
              `SSI coefficient` = sprintf("%.4f%s", coef, stars(p_value)),
              `(SE)`            = sprintf("(%.4f)", se),
              `% per SSI level` = sprintf("%.1f%%", pct_effect),
              N = trimws(format(n, big.mark = ",")),
              Schools = n_schools,
              `R²` = sprintf("%.3f", r2))
}

# =============================================================================
# Main models
# =============================================================================
# Step A (lead result): simple binary comparison.
# high_ssi_mun = nearest school's SSI is ABOVE the median SSI of all elementary
# schools in its municipality. Coefficient = % price difference between
# apartments near "above-median" and "at/below-median" schools.
b1 <- run("log_price_sqm ~ high_ssi_mun", sales)
b2 <- run(paste("log_price_sqm ~ high_ssi_mun +", controls), sales)
b3 <- run(paste("log_price_sqm ~ high_ssi_mun +", controls), sales, fe = "~ municipality + ad_month")
b4 <- run(paste("log_price_sqm ~ high_ssi_kreis +", controls), sales, fe = "~ municipality + ad_month")

binary <- bind_rows(
  ssi_row(b1, "(1) Above municipal median, no controls", sales, term = "high_ssi_munTRUE"),
  ssi_row(b2, "(2) + apartment controls", sales, term = "high_ssi_munTRUE"),
  ssi_row(b3, "(3) + municipality & month FE", sales, term = "high_ssi_munTRUE"),
  ssi_row(b4, "(4) Above district median instead", sales, term = "high_ssi_kreisTRUE")
)
write_csv(binary, file.path(path_tables, "tab4a_binary_regressions.csv"))
writeLines(kable(fmt_table(binary) |> rename(`High-SSI coefficient` = `SSI coefficient`,
                                             `% difference` = `% per SSI level`),
                 format = "pipe"),
           file.path(path_tables, "tab4a_binary_regressions.md"))

# Pooled sample (all apartment sizes) next to the family-sized sample.
# Shown side by side only; we do not test the difference formally.
pooled <- readRDS(file.path(path_processed, "apartments_ssi_pooled.rds")) |> prepare()
fe_main <- "~ municipality + ad_month"
pv <- bind_rows(
  ssi_row(run(paste("log_price_sqm ~ high_ssi_mun +", controls), pooled, fe_main),
          "Above municipal median: pooled (all sizes)", pooled, term = "high_ssi_munTRUE"),
  ssi_row(b3, "Above municipal median: family-sized", sales, term = "high_ssi_munTRUE"),
  ssi_row(run(paste("log_price_sqm ~ ssi +", controls), pooled, fe_main),
          "Per SSI level: pooled (all sizes)", pooled),
  ssi_row(run(paste("log_price_sqm ~ ssi +", controls), sales, fe_main),
          "Per SSI level: family-sized", sales)
)
write_csv(pv, file.path(path_tables, "tab4b_pooled_vs_family.csv"))
writeLines(kable(fmt_table(pv) |> rename(Coefficient = `SSI coefficient`, `% effect` = `% per SSI level`),
                 format = "pipe"),
           file.path(path_tables, "tab4b_pooled_vs_family.md"))

# Step B: per-level estimate (one SSI point)
m1 <- run("log_price_sqm ~ ssi", sales)
m2 <- run(paste("log_price_sqm ~ ssi +", controls), sales)
m3 <- run(paste("log_price_sqm ~ ssi +", controls), sales, fe = "~ municipality + ad_month")

main <- bind_rows(
  ssi_row(m1, "(1) SSI only", sales),
  ssi_row(m2, "(2) + apartment controls", sales),
  ssi_row(m3, "(3) + municipality & month FE", sales)
)
write_csv(main, file.path(path_tables, "tab4_main_regressions.csv"))
writeLines(kable(fmt_table(main), format = "pipe"),
           file.path(path_tables, "tab4_main_regressions.md"))

# =============================================================================
# SSI as categories (SSI 1 = reference): is the relationship linear?
# =============================================================================
m4 <- run(paste("log_price_sqm ~ ssi_f +", controls), sales, fe = "~ municipality + ad_month")
lvl <- broom::tidy(m4) |>
  filter(grepl("^ssi_f", term)) |>
  transmute(ssi = as.integer(sub("ssi_f", "", term)),
            coef = estimate, conf.low, conf.high) |>
  bind_rows(tibble(ssi = 1L, coef = 0, conf.low = 0, conf.high = 0)) |>
  arrange(ssi) |>
  left_join(count(sales, ssi, name = "n"), by = "ssi") |>
  mutate(across(c(coef, conf.low, conf.high), ~ 100 * (exp(.x) - 1), .names = "pct_{.col}"))
write_csv(lvl, file.path(path_tables, "tab6_ssi_levels.csv"))

fig6 <- ggplot(filter(lvl, n >= 50), aes(x = ssi, y = pct_coef)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_errorbar(aes(ymin = pct_conf.low, ymax = pct_conf.high),
                width = 0.15, colour = "#257de0", linewidth = 0.8) +
  geom_point(size = 3.2, colour = "#0f4a96") +
  geom_text(aes(label = if_else(ssi == 1, "Reference", sprintf("%+.0f%%", pct_coef))), nudge_x = 0.32, size = 3.4,
            colour = "#191919") +
  scale_x_continuous(breaks = 1:9) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Price difference compared with apartments near SSI 1 schools",
       subtitle = "Same municipality, same month, similar apartment (95% confidence intervals, SEs clustered by school)",
       x = "School Social Index of nearest elementary school",
       y = "Difference in price per sqm",
       caption = "SSI 9 not shown (only 16 apartments). Source: RWI-GEO-RED 2022, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666", size = 10),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(path_figures, "fig6_ssi_level_effects.png"), fig6,
       width = 8, height = 5, dpi = 200, bg = "white")

# =============================================================================
# Robustness checks (all with controls + municipality & month FE)
# =============================================================================
spec  <- paste("log_price_sqm ~ ssi +", controls)
fe    <- "~ municipality + ad_month"

near1km  <- filter(sales, dist_km <= 1)
no_big   <- filter(sales, !big_city)
public2  <- filter(sales, !is.na(ssi2)) |> mutate(ssi_avg = (ssi + ssi2) / 2)

r1 <- run(spec, near1km, fe)
r2 <- run(spec, no_big,  fe)
r3 <- run(paste("log_price_sqm ~ ssi_avg +", controls), public2, fe)
r4 <- run(paste("log_rent_sqm ~ ssi +", controls), rentals, fe)
r5 <- run(paste(spec, "+ log(n_pupils)"), filter(sales, !is.na(n_pupils)), fe)
big_flats <- filter(sales, living_area >= 75)
r6 <- run(spec, big_flats, fe)
# * Rental and sale apartments differ systematically (location, size, quality,
#   owner-occupiers vs. tenants), so the two estimates are not directly comparable.

robust <- bind_rows(
  ssi_row(m3, "Baseline (model 3)", sales),
  ssi_row(r1, "School within 1 km", near1km),
  ssi_row(r2, "Without big cities", no_big),
  ssi_row(r3, "Average SSI of two nearest schools", public2, term = "ssi_avg"),
  ssi_row(r5, "Control for school size", filter(sales, !is.na(n_pupils))),
  ssi_row(r6, "Larger family flats (75+ sqm)", big_flats),
  ssi_row(r4, "Rents instead of prices (WM 2022)*", rentals)
)
write_csv(robust, file.path(path_tables, "tab5_robustness.csv"))
writeLines(kable(fmt_table(robust), format = "pipe"),
           file.path(path_tables, "tab5_robustness.md"))

print(as.data.frame(fmt_table(binary))); print(as.data.frame(fmt_table(pv))); print(as.data.frame(fmt_table(main))); print(as.data.frame(fmt_table(robust)))
message("Regression tables and figure written to output/.")
