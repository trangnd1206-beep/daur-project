# =============================================================================
# 12_boundary_robustness.R
# Robustness for design 1: boundary design between neighbouring grid cells
# (in the spirit of Black 1999; Bayer, Ferreira & McMillan 2007).
#
# A "boundary pair" is two adjacent 1 km cells (sharing an edge) whose nearest
# elementary school differs. Apartments on both sides of such a boundary share
# most neighbourhood features but are linked to different schools. With a
# fixed effect for each pair, the SSI coefficient is identified only from the
# SSI difference across the boundary.
#
#   log(price_sqm)_ipm = b * SSI_s(i) + X_i'g + pair FE_p + month FE_m + e
#
# A cell can border several other cells, so its listings can appear in several
# pairs (stacked data). SEs are clustered by school.
#
# Input : data/processed/apartments_ssi.rds      (family-sized, 01_build_data.R)
#         data/processed/apartments_all_ssi.rds  (all sizes, 10_build_all_sizes.R)
# Output: output/tables/tab10_boundary.csv / .md
#         output/figures/fig10_boundary_pairs.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(estimatr); library(ggplot2); library(scales); library(knitr)
})

na_cat <- function(x) { x <- as.character(x); x[is.na(x)] <- "Unknown"; factor(x) }
prepare <- function(d) d |>
  mutate(log_area    = log(living_area),
         age_class   = na_cat(age_class), condition = na_cat(condition),
         equipment   = na_cat(equipment), flat_type = na_cat(flat_type),
         floor_class = na_cat(cut(floor, c(-Inf, 0, 2, 5, Inf),
                                  labels = c("Ground", "1-2", "3-5", "6+"))),
         ad_month    = factor(ad_month)) |>
  filter(!is.na(municipality), !is.na(log_area))

fam <- readRDS(file.path(path_processed, "apartments_ssi.rds")) |> prepare()
all <- readRDS(file.path(path_processed, "apartments_all_ssi.rds")) |> prepare() |>
  mutate(ssi_x_family = ssi * family)

# -----------------------------------------------------------------------------
# 1. Boundary pairs: edge-adjacent cells with different nearest schools
# -----------------------------------------------------------------------------
# One row per cell (a cell can straddle a municipal border: take the most common)
cells <- count(fam, ergg_1km, school_ID, ssi, municipality) |>
  group_by(ergg_1km) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |>
  mutate(y = as.integer(sub("_.*", "", ergg_1km)),
         x = as.integer(sub(".*_", "", ergg_1km)))

nb <- bind_rows(mutate(cells, y2 = y + 1L, x2 = x),   # neighbour to the north
                mutate(cells, y2 = y,      x2 = x + 1L)) # neighbour to the east
pairs <- nb |>
  inner_join(transmute(cells, y2 = y, x2 = x, cell_b = ergg_1km, school_b = school_ID,
                       ssi_b = ssi, muni_b = municipality), by = c("y2", "x2")) |>
  transmute(pair = paste(ergg_1km, cell_b, sep = "|"), cell_a = ergg_1km, cell_b,
            school_a = school_ID, school_b, ssi_a = ssi, ssi_b,
            same_muni = municipality == muni_b)

all_pairs      <- nrow(pairs)
boundary_pairs <- filter(pairs, school_a != school_b)
message(all_pairs, " adjacent cell pairs with family listings, ",
        nrow(boundary_pairs), " across a school boundary, ",
        sum(boundary_pairs$ssi_a != boundary_pairs$ssi_b), " with different SSI.")

stack <- function(d, p) {
  long <- bind_rows(transmute(p, pair, ergg_1km = cell_a, same_muni),
                    transmute(p, pair, ergg_1km = cell_b, same_muni))
  inner_join(d, long, by = "ergg_1km", relationship = "many-to-many") |>
    mutate(pair = factor(pair))
}
fam_b <- stack(fam, boundary_pairs)
all_b <- stack(all, boundary_pairs)

# -----------------------------------------------------------------------------
# 2. Regressions
# -----------------------------------------------------------------------------
controls <- "log_area + rooms + age_class + condition + equipment + flat_type +
             floor_class + balcony + elevator + fitted_kitchen + cellar + guest_wc"
fit <- function(rhs, data, fe) {
  f <- as.formula(paste("log_price_sqm ~", rhs, "+", controls))
  eval(bquote(lm_robust(f, data = data, fixed_effects = .(as.formula(fe)),
                        clusters = school_ID, se_type = "stata")))
}
row <- function(m, label, data, term = "ssi") {
  s <- summary(m)$coefficients
  tibble(model = label, term = term, coef = s[term, "Estimate"], se = s[term, "Std. Error"],
         p_value = s[term, "Pr(>|t|)"], pct_effect = 100 * (exp(s[term, "Estimate"]) - 1),
         n = m$nobs, n_listings = n_distinct(data$obid),
         n_pairs = if ("pair" %in% names(data)) n_distinct(data$pair) else NA_integer_,
         n_schools = n_distinct(data$school_ID), r2 = m$r.squared)
}

fam_b_m <- mutate(fam_b, municipality = factor(municipality))
b0 <- fit("ssi", fam_b_m, "~ municipality + ad_month")       # same sample, approach A FE
b1 <- fit("ssi", fam_b, "~ pair + ad_month")                 # boundary design
b2 <- fit("ssi", filter(fam_b, same_muni), "~ pair + ad_month")
all_b <- mutate(all_b, rooms_f = factor(rooms_f))
b3 <- fit("ssi + ssi_x_family", all_b, "~ pair + ad_month")  # boundary + design 1

tab <- bind_rows(
  row(b0, "Boundary sample, municipality FE (approach A)", fam_b_m),
  row(b1, "Boundary pair FE (family flats)", fam_b),
  row(b2, "Boundary pair FE, both cells in same municipality", filter(fam_b, same_muni)),
  row(b3, "Boundary pair FE, all sizes: SSI level", all_b),
  row(b3, "Boundary pair FE, all sizes: SSI x family", all_b, "ssi_x_family")
)
write_csv(tab, file.path(path_tables, "tab10_boundary.csv"))
stars <- function(p) case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
writeLines(kable(tab |> transmute(Model = model,
                                  Coefficient = sprintf("%.4f%s", coef, stars(p_value)),
                                  `(SE)` = sprintf("(%.4f)", se),
                                  `% per SSI level` = sprintf("%.1f%%", pct_effect),
                                  `Obs. (stacked)` = trimws(format(n, big.mark = ",")),
                                  Listings = trimws(format(n_listings, big.mark = ",")),
                                  Pairs = n_pairs, Schools = n_schools),
                 format = "pipe"),
           file.path(path_tables, "tab10_boundary.md"))

# -----------------------------------------------------------------------------
# 3. Figure: price gap vs. SSI gap across each boundary
# -----------------------------------------------------------------------------
cell_mean <- fam |> group_by(ergg_1km) |>
  summarise(lp = mean(log_price_sqm), n = n(), .groups = "drop")
gaps <- boundary_pairs |>
  inner_join(rename(cell_mean, cell_a = ergg_1km, lp_a = lp, n_a = n), by = "cell_a") |>
  inner_join(rename(cell_mean, cell_b = ergg_1km, lp_b = lp, n_b = n), by = "cell_b") |>
  mutate(d_ssi = ssi_b - ssi_a, d_lp = lp_b - lp_a) |>
  group_by(d_ssi) |>
  summarise(gap = 100 * (exp(weighted.mean(d_lp, pmin(n_a, n_b))) - 1),
            pairs = n(), .groups = "drop") |>
  filter(pairs >= 20)

fig10 <- ggplot(gaps, aes(d_ssi, gap)) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_smooth(method = "lm", se = FALSE, colour = "#bbbbbb", linewidth = 0.6,
              formula = y ~ x, mapping = aes(weight = pairs)) +
  geom_point(aes(size = pairs), colour = "#0f4a96") +
  scale_size_area(max_size = 7, name = "Boundary pairs") +
  scale_x_continuous(breaks = -6:6) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Price gap across neighbouring cells vs. SSI gap of their schools",
       subtitle = "Family apartments; each point averages boundary pairs with the same SSI difference (raw, no controls)",
       x = "SSI difference across the boundary (b - a)",
       y = "Price per sqm difference (b - a)",
       caption = "Pairs: edge-adjacent 1 km cells assigned to different nearest elementary schools; SSI gaps with < 20 pairs not shown.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "#666666", size = 9.5),
        plot.caption = element_text(colour = "#666666", size = 8.5, hjust = 0),
        panel.grid.minor = element_blank())
ggsave(file.path(path_figures, "fig10_boundary_pairs.png"), fig10,
       width = 8, height = 5, dpi = 200, bg = "white")

cat(readLines(file.path(path_tables, "tab10_boundary.md")), sep = "\n")
