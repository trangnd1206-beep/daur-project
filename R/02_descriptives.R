# =============================================================================
# 02_descriptives.R
# Descriptive statistics and charts for the analysis sample.
#
# Input : data/processed/apartments_ssi.rds   (from 01_build_data.R)
# Output: output/tables/tab1_summary_stats.csv
#         output/tables/tab2_by_ssi_level.csv
#         output/tables/tab3_by_ssi_group.csv
#         output/figures/fig1_sample_by_ssi.png
#         output/figures/fig2_price_by_ssi.png
#         output/figures/fig3_price_by_ssi_city.png
#         output/figures/fig4_features_by_ssi.png
#         output/figures/fig5_price_vs_distance.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
})

df <- readRDS(file.path(path_processed, "apartments_ssi.rds"))

# ---- Shared chart style -----------------------------------------------------
col_main   <- "#257de0"   # single-series colour (blue)
col_second <- "#f47230"   # second series (orange)
col_text   <- "#191919"
col_muted  <- "#666666"
col_grid   <- "#e6e6e6"

theme_project <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.title         = element_text(face = "bold", colour = col_text, size = 15),
      plot.subtitle      = element_text(colour = col_muted, margin = margin(b = 10)),
      plot.caption       = element_text(colour = col_muted, size = 9, hjust = 0),
      axis.title         = element_text(colour = col_muted, size = 11),
      axis.text          = element_text(colour = col_muted),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(colour = col_grid, linewidth = 0.4),
      legend.position    = "top",
      legend.justification = "left",
      legend.title       = element_blank(),
      strip.text         = element_text(face = "bold", colour = col_text, hjust = 0),
      plot.background    = element_rect(fill = "white", colour = NA)
    )
}
save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path(path_figures, name), plot, width = width, height = height,
         dpi = 200, bg = "white")
}
source_note <- "Source: RWI-GEO-RED (ImmobilienScout24) 2022, Schulministerium NRW. Apartments for sale, 3+ rooms and 60+ sqm."
ssi_axis    <- "School Social Index of nearest elementary school (1 = least, 9 = most challenging)"

# =============================================================================
# Tables
# =============================================================================

# ---- Table 1: summary statistics ------------------------------------------
num_vars <- c(
  "Asking price (EUR)"          = "price",
  "Price per sqm (EUR)"         = "price_sqm",
  "Living area (sqm)"           = "living_area",
  "Rooms"                       = "rooms",
  "Year built"                  = "year_built",
  "Floor"                       = "floor",
  "Balcony (share)"             = "balcony",
  "Elevator (share)"            = "elevator",
  "Fitted kitchen (share)"      = "fitted_kitchen",
  "SSI of nearest school"       = "ssi",
  "Distance to school (km)"     = "dist_km",
  "Pupils at school"            = "n_pupils"
)
tab1 <- lapply(names(num_vars), function(lbl) {
  x <- as.numeric(df[[num_vars[[lbl]]]])
  tibble(Variable = lbl,
         N      = sum(!is.na(x)),
         Mean   = mean(x, na.rm = TRUE),
         SD     = sd(x, na.rm = TRUE),
         Min    = min(x, na.rm = TRUE),
         Median = median(x, na.rm = TRUE),
         Max    = max(x, na.rm = TRUE))
}) |> bind_rows() |>
  mutate(across(Mean:Max, ~ round(.x, 2)))
write_csv(tab1, file.path(path_tables, "tab1_summary_stats.csv"))

# ---- Tables 2 and 3: apartment characteristics by SSI ------------------------
describe_by <- function(data, group) {
  data |>
    group_by({{ group }}) |>
    summarise(
      n_apartments       = n(),
      n_schools          = n_distinct(school_ID),
      mean_price_sqm     = mean(price_sqm),
      median_price_sqm   = median(price_sqm),
      mean_living_area   = mean(living_area, na.rm = TRUE),
      mean_rooms         = mean(rooms),
      mean_year_built    = mean(year_built, na.rm = TRUE),
      share_balcony      = mean(balcony),
      share_elevator     = mean(elevator),
      share_big_city     = mean(big_city),
      mean_dist_km       = mean(dist_km),
      .groups = "drop"
    ) |>
    mutate(across(where(is.double), ~ round(.x, 2)))
}
tab2 <- describe_by(df, ssi)
tab3 <- describe_by(df, ssi_group)
write_csv(tab2, file.path(path_tables, "tab2_by_ssi_level.csv"))
write_csv(tab3, file.path(path_tables, "tab3_by_ssi_group.csv"))

# ---- Data diagnostics ----------------------------------------------------------
# (a) How far are family apartments from their nearest elementary school?
#     (sample before the 2 km rule; shows why a near-vs-far design is hard)
anydist <- readRDS(file.path(path_processed, "apartments_ssi_anydist.rds"))
tab_dist <- anydist |>
  mutate(band = cut(dist_km, c(0, 0.5, 1, 2, 3, Inf), include.lowest = TRUE,
                    labels = c("0-0.5 km", "0.5-1 km", "1-2 km", "2-3 km", "> 3 km"))) |>
  count(band, name = "apartments") |>
  mutate(share = round(100 * apartments / sum(apartments), 1))
write_csv(tab_dist, file.path(path_tables, "tab_diag_distance.csv"))

# (b) Missing information in the control variables (coded as "Unknown")
tab_miss <- tibble(
  variable = c("Year built", "Condition", "Equipment quality", "Flat type", "Floor"),
  missing_pct = round(100 * c(mean(is.na(df$year_built)), mean(is.na(df$condition)),
                              mean(is.na(df$equipment)), mean(is.na(df$flat_type)),
                              mean(is.na(df$floor))), 1))
write_csv(tab_miss, file.path(path_tables, "tab_diag_missing.csv"))

# =============================================================================
# Figures
# =============================================================================

# ---- Figure 1: how many apartments per SSI level ------------------------------
fig1 <- ggplot(tab2, aes(x = factor(ssi), y = n_apartments)) +
  geom_col(fill = col_main, width = 0.7) +
  geom_text(aes(label = comma(n_apartments)), vjust = -0.5, colour = col_text, size = 3.6) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Most apartments are near schools with a low or medium SSI",
       subtitle = "Number of apartments by School Social Index of the nearest elementary school",
       x = ssi_axis, y = "Apartments", caption = source_note) +
  theme_project()
save_fig(fig1, "fig1_sample_by_ssi.png")

# ---- Figure 2: price per sqm by SSI level -------------------------------------
fig2 <- ggplot(df, aes(x = factor(ssi), y = price_sqm)) +
  geom_boxplot(fill = "#b6d5f8", colour = col_main, width = 0.6,
               outlier.shape = NA, linewidth = 0.5) +
  stat_summary(fun = median, geom = "point", colour = "#0f4a96", size = 2.5) +
  geom_text(data = tab2, aes(x = factor(ssi), y = median_price_sqm,
                             label = comma(round(median_price_sqm))),
            nudge_x = 0.42, size = 3, colour = col_text) +
  scale_y_continuous(labels = label_comma()) +
  coord_cartesian(ylim = c(0, 8000)) +   # zoom without dropping data
  labs(title = "Asking prices fall as the school's social index rises",
       subtitle = "Price per sqm by SSI level (box = middle 50%, dot and label = median)",
       x = ssi_axis, y = "Asking price per sqm (EUR)", caption = source_note) +
  theme_project()
save_fig(fig2, "fig2_price_by_ssi.png")

# ---- Figure 3: same gradient in big cities and elsewhere? ---------------------
tab_city <- df |>
  mutate(area = if_else(big_city, "Big cities", "Rest of NRW")) |>
  group_by(area, ssi) |>
  summarise(median_price_sqm = median(price_sqm), n = n(), .groups = "drop") |>
  filter(n >= 20)   # hide cells with too few apartments to be reliable

fig3 <- ggplot(tab_city, aes(x = ssi, y = median_price_sqm, colour = area)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3, stroke = 1.2, fill = "white", shape = 21) +
  scale_colour_manual(values = c("Big cities" = col_main,
                                 "Rest of NRW" = col_second)) +
  scale_x_continuous(breaks = 1:9) +
  scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
  labs(title = "Big cities are pricier, but prices fall with SSI in both",
       subtitle = "Median price per sqm by SSI level (levels with fewer than 20 apartments hidden)",
       x = ssi_axis, y = "Median price per sqm (EUR)",
       caption = paste0(source_note, "\nBig cities: Dortmund, Duisburg, Duesseldorf, Essen (Cologne has no SSI data).")) +
  theme_project()
save_fig(fig3, "fig3_price_by_ssi_city.png")

# ---- Figure 4: do the apartments themselves differ? ---------------------------
features <- df |>
  group_by(ssi_group) |>
  summarise(`Living area (sqm)`      = mean(living_area, na.rm = TRUE),
            `Built before 1949 (%)`  = 100 * mean(year_built < 1949, na.rm = TRUE),
            `Has balcony (%)`        = 100 * mean(balcony),
            `Has elevator (%)`       = 100 * mean(elevator),
            .groups = "drop") |>
  pivot_longer(-ssi_group, names_to = "feature", values_to = "value") |>
  mutate(ssi_group = factor(sub(" \\(", "\n(", ssi_group),
                            levels = sub(" \\(", "\n(", levels(df$ssi_group))))

fig4 <- ggplot(features, aes(x = ssi_group, y = value)) +
  geom_col(fill = col_main, width = 0.6) +
  geom_text(aes(label = round(value)), vjust = -0.5, size = 3.4, colour = col_text) +
  facet_wrap(~ feature, scales = "free_y", nrow = 1) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Apartments differ somewhat across SSI groups",
       subtitle = "Mean characteristics by SSI group of the nearest elementary school: a reason to control for them",
       x = NULL, y = NULL, caption = source_note) +
  theme_project() +
  theme(axis.text.x = element_text(size = 9))
save_fig(fig4, "fig4_features_by_ssi.png", width = 11, height = 4.8)

# ---- Figure 5: price vs distance to the school --------------------------------
dist_tab <- df |>
  mutate(dist_band = cut(dist_km, breaks = seq(0, 2, 0.25), include.lowest = TRUE)) |>
  group_by(dist_band, ssi_group) |>
  summarise(median_price_sqm = median(price_sqm), n = n(), .groups = "drop") |>
  filter(n >= 20)

fig5 <- ggplot(dist_tab, aes(x = dist_band, y = median_price_sqm,
                             colour = ssi_group, group = ssi_group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.6) +
  scale_colour_manual(values = c("Low need (1-3)" = "#0f4a96",
                                 "Medium (4-6)"   = "#519ced",
                                 "High need (7-9)" = col_second)) +
  scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
  labs(title = "The SSI gap holds at every distance from the school",
       subtitle = "Median price per sqm by distance band and SSI group",
       x = "Distance from grid cell centre to nearest elementary school (km)",
       y = "Median price per sqm (EUR)", caption = source_note) +
  theme_project() +
  theme(axis.text.x = element_text(size = 9))
save_fig(fig5, "fig5_price_vs_distance.png", width = 9, height = 5)

message("Descriptive tables and figures written to output/.")
