# =============================================================================
# 13_design1_descriptives.R
# Descriptives for design 1: do small and family apartments follow the same
# price gradient across the School Social Index?
#
# Input : data/processed/apartments_all_ssi.rds
# Output: output/tables/tab11_size_by_ssi.csv
#         output/figures/fig11_price_by_ssi_size.png
# =============================================================================

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({ library(ggplot2); library(scales) })

d <- readRDS(file.path(path_processed, "apartments_all_ssi.rds")) |>
  mutate(size = if_else(family, "Family (3+ rooms)", "Small (1-2 rooms)"))

tab <- d |>
  group_by(ssi, size) |>
  summarise(n = n(), median_price_sqm = median(price_sqm),
            mean_area = mean(living_area, na.rm = TRUE), .groups = "drop")
write_csv(tab, file.path(path_tables, "tab11_size_by_ssi.csv"))

fig11 <- ggplot(filter(tab, n >= 30), aes(ssi, median_price_sqm, colour = size)) +
  geom_line(linewidth = 1) + geom_point(size = 2.6) +
  scale_colour_manual(values = c("Family (3+ rooms)" = "#0f4a96", "Small (1-2 rooms)" = "#e0802a"),
                      name = NULL) +
  scale_x_continuous(breaks = 1:9) +
  scale_y_continuous(labels = label_comma(suffix = " €")) +
  labs(title = "Median asking price per sqm by SSI and apartment size",
       subtitle = "Both size groups fall with the SSI: the gradient is not specific to family apartments",
       x = "School Social Index of nearest elementary school (1 = least challenging)",
       y = "Median price per sqm",
       caption = "Levels with < 30 listings not shown. Source: RWI-GEO-RED 2022, Schulministerium NRW.") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "#666666", size = 9.5),
        plot.caption = element_text(colour = "#666666", size = 9, hjust = 0),
        panel.grid.minor = element_blank())
ggsave(file.path(path_figures, "fig11_price_by_ssi_size.png"), fig11,
       width = 8, height = 5, dpi = 200, bg = "white")
print(tab, n = 30)
