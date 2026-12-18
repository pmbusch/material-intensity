## S18 - RecoveredSurplus.R (supporting figure S18)
## Recovered surplus: secondary_spilled_Mt, the recovered pool a region cannot
## absorb in its own demand (metals) or room (minerals), since there is no trade
## between regions. (a) world, 2025-FORECAST_END; (b) minerals at FORECAST_END
## by region (the metal median and quartiles are 0 in every region). Median and
## interquartile range across runs. Metals in ore equivalent, gold excluded.
##
## Input:   Results/MC/mc_results.parquet
## Outputs: Figures/Supporting-Figures/S18_RecoveredSurplus.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S18a_world.csv, S18b_region.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("small")
library(patchwork)

SURPLUS_COLORS <- PALETTE_MATERIAL_GROUPS[c("Non-metallic minerals", "Metal ores")]


# Data --------------------------------------------------------------------

surplus <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::select(run_id, region, material_group, year, secondary_spilled_Mt) |>
  filter(material_group %in% STOCK_GROUPS, year >= 2025L) |>
  collect() |>
  mutate(group = if_else(material_group == "nonmetallic_minerals", "Non-metallic minerals", "Metal ores")) |>
  group_by(run_id, region, group, year) |>
  summarise(surplus_Gt = sum(secondary_spilled_Mt, na.rm = TRUE) / 1e3, .groups = "drop")

# Runs are summed first, so quantiles are across world or regional run totals
world <- surplus |>
  group_by(run_id, group, year) |>
  summarise(surplus_Gt = sum(surplus_Gt), .groups = "drop") |>
  group_by(group, year) |>
  summarise(
    p25 = quantile(surplus_Gt, 0.25), p50 = median(surplus_Gt), p75 = quantile(surplus_Gt, 0.75),
    runs_with_surplus = mean(surplus_Gt > 0), .groups = "drop"
  )

region_end <- surplus |>
  filter(year == FORECAST_END) |>
  group_by(region, group) |>
  summarise(p25 = quantile(surplus_Gt, 0.25), p50 = median(surplus_Gt), p75 = quantile(surplus_Gt, 0.75), .groups = "drop")

region_order <- region_end |>
  filter(group == "Non-metallic minerals") |>
  arrange(p75, p50) |>
  pull(region)
region_end <- region_end |> mutate(region = factor(region, levels = region_order))

print(as.data.frame(world |> filter(year %in% c(2030, 2045, FORECAST_END))), digits = 3)
print(as.data.frame(region_end |> arrange(group, desc(region))), digits = 3)


# Panel a: world ----------------------------------------------------------

world_labels <- tibble::tibble(
  group = c("Non-metallic minerals", "Metal ores"),
  year = c(2034, 2040),
  y = max(world$p75) * c(0.55, 0.04)
)

p_world <- ggplot(world, aes(x = year, colour = group, fill = group)) +
  geom_ribbon(aes(ymin = p25, ymax = p75), colour = NA, alpha = 0.3) +
  geom_line(aes(y = p50), linewidth = 0.6) +
  geom_text(data = world_labels, aes(y = y, label = group), fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = SURPLUS_COLORS, guide = "none") +
  scale_fill_manual(values = SURPLUS_COLORS, guide = "none") +
  scale_x_continuous(breaks = seq(2030, FORECAST_END, 10), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(title = "World", x = NULL, y = "Recovered surplus (Gt/yr)") +
  theme_pb_small()


# Panel b: regions --------------------------------------------------------

p_region <- ggplot(filter(region_end, group == "Non-metallic minerals"), aes(y = region)) +
  geom_linerange(aes(xmin = p25, xmax = p75), linewidth = 0.6, colour = SURPLUS_COLORS[["Non-metallic minerals"]]) +
  geom_point(aes(x = p50), size = 1.6, colour = SURPLUS_COLORS[["Non-metallic minerals"]]) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(title = paste("Non-metallic minerals by region,", FORECAST_END), x = "Recovered surplus (Gt/yr)", y = NULL) +
  theme_pb_small()


# Save --------------------------------------------------------------------

wrap_plots(p_world, p_region, nrow = 1) +
  plot_annotation(tag_levels = "a")
dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S18_RecoveredSurplus.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17.4, height = 8.7)
ggsave("Figures/SVG/Supporting-Figures/S18_RecoveredSurplus.svg", ggplot2::last_plot(), units = "cm", width = 17.4, height = 8.7)
clean_svg("Figures/SVG/Supporting-Figures/S18_RecoveredSurplus.svg")
write_csv(world, "Figures/Supporting-Figures/RawData/S18a_world.csv")
write_csv(region_end, "Figures/Supporting-Figures/RawData/S18b_region.csv")

# EoF
