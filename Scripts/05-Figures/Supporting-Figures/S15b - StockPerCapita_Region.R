## S15b - StockPerCapita_Region.R (exploratory companion of supporting figure S15)
## Historical stock per capita (t per person) by region, 1970-2024: same layout
## as S15 - StockIntensityRegion.R (metals and non-metallic minerals x the 4 end
## uses, plus "All construction" = buildings + civil infrastructure; shared y
## axis within each material). Metals are metal mass. The power sector stays
## inside civil infrastructure (no carve-out at this level).
## Grey band on the minerals "All construction" panel: sampled range of the
## per-capita ceiling on construction stock (STOCK_PC_CAP_CONSTRUCTION, min-max).
## Also: stock per capita (all construction) against GDP per capita, one line
## per region, and the regions whose per-capita stock changes by more than
## CHANGE_FLAG between 2016 and 2024.
##
## Inputs:  Parameters/Intermediate/stock_trajectory_1970_2024.csv
##          Parameters/UN-Population/population_region_historical.csv
##          Parameters/Worldbank-GDP/gdp_region.csv
##          Inputs/MC_Assumptions.xlsx (sheet Parameters, row STOCK_PC_CAP_CONSTRUCTION; via 00-Parameters.R)
## Outputs: Figures/Supporting-Figures/S15b_StockPerCapita_Region.png (+ SVG)
##          Figures/Exploratory/StockPerCapita_vs_GDPpc.png
##          Figures/Supporting-Figures/RawData/S15b_StockPerCapita_Region.csv
##          Figures/Supporting-Figures/RawData/S15b_StockPerCapita_Change_2016_2024.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8") # STOCK_PC_CAP_CONSTRUCTION_MIN / _MAX
pb_set_geom_defaults("small")

ENDUSE_LABELS <- c(
  "buildings" = "Buildings",
  "civil_infrastructure" = "Civil infrastructure",
  "all_construction" = "All construction",
  "machinery" = "Machinery",
  "short_lived" = "Short-lived products"
)
MATERIAL_LABELS <- c("Metal ores" = "Metals (t metal/person)", "Non-metallic minerals" = "Non-metallic minerals (t/person)")
CHANGE_FLAG <- 0.3 # flag |change| of per-capita stock 2016 -> 2024 above this


# Data --------------------------------------------------------------------

population_region <- read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE)
gdp_region <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE)

stock_region <- read_csv("Parameters/Intermediate/stock_trajectory_1970_2024.csv", show_col_types = FALSE)

# All construction = buildings + civil infrastructure
stock_region <- bind_rows(
  stock_region,
  stock_region %>%
    filter(end_use %in% c("buildings", "civil_infrastructure")) %>%
    group_by(Region, material, year) %>%
    summarise(stock_Mt = sum(stock_Mt), .groups = "drop") %>%
    mutate(end_use = "all_construction")
)

# Mt x 1e6 t/Mt / persons = t per person; GDP per capita in thousand $ (PPP 2021)
percap <- stock_region %>%
  left_join(population_region, by = c("Region", "year")) %>%
  left_join(gdp_region %>% dplyr::select(Region, year, GDP_PPP2021USD), by = c("Region", "year")) %>%
  filter(!is.na(population)) %>%
  mutate(
    t_cap = stock_Mt * 1e6 / population,
    gdp_cap_k = GDP_PPP2021USD / population / 1e3,
    end_use = factor(unname(ENDUSE_LABELS[end_use]), levels = unname(ENDUSE_LABELS)),
    material = factor(unname(MATERIAL_LABELS[material]), levels = unname(MATERIAL_LABELS)),
    Region = factor(Region, levels = names(PALETTE_REGIONS))
  )

# Panels: metals x 5 (4 end uses + all construction), minerals x buildings,
# civil infrastructure and all construction
# (mineral machinery and short-lived stock is ~0, not drawn)
# (markdown, drawn with ggtext: material name bold in its material-group colour, "stock" bold)
Y_TITLES <- setNames(
  c(
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Metal ores"]], "'>Metal</b> <b>stock</b> per capita<br>(t metal/person)"),
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Non-metallic minerals"]], "'>Non-metallic minerals</b><br><b>stock</b> per capita (t/person)")
  ),
  unname(MATERIAL_LABELS)
)
panels <- percap %>%
  distinct(material, end_use) %>%
  filter(!(material == MATERIAL_LABELS[["Non-metallic minerals"]] & end_use %in% c("Machinery", "Short-lived products"))) %>%
  arrange(material, end_use)

# Region key, drawn in the free cell right of the metal short-lived panel
region_key <- tibble::tibble(
  Region = factor(names(PALETTE_REGIONS), levels = names(PALETTE_REGIONS)),
  y = rev(seq_along(PALETTE_REGIONS))
)


# Figure: stock per capita by region ----------------------------------------

# One plot per material x end use (patchwork), so every panel carries its own
# y axis title and year labels; y range shared within each material
plots_region <- list()
for (i in seq_len(nrow(panels))) {
  row_top <- max(percap$t_cap[percap$material == panels$material[i]])
  # Sampled range of the per-capita ceiling on construction stock (03-RunSimulations.R):
  # drawn on the "All construction" minerals panel; the minerals row is extended to hold it
  is_minerals <- panels$material[i] == MATERIAL_LABELS[["Non-metallic minerals"]]
  cap_band <- is_minerals & panels$end_use[i] == "All construction"
  if (is_minerals) {
    row_top <- max(row_top, STOCK_PC_CAP_CONSTRUCTION_MAX)
  }
  plots_region[[i]] <- ggplot(
    percap %>% filter(material == panels$material[i], end_use == panels$end_use[i]),
    aes(x = year, y = t_cap, colour = Region)
  ) +
    annotate(
      "rect",
      xmin = -Inf, xmax = Inf, ymin = STOCK_PC_CAP_CONSTRUCTION_MIN, ymax = STOCK_PC_CAP_CONSTRUCTION_MAX,
      fill = "grey70", alpha = if (cap_band) 0.5 else 0
    ) +
    annotate(
      "text",
      x = 1972, y = (STOCK_PC_CAP_CONSTRUCTION_MIN + STOCK_PC_CAP_CONSTRUCTION_MAX) / 2, hjust = 0, colour = "grey25",
      size = pb_annot_size("small", 7),
      label = if (cap_band) paste0("Ceiling range, ", STOCK_PC_CAP_CONSTRUCTION_MIN, "-", STOCK_PC_CAP_CONSTRUCTION_MAX, " t/person") else ""
    ) +
    geom_line(linewidth = 0.45) +
    scale_colour_manual(values = PALETTE_REGIONS, guide = "none") +
    scale_x_continuous(breaks = c(1980, 2000, 2020), expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, row_top * 1.05)) +
    labs(title = as.character(panels$end_use[i]), x = NULL, y = Y_TITLES[[as.character(panels$material[i])]]) +
    theme_pb_small() +
    theme(
      plot.title = element_text(size = 8), plot.margin = margin(t = 4, r = 4, b = 4, l = 4, unit = "pt"),
      axis.title.y = ggtext::element_markdown(lineheight = 1.1)
    )
}
plots_region[[nrow(panels) + 1]] <- ggplot(region_key, aes(x = 0, y = y, label = Region, colour = Region)) +
  geom_text(hjust = 0, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = PALETTE_REGIONS, guide = "none") +
  coord_cartesian(xlim = c(0, 1), ylim = c(-1, length(PALETTE_REGIONS) + 1)) +
  theme_void()
# Rows: metals (buildings, civil, all construction); metals (machinery,
# short-lived) + region key; minerals (buildings, civil, all construction)
fig_region <- patchwork::wrap_plots(plots_region, design = "ABC\nDEI\nFGH")

dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S15b_StockPerCapita_Region.png", fig_region, units = "cm", dpi = 600, width = 17.4, height = 15.5)
ggsave("Figures/SVG/Supporting-Figures/S15b_StockPerCapita_Region.svg", fig_region, units = "cm", width = 17.4, height = 15.5)
clean_svg("Figures/SVG/Supporting-Figures/S15b_StockPerCapita_Region.svg")
write_csv(
  percap %>% dplyr::select(Region, material, end_use, year, stock_Mt, population, t_cap, gdp_cap_k),
  "Figures/Supporting-Figures/RawData/S15b_StockPerCapita_Region.csv"
)


# Figure: stock per capita vs GDP per capita (all construction) ---------------

# One line per region, 1970-2024 in year order; points every 10 years
vs_gdp <- percap %>%
  filter(end_use == "All construction", !is.na(gdp_cap_k)) %>%
  arrange(Region, year)
VS_TITLES <- setNames(
  c(
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Non-metallic minerals"]], "'>Non-metallic minerals</b><br><b>stock</b> per capita (t/person)"),
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Metal ores"]], "'>Metal</b> <b>stock</b> per capita<br>(t metal/person)")
  ),
  c(MATERIAL_LABELS[["Non-metallic minerals"]], MATERIAL_LABELS[["Metal ores"]])
)

plots_vs <- list()
for (m in names(VS_TITLES)) {
  vs_m <- vs_gdp %>% filter(material == m)
  plots_vs[[m]] <- ggplot(vs_m, aes(x = gdp_cap_k, y = t_cap, colour = Region)) +
    geom_path(linewidth = 0.45) +
    geom_point(data = vs_m %>% filter(year %% 10 == 0), size = 0.9) +
    scale_colour_manual(values = PALETTE_REGIONS, guide = "none") +
    scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50), labels = scales::label_dollar(accuracy = 1)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
    labs(x = "GDP per capita (thousand 2021 $ PPP, log scale)", y = VS_TITLES[[m]]) +
    theme_pb_wide() +
    theme(axis.title.y = ggtext::element_markdown(lineheight = 1.1))
}
# Region key inside the first panel (top left is empty: low income, low stock)
key_y_top <- max(vs_gdp$t_cap[vs_gdp$material == names(VS_TITLES)[1]]) * 1.02
plots_vs[[1]] <- plots_vs[[1]] +
  geom_text(
    data = region_key %>% mutate(x = min(vs_gdp$gdp_cap_k), y_key = key_y_top * (1 - 0.065 * (length(PALETTE_REGIONS) - y))),
    aes(x = x, y = y_key, label = Region),
    hjust = 0, fontface = "bold", size = pb_annot_size("wide", 7)
  )
fig_vs <- patchwork::wrap_plots(plots_vs, ncol = 2) +
  patchwork::plot_annotation(
    title = "All construction (buildings + civil infrastructure), 1970-2024",
    caption = "Points: every 10 years, 1970-2020. Lines end in 2024.",
    tag_levels = "a",
    theme = theme_pb_wide() + theme(plot.caption = element_text(colour = "#666666", hjust = 0))
  )

dir.create("Figures/Exploratory", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Exploratory/StockPerCapita_vs_GDPpc.png", fig_vs, units = "cm", dpi = 600, width = 17.4, height = 8.7, bg = "white")


# Flag: per-capita stock change 2016 -> 2024 above CHANGE_FLAG ----------------

change_2016_2024 <- percap %>%
  filter(year %in% c(2016L, 2024L)) %>%
  dplyr::select(Region, material, end_use, year, t_cap) %>%
  pivot_wider(names_from = year, values_from = t_cap, names_prefix = "t_cap_") %>%
  mutate(change = t_cap_2024 / t_cap_2016 - 1, flag = abs(change) > CHANGE_FLAG) %>%
  arrange(desc(abs(change)))
write_csv(change_2016_2024, "Figures/Supporting-Figures/RawData/S15b_StockPerCapita_Change_2016_2024.csv")

cat("Per-capita stock change 2016 -> 2024 above", 100 * CHANGE_FLAG, "%:\n")
print(
  change_2016_2024 %>%
    filter(flag) %>%
    mutate(across(c(t_cap_2016, t_cap_2024), \(x) signif(x, 3)), change = scales::percent(change, accuracy = 1)) %>%
    dplyr::select(-flag) %>%
    as.data.frame()
)

# EoF
