## S10 - StockIntensityRegion.R (supporting figure S10)
## Historical stock intensity (kg per $ GDP) by region, 1970-2024: metals and
## non-metallic minerals x the 4 end uses, plus "All construction" (buildings +
## civil infrastructure) per material; shared y axis within each material. Metals
## are metal mass. The power sector stays inside civil infrastructure (no
## carve-out at this level). Mineral machinery and short-lived panels (stock ~0)
## are not drawn; regions are keyed in the free cell.
## Per-capita version (exploratory): Scripts/98-Exploratory/47-StockPerCapita_Region.R.
##
## Inputs:  Parameters/Intermediate/stock_trajectory_1970_2024.csv
##          Parameters/Worldbank-GDP/gdp_region.csv
## Outputs: Figures/Supporting-Figures/S10_StockIntensity_Region.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S10_StockIntensity_Region.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("small")

ENDUSE_LABELS <- c(
  "buildings" = "Buildings",
  "civil_infrastructure" = "Civil infrastructure",
  "all_construction" = "All construction",
  "machinery" = "Machinery",
  "short_lived" = "Short-lived products"
)
MATERIAL_LABELS <- c("Metal ores" = "Metals (kg metal/$)", "Non-metallic minerals" = "Non-metallic minerals (kg/$)")


# Data --------------------------------------------------------------------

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

intensity <- stock_region %>%
  left_join(gdp_region, by = c("Region", "year")) %>%
  filter(!is.na(GDP_PPP2021USD)) %>%
  mutate(
    mg = stock_Mt * 1e9 / GDP_PPP2021USD,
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
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Metal ores"]], "'>Metal</b> <b>stock</b> per GDP<br>(kg metal/$)"),
    paste0("<b style='color:", PALETTE_MATERIAL_GROUPS[["Non-metallic minerals"]], "'>Non-metallic minerals</b><br><b>stock</b> per GDP (kg/$)")
  ),
  unname(MATERIAL_LABELS)
)
panels <- intensity %>%
  distinct(material, end_use) %>%
  filter(!(material == MATERIAL_LABELS[["Non-metallic minerals"]] & end_use %in% c("Machinery", "Short-lived products"))) %>%
  arrange(material, end_use)

# Region key, drawn in the free cell right of the metal short-lived panel
region_key <- tibble::tibble(
  Region = factor(names(PALETTE_REGIONS), levels = names(PALETTE_REGIONS)),
  y = rev(seq_along(PALETTE_REGIONS))
)


# Figure ------------------------------------------------------------------

# One plot per material x end use (patchwork), so every panel carries its own
# y axis title and year labels; y range shared within each material row
plots_region <- list()
for (i in seq_len(nrow(panels))) {
  row_top <- max(intensity$mg[intensity$material == panels$material[i]])
  plots_region[[i]] <- ggplot(
    intensity %>% filter(material == panels$material[i], end_use == panels$end_use[i]),
    aes(x = year, y = mg, colour = Region)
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
ggsave("Figures/Supporting-Figures/S10_StockIntensity_Region.png", fig_region, units = "cm", dpi = 600, width = 17.4, height = 15.5)
ggsave("Figures/SVG/Supporting-Figures/S10_StockIntensity_Region.svg", fig_region, units = "cm", width = 17.4, height = 15.5)
clean_svg("Figures/SVG/Supporting-Figures/S10_StockIntensity_Region.svg")
write_csv(
  intensity %>% dplyr::select(Region, material, end_use, year, stock_Mt, mg),
  "Figures/Supporting-Figures/RawData/S10_StockIntensity_Region.csv"
)

# EoF
