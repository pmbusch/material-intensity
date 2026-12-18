## S16 - MetalStockIntensity.R (supporting figure S16)
## Historical world stock intensity (kg metal per $ GDP) by end use, one panel
## per metal, Figure 2 style. Stock is metal mass (aluminum, not bauxite). The
## power sector is carved out of civil engineering per metal exactly as in
## Figure 2 (EIA capacity x model t/GW, 1980 on; 1970-79 extended back with the
## 1980-1990 average annual change). Free y axis per panel.
##
## Inputs:  Parameters/Intermediate/stock_trajectory_subenduse.csv
##          Parameters/EIA-Capacity/capacity_region_historical.csv
##          Parameters/Simulation/power_capacity_anchor.csv, power_material_intensity.csv
##          Parameters/Worldbank-GDP/gdp_world.csv
## Outputs: Figures/Supporting-Figures/S16_MetalStockIntensity.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S16_MetalStockIntensity.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8") # BATTERY_GWH_PER_GW, POWER_CARVEOUT_SUB_USE
pb_set_geom_defaults("largeFont")

HIST_END <- 2024L
SUB_USE_LABELS <- c(
  "residential" = "Residential Bldg",
  "non_residential" = "Non-residential Bldg",
  "roads" = "Roads",
  "civil_engineering" = "Civil eng.",
  "machinery_group" = "Machinery",
  "vehicles_group" = "Vehicles",
  "durables" = "Durables",
  "packaging" = "Packaging"
)
METAL_LABELS <- c(
  "Metal_Fe" = "a  Iron",
  "Metal_Al" = "b  Aluminum",
  "Metal_Cu" = "c  Copper",
  "Metal_OtherNonFe" = "d  Other non-ferrous"
)


# Data --------------------------------------------------------------------

gdp_world_hist <- read_csv("Parameters/Worldbank-GDP/gdp_world.csv", show_col_types = FALSE)
stock_subenduse_hist <- read_csv("Parameters/Intermediate/stock_trajectory_subenduse.csv", show_col_types = FALSE) %>%
  filter(material %in% names(METAL_LABELS))

# Power sector stock per region x metal: same construction as Figure 2 SECTION A
eia_gw <- read_csv("Parameters/EIA-Capacity/capacity_region_historical.csv", show_col_types = FALSE) %>%
  filter(year <= HIST_END)

EIA_SPLIT <- c(coal = "fossil", gas = "fossil", oil = "fossil", solar_pv = "solar", solar_csp = "solar", wind_onshore = "wind", wind_offshore = "wind")
power_split <- read_csv("Parameters/Simulation/power_capacity_anchor.csv", show_col_types = FALSE) %>%
  mutate(eia_tech = coalesce(unname(EIA_SPLIT[tech]), tech)) %>%
  group_by(region, eia_tech) %>%
  mutate(split = if (sum(cap_2025_gw) > 0) cap_2025_gw / sum(cap_2025_gw) else 1 / n()) %>%
  ungroup() %>%
  dplyr::select(region, tech, eia_tech, split)

power_units_hist <- eia_gw %>%
  inner_join(power_split, by = c("region", "eia_tech"), relationship = "many-to-many") %>%
  transmute(region, year, unit_key = tech, units = gw * split)
power_units_hist <- bind_rows(
  power_units_hist,
  eia_gw %>%
    filter(eia_tech %in% c("solar", "wind")) %>%
    group_by(region, year) %>%
    summarise(units = BATTERY_GWH_PER_GW * sum(gw), .groups = "drop") %>%
    mutate(unit_key = "battery")
)

POWER_MATERIAL_LABEL <- setNames(names(METAL_KEYS), METAL_KEYS)
power_hist_region <- power_units_hist %>%
  inner_join(read_csv("Parameters/Simulation/power_material_intensity.csv", show_col_types = FALSE), by = "unit_key", relationship = "many-to-many") %>%
  mutate(material = unname(POWER_MATERIAL_LABEL[material_group])) %>%
  filter(!is.na(material)) %>%
  group_by(Region = region, material, year) %>%
  summarise(power_Mt = sum(units * t_per_unit) / 1e6, .groups = "drop") # GW x t/GW -> Mt

# Carve the power stock out of civil engineering, per region x metal x year
stock_net <- stock_subenduse_hist %>%
  left_join(power_hist_region %>% mutate(sub_use = POWER_CARVEOUT_SUB_USE), by = c("Region", "material", "sub_use", "year")) %>%
  mutate(stock_Mt = stock_Mt - coalesce(power_Mt, 0)) %>%
  dplyr::select(-power_Mt)
stopifnot(all(stock_net$stock_Mt[stock_net$sub_use == POWER_CARVEOUT_SUB_USE] >= 0))

# World S/G per metal x end use
stock_mg <- stock_net %>%
  mutate(end_use_label = SUB_USE_LABELS[sub_use]) %>%
  group_by(material, end_use_label, year) %>%
  summarise(stock_Mt = sum(stock_Mt, na.rm = TRUE), .groups = "drop") %>%
  filter(stock_Mt > 0)

power_mg <- power_hist_region %>%
  group_by(material, year) %>%
  summarise(stock_Mt = sum(power_Mt), .groups = "drop") %>%
  mutate(end_use_label = "Power sector")

intensity <- bind_rows(stock_mg, power_mg) %>%
  left_join(gdp_world_hist, by = "year") %>%
  filter(!is.na(GDP_PPP2017USD), year <= HIST_END) %>%
  mutate(mg = stock_Mt * 1e9 / GDP_PPP2017USD)

# EIA starts in 1980: extend S/G back to 1970 (display only) with the average
# annual change over 1980-1990, linear from the 1980 value (floored at 0)
power_back <- intensity %>%
  filter(end_use_label == "Power sector") %>%
  group_by(material) %>%
  summarise(mg_1980 = mg[year == 1980L], slope = (mg[year == 1990L] - mg[year == 1980L]) / 10, .groups = "drop") %>%
  tidyr::crossing(year = 1970:1979) %>%
  transmute(material, year, end_use_label = "Power sector", mg = pmax(0, mg_1980 - slope * (1980L - year)))

intensity <- bind_rows(intensity, power_back) %>%
  mutate(metal = factor(unname(METAL_LABELS[material]), levels = unname(METAL_LABELS))) %>%
  arrange(metal, end_use_label, year)

cat("World metal stock", HIST_END, "(Gt, should equal the stock file total):",
    round(sum(intensity$stock_Mt[intensity$year == HIST_END], na.rm = TRUE) / 1e3, 2), "vs",
    round(sum(stock_subenduse_hist$stock_Mt[stock_subenduse_hist$year == HIST_END]) / 1e3, 2), "\n")


# Figure ------------------------------------------------------------------

# End-of-line labels on a ladder: sorted by HIST_END value, each pushed up to
# keep at least LABEL_GAP of the panel's height from the one below
LABEL_GAP <- 0.06
line_labels <- intensity %>%
  group_by(metal) %>%
  mutate(top = max(mg)) %>%
  filter(year == HIST_END) %>%
  arrange(metal, mg) %>%
  mutate(y_lab = purrr::accumulate(pmax(mg, first(top) * LABEL_GAP / 2), ~ max(.y, .x + first(top) * LABEL_GAP))) %>%
  ungroup()

# One plot per metal (patchwork), so every panel carries its own y axis title and year labels
plots_metal <- list()
for (m in levels(intensity$metal)) {
  plots_metal[[m]] <- ggplot(intensity %>% filter(metal == m), aes(x = year, y = mg, colour = end_use_label)) +
    geom_line(linewidth = 0.6) +
    geom_segment(data = line_labels %>% filter(metal == m), aes(x = HIST_END + 0.3, xend = HIST_END + 2.7, y = mg, yend = y_lab), linewidth = 0.15) +
    geom_text(data = line_labels %>% filter(metal == m), aes(x = HIST_END + 3, y = y_lab, label = end_use_label), hjust = 0, show.legend = FALSE) +
    scale_colour_manual(values = PALETTE_SUBENDUSE, guide = "none") +
    scale_x_continuous(breaks = seq(1970, 2020, 10), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08)), limits = c(0, NA)) +
    coord_cartesian(xlim = c(1970, 2066), clip = "off") +
    labs(title = m, x = NULL, y = "Metal stock per GDP (kg metal/$)") +
    theme_pb_large() +
    theme(plot.title = element_text(size = 9, hjust = 0))
}
fig_metal <- patchwork::wrap_plots(plots_metal, ncol = 2)

dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S16_MetalStockIntensity.png", fig_metal, units = "cm", dpi = 600, width = 17.4, height = 13)
ggsave("Figures/SVG/Supporting-Figures/S16_MetalStockIntensity.svg", fig_metal, units = "cm", width = 17.4, height = 13)
clean_svg("Figures/SVG/Supporting-Figures/S16_MetalStockIntensity.svg")
write_csv(
  intensity %>% dplyr::select(metal, end_use = end_use_label, year, stock_Mt, mg),
  "Figures/Supporting-Figures/RawData/S16_MetalStockIntensity.csv"
)

# EoF
