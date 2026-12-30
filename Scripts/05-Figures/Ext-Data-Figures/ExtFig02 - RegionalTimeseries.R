## =============================================================================
## ExtFig02 - RegionalTimeseries.R
## Companions to Figure 1a/1b (historical DMC, UNEP, 1970-2024):
##   Extended Data Figure 2 (17.4 x 19.5 cm):
##     (a) fig_s27b: one panel per region, DMC stacked by material group for the
##         historical years (free y per region), then to FORECAST_END the MC median
##         (dashed) and the BAND_LO-BAND_HI band of total consumption.
##     (b) p_s22: 10-year average growth of DMC, (DMC_t / DMC_t-10)^(1/10) - 1, world
##         and the four material groups, extended to FORECAST_END: per run, the same
##         growth on the UNEP series continued with the run (runs rescaled to the
##         UNEP 2024 level); median (dashed) + BAND_LO-BAND_HI band across runs, and
##         a bar per series at FORECAST_END with the same interval (as in Figure 2).
##   S01 (fig_s28): the same growth, history only, (a) by region + world,
##        (b) by material group (world).
##   Exploratory (fig_s27): panel a of ExtFig02 without projections.
## Object names and section titles below keep the old numbers (S27, S27b, S28, S22).
## Reads Parameters/UNEP-Materials/materials_region_DMC.csv, Results/MC/mc_results.parquet
## and Results/MC/mc_state_2024.csv; saves to Figures/Ext-Data-Figures/,
## Figures/Supporting-Figures/ and Figures/Exploratory/ (+ SVG, RawData).
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("largeFont")

MA_YEARS <- 10L # moving-average window for S28 (years)
BAND_LO <- 0.10 # band and end bars of the projections: percentiles across runs
BAND_HI <- 0.90
MAT_GROUP_LEVELS <- c("Non-metallic minerals", "Biomass", "Fossil fuels", "Metal ores") # bottom -> top, as in Figure 1b


# Load data and map to material groups (same mapping as Figure 1b) --------------

df <- read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE) |>
  filter(abs(DMC_Mt) > 0.1, DMC_Mt > 0) |>
  filter(!str_detect(material_category, "Waste for ")) |>
  mutate(
    material_group = case_when(
      material_category %in%
        c(
          "Coal",
          "Natural Gas",
          "Petroleum",
          "Oil shale and tar sands",
          "Refined fossil fuels mainly for fuel e.g. LPG gasoline diesel",
          "Other products mainly from fossil fuels e.g. plastics"
        ) ~ "Fossil fuels",
      material_category %in%
        c(
          "Crops",
          "Crop Residues",
          "Wood",
          "Grazed biomass and fodder crops",
          "Non-wild animal products",
          "Wild catch and harvest",
          "Products mainly from biomass nec.",
          "Mixed / complex products nec."
        ) ~ "Biomass",
      material_category %in% c("Ferrous ores", "Non-ferrous ores", "Products mainly from metals nec.") ~ "Metal ores",
      material_category %in%
        c(
          "Non-metallic minerals - construction dominant",
          "Non-metallic minerals - industrial or agricultural dominant",
          "Products mainly from non-metallic minerals"
        ) ~ "Non-metallic minerals",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(material_group))

# Region panels ordered by 2024 GDP per capita (highest first)
region_levels <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  filter(year == 2024, Region %in% unique(df$Region)) |>
  inner_join(
    read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |> filter(year == 2024),
    by = c("Region", "year")
  ) |>
  arrange(desc(GDP_PPP2021USD / population)) |>
  pull(Region)

region_mat <- df |>
  group_by(Region, year, material_group) |>
  summarise(DMC_Gt = sum(DMC_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  mutate(
    Region = factor(Region, levels = region_levels),
    material_group = factor(material_group, levels = rev(MAT_GROUP_LEVELS))
  )


# S27: DMC by region, stacked by material group ----------------------------------

# Thick black boundary on top of each material group (as in Figure 1b)
boundary_s27 <- region_mat |>
  arrange(Region, year, desc(material_group)) |>
  group_by(Region, year) |>
  mutate(top = cumsum(DMC_Gt)) |>
  ungroup()

# Direct labels: colour-coded key in the empty upper-left corner of the South Asia
# panel (its early years are low), stacked in the same order as the areas
LABEL_REGION <- "South Asia"
y_top_s27 <- max(boundary_s27$top[boundary_s27$Region == LABEL_REGION])
labels_s27 <- tibble::tibble(
  Region = factor(LABEL_REGION, levels = region_levels),
  material_group = rev(MAT_GROUP_LEVELS), # top of the stack first
  year = 1972,
  mid_y = y_top_s27 * (0.95 - 0.1 * (seq_along(MAT_GROUP_LEVELS) - 1))
)

# One plot per region (patchwork), so every panel carries its own y axis title
plots_s27 <- list()
for (r in region_levels) {
  plots_s27[[r]] <- ggplot(region_mat |> filter(Region == r), aes(x = year, y = DMC_Gt, fill = material_group)) +
    geom_area(colour = "black", linewidth = 0.05, alpha = 0.9) +
    geom_line(data = boundary_s27 |> filter(Region == r), aes(x = year, y = top, group = material_group), colour = "black", linewidth = 0.3, inherit.aes = FALSE) +
    geom_text(
      data = labels_s27 |> filter(Region == r), aes(x = year, y = mid_y, label = sub("Non-metallic ", "Non-metallic\n", material_group), colour = material_group),
      inherit.aes = FALSE, hjust = 0, vjust = 1, lineheight = 0.85, fontface = "bold", size = pb_annot_size("largeFont", 8)
    ) +
    scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
    scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
    scale_x_continuous(breaks = seq(1970, 2020, 25), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) + # precision from breaks (Oceania: 0.5 Gt steps)
    coord_cartesian(clip = "off") +
    labs(title = str_wrap(r, 18), x = NULL, y = "Material consumption (Gt)") +
    theme_pb_large() +
    theme(plot.title = element_text(size = 9, lineheight = 0.9))
}
fig_s27 <- patchwork::wrap_plots(plots_s27, ncol = 4)

dir.create("Figures/SVG/Exploratory/", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Exploratory/RegionalTimeseries.png", fig_s27, units = "cm", dpi = 600, width = 8.7 * 2, height = 8.7 * 1.4)
ggsave("Figures/SVG/Exploratory/RegionalTimeseries.svg", fig_s27, units = "cm", width = 8.7 * 2, height = 8.7 * 1.4)
clean_svg("Figures/SVG/Exploratory/RegionalTimeseries.svg")
write_csv(region_mat, "Figures/Exploratory/RegionalTimeseries.csv")
cat("  Saved: Figures/Exploratory/RegionalTimeseries.png\n")


# S27b (ExtFig02 panel a): S27 extended to FORECAST_END with MC projections --------
# Historical (1970-2024) as the S27 stacked area; projections (2025-FORECAST_END) as
# one dashed median line + BAND_LO-BAND_HI band of total consumption (all four groups), across MC runs.

proj_region_mat <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year > 2024L, year <= FORECAST_END) |>
  dplyr::select(run_id, region, material_group, year, primary_consumption_Mt) |>
  dplyr::collect() |>
  filter(material_group %in% c(METAL_GROUPS_ALL, "biomass", "fossil_fuels", "nonmetallic_minerals"), region %in% region_levels) |>
  group_by(Region = region, run_id, year) |>
  summarise(DMC_Gt = sum(primary_consumption_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  group_by(Region, year) |>
  summarise(
    med = stats::median(DMC_Gt),
    lo = stats::quantile(DMC_Gt, BAND_LO),
    hi = stats::quantile(DMC_Gt, BAND_HI),
    .groups = "drop"
  ) |>
  mutate(Region = factor(Region, levels = region_levels))

# Direct labels: same corner as S27, rescaled to the panel's new top (projection bands)
y_top_s27b <- max(c(y_top_s27, proj_region_mat$hi[proj_region_mat$Region == LABEL_REGION]))
labels_s27b <- labels_s27 |>
  mutate(mid_y = y_top_s27b * (0.95 - 0.1 * (seq_along(MAT_GROUP_LEVELS) - 1)))

# Band / median key (as in Figure 2), in the empty upper-left corner of the last
# region's panel (lowest GDP per capita: its history is low against the projection)
LEGEND_REGION <- region_levels[length(region_levels)]
y_top_legend <- max(proj_region_mat$hi[proj_region_mat$Region == LEGEND_REGION])

# One plot per region (patchwork), so every panel carries its own y axis title
plots_s27b <- list()
for (r in region_levels) {
  plots_s27b[[r]] <- ggplot() +
    geom_area(data = region_mat |> filter(Region == r), aes(x = year, y = DMC_Gt, fill = material_group), colour = "black", linewidth = 0.05, alpha = 0.9) +
    geom_line(data = boundary_s27 |> filter(Region == r), aes(x = year, y = top, group = material_group), colour = "black", linewidth = 0.3) +
    geom_ribbon(data = proj_region_mat |> filter(Region == r), aes(x = year, ymin = lo, ymax = hi), fill = "grey50", alpha = 0.3) +
    geom_line(data = proj_region_mat |> filter(Region == r), aes(x = year, y = med), colour = "black", linewidth = 0.5, linetype = "dashed") +
    geom_text(
      data = labels_s27b |> filter(Region == r), aes(x = year, y = mid_y, label = sub("Non-metallic ", "Non-metallic\n", material_group), colour = material_group),
      hjust = 0, vjust = 1, lineheight = 0.85, fontface = "bold", size = pb_annot_size("largeFont", 8)
    ) +
    scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
    scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
    scale_x_continuous(breaks = seq(1970, FORECAST_END, 30), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
    coord_cartesian(clip = "off") +
    labs(title = str_wrap(r, 18), x = NULL, y = "Material consumption (Gt)") +
    theme_pb_large() +
    theme(plot.title = element_text(size = 9, lineheight = 0.9))
  if (r == LEGEND_REGION) {
    plots_s27b[[r]] <- plots_s27b[[r]] +
      # Figure 2 style key: band with the median line through it, labels at its edges
      annotate("rect", xmin = 1974, xmax = 1985, ymin = y_top_legend * 0.68, ymax = y_top_legend * 0.94, fill = "grey50", alpha = 0.3, colour = NA) +
      annotate("segment", x = 1973, xend = 1986, y = y_top_legend * 0.81, yend = y_top_legend * 0.81, colour = "black", linewidth = 0.5, linetype = "dashed") +
      annotate("text", x = 1987, y = y_top_legend * 0.94, label = paste0(round(BAND_HI * 100), "%ile"), hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30") +
      annotate("text", x = 1987, y = y_top_legend * 0.81, label = "median", hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30") +
      annotate("text", x = 1987, y = y_top_legend * 0.68, label = paste0(round(BAND_LO * 100), "%ile"), hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30")
  }
  # Panel tag of the block of region panels, in the first one
  if (r == region_levels[1]) {
    plots_s27b[[r]] <- plots_s27b[[r]] +
      annotate("text", x = -Inf, y = Inf, label = "a", hjust = -0.6, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11))
  }
}
fig_s27b <- patchwork::wrap_plots(plots_s27b, ncol = 4)


# S28: 10-year moving-average growth of DMC --------------------------------------
# Growth over the trailing MA_YEARS window, annualised: (DMC_t / DMC_t-10)^(1/10) - 1,
# first value at 1970 + MA_YEARS.

growth_region <- df |>
  group_by(series = Region, year) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  bind_rows(
    df |>
      group_by(year) |>
      summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
      mutate(series = "World")
  ) |>
  arrange(series, year) |>
  group_by(series) |>
  mutate(growth = (DMC_Mt / dplyr::lag(DMC_Mt, MA_YEARS))^(1 / MA_YEARS) - 1) |>
  ungroup() |>
  filter(!is.na(growth))

growth_mat <- df |>
  group_by(series = material_group, year) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  arrange(series, year) |>
  group_by(series) |>
  mutate(growth = (DMC_Mt / dplyr::lag(DMC_Mt, MA_YEARS))^(1 / MA_YEARS) - 1) |>
  ungroup() |>
  filter(!is.na(growth))

# Shared y range so the two panels compare fairly
y_rng_s28 <- range(c(growth_region$growth, growth_mat$growth, 0))
y_lim_s28 <- y_rng_s28 + c(-0.05, 0.05) * diff(y_rng_s28)
x_lim_s28 <- c(1970L + MA_YEARS, max(df$year))

# Direct labels inside the panels, hand-set next to each line (year, growth)
labels_s28a <- tibble::tribble(
  ~series, ~year, ~growth, ~hjust,
  "Middle East & North Africa", 1985.2, 0.074, 0,
  "East Asia", 2012, 0.0745, 0.5,
  "South Asia", 2023.8, 0.042, 1,
  "World", 1980.25, 0.032, 0,
  "Latin America", 2016.7, 0.0175, 1,
  "Oceania", 2016.2, 0.0108, 1,
  "Sub-Saharan Africa", 1991.8, 0.007, 0,
  "North America", 2013, -0.0155, 0.5,
  "Europe & Russia", 2000.8, -0.0225, 0
)
labels_s28b <- tibble::tribble(
  ~series, ~year, ~growth, ~hjust,
  "Non-metallic minerals", 1994, 0.0455, 0.5,
  "Metal ores", 2013, 0.0585, 0.5,
  "Fossil fuels", 2009.2, 0.0245, 0.5,
  "Biomass", 1995, 0.0045, 0.5
)

p_s28a <- ggplot(growth_region, aes(x = year, y = growth, colour = series)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  geom_line(data = growth_region |> filter(series != "World"), linewidth = 0.45) +
  geom_line(data = growth_region |> filter(series == "World"), linewidth = 0.9) +
  geom_text(
    data = labels_s28a,
    aes(label = series, hjust = hjust, fontface = if_else(series == "World", "bold", "plain")),
    size = pb_annot_size("largeFont", 8), show.legend = FALSE
  ) +
  annotate("text", x = -Inf, y = Inf, label = "a", hjust = -0.6, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
  scale_colour_manual(values = c(PALETTE_REGIONS, "World" = "black"), guide = "none") +
  scale_x_continuous(breaks = seq(1980, 2020, 10)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = x_lim_s28, ylim = y_lim_s28, expand = FALSE, clip = "off") +
  labs(title = "By region", x = NULL, y = "Material consumption growth (%)") +
  theme_pb_large()

p_s28b <- ggplot(growth_mat, aes(x = year, y = growth, colour = series)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  geom_line(linewidth = 0.6) +
  geom_text(
    data = labels_s28b,
    aes(label = series, hjust = hjust),
    size = pb_annot_size("largeFont", 8), show.legend = FALSE
  ) +
  annotate("text", x = -Inf, y = Inf, label = "b", hjust = -0.6, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
  scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_x_continuous(breaks = seq(1980, 2020, 10)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = x_lim_s28, ylim = y_lim_s28, expand = FALSE, clip = "off") +
  labs(title = "By material group (world)", x = NULL, y = "Material consumption growth (%)") +
  theme_pb_large()

fig_s28 <- patchwork::wrap_plots(p_s28a, p_s28b, ncol = 1) # two rows: a (regions) above b (material groups)

dir.create("Figures/Supporting-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S01_DMC_Growth_MA10.png", fig_s28, units = "cm", dpi = 600, width = 8.7 * 2, height = 8.7 * 1.8)
ggsave("Figures/SVG/Supporting-Figures/S01_DMC_Growth_MA10.svg", fig_s28, units = "cm", width = 8.7 * 2, height = 8.7 * 1.8)
clean_svg("Figures/SVG/Supporting-Figures/S01_DMC_Growth_MA10.svg")
write_csv(growth_region, "Figures/Supporting-Figures/RawData/S01a_DMC_Growth_Region.csv")
write_csv(growth_mat, "Figures/Supporting-Figures/RawData/S01b_DMC_Growth_Material.csv")
cat("  Saved: Figures/Supporting-Figures/S01_DMC_Growth_MA10.png\n")


# S22 (ExtFig02 panel b): S01 panel b extended to FORECAST_END with MC projections ----
# World and the four material groups: the same trailing growth, per run, on the
# historical series continued with the run; dashed median line and BAND_LO-BAND_HI
# band across runs, plus one bar per series at FORECAST_END with the same interval.

# History: world DMC by material group and in total
hist_s22 <- growth_mat |>
  bind_rows(growth_region |> filter(series == "World")) |>
  dplyr::select(series, year, DMC_Mt, growth)
dmc_2024_s22 <- hist_s22 |> filter(year == 2024L) |> dplyr::select(series, DMC_2024 = DMC_Mt)

# Runs: world primary consumption by material group and in total, FORECAST years;
# 2024 = base year of the model, the same in every run (mc_state_2024.csv)
proj_s22 <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year > 2024L, year <= FORECAST_END) |>
  dplyr::select(run_id, material_group, year, primary_consumption_Mt) |>
  dplyr::collect() |>
  mutate(
    series = case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% METAL_GROUPS_ALL ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    )
  ) |>
  filter(!is.na(series)) |>
  group_by(run_id, series, year) |>
  summarise(primary_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
proj_s22 <- bind_rows(
  proj_s22,
  proj_s22 |> group_by(run_id, year) |> summarise(primary_Mt = sum(primary_Mt), .groups = "drop") |> mutate(series = "World")
)

base_s22 <- read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |>
  mutate(
    series = case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% METAL_GROUPS_ALL ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    )
  ) |>
  filter(!is.na(series)) |>
  group_by(series) |>
  summarise(primary_2024 = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
base_s22 <- bind_rows(base_s22, base_s22 |> summarise(primary_2024 = sum(primary_2024)) |> mutate(series = "World"))

# Runs rescaled to the UNEP 2024 level: DMC_t = DMC_2024 (UNEP) x primary_t / primary_2024,
# so growth after 2024 is the growth of the run from its own base year
proj_s22 <- proj_s22 |>
  left_join(base_s22, by = "series") |>
  left_join(dmc_2024_s22, by = "series") |>
  mutate(DMC_Mt = DMC_2024 * primary_Mt / primary_2024)

# Trailing growth per run: DMC of MA_YEARS before from the run itself, or from
# history when that year is 2024 or earlier
growth_proj_s22 <- proj_s22 |>
  mutate(year_lag = year - MA_YEARS) |>
  left_join(proj_s22 |> dplyr::select(run_id, series, year_lag = year, DMC_lag_run = DMC_Mt), by = c("run_id", "series", "year_lag")) |>
  left_join(hist_s22 |> dplyr::select(series, year_lag = year, DMC_lag_hist = DMC_Mt), by = c("series", "year_lag")) |>
  mutate(growth = (DMC_Mt / dplyr::coalesce(DMC_lag_run, DMC_lag_hist))^(1 / MA_YEARS) - 1)
stopifnot(!anyNA(growth_proj_s22$growth))

# Median and BAND_LO-BAND_HI band across runs; 2024 (history) added so lines and bands start there
band_s22 <- growth_proj_s22 |>
  group_by(series, year) |>
  summarise(med = stats::median(growth), lo = stats::quantile(growth, BAND_LO), hi = stats::quantile(growth, BAND_HI), .groups = "drop") |>
  bind_rows(hist_s22 |> filter(year == 2024L) |> transmute(series, year, med = growth, lo = growth, hi = growth)) |>
  arrange(series, year)

y_rng_s22 <- range(c(hist_s22$growth, band_s22$lo, band_s22$hi, 0))
y_lim_s22 <- y_rng_s22 + c(-0.05, 0.05) * diff(y_rng_s22)

# Bars right of FORECAST_END (as in Figure 2): the band of each series in the last
# year, one slot per series, ordered by the median
range_s22 <- band_s22 |>
  filter(year == FORECAST_END) |>
  arrange(desc(med)) |>
  mutate(pos_x = row_number() - 1)

# Band / median key (as in Figure 2), lower-left corner: positions as shares of the y range
key_y_s22 <- y_lim_s22[1] + c(0.08, 0.19, 0.30) * diff(y_lim_s22) # low edge, median, high edge

# Direct labels, hand-set next to each line (year, growth)
labels_s22 <- tibble::tribble(
  ~series, ~year, ~growth, ~hjust,
  "Non-metallic minerals", 1994, 0.0455, 0.5,
  "Metal ores", 2016.5, 0.048, 0,
  "Fossil fuels", 2009.2, 0.0245, 0.5,
  "Biomass", 1995, 0.0045, 0.5,
  "World", 1981, 0.036, 0
)

p_s22 <- ggplot(hist_s22, aes(x = year, colour = series)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  geom_ribbon(data = band_s22, aes(ymin = lo, ymax = hi, fill = series), colour = NA, alpha = 0.2) +
  geom_line(data = hist_s22 |> filter(series != "World"), aes(y = growth), linewidth = 0.6) +
  geom_line(data = hist_s22 |> filter(series == "World"), aes(y = growth), linewidth = 0.9) +
  geom_line(data = band_s22 |> filter(series != "World"), aes(y = med), linewidth = 0.6, linetype = "dashed") +
  geom_line(data = band_s22 |> filter(series == "World"), aes(y = med), linewidth = 0.9, linetype = "dashed") +
  geom_rect(
    data = range_s22,
    aes(xmin = FORECAST_END + pos_x + 1, xmax = FORECAST_END + pos_x + 1 + 0.45, ymin = lo, ymax = hi, fill = series),
    colour = NA, inherit.aes = FALSE
  ) +
  geom_text(
    data = labels_s22,
    aes(y = growth, label = series, hjust = hjust, fontface = if_else(series == "World", "bold", "plain")),
    size = pb_annot_size("largeFont", 8), show.legend = FALSE
  ) +
  # Figure 2 style key: band with the dashed median line through it, labels at its edges
  annotate("rect", xmin = 1982, xmax = 1987, ymin = key_y_s22[1], ymax = key_y_s22[3], fill = "grey50", alpha = 0.3, colour = NA) +
  annotate("segment", x = 1981.5, xend = 1987.5, y = key_y_s22[2], yend = key_y_s22[2], colour = "grey35", linewidth = 0.6, linetype = "dashed") +
  annotate("text", x = 1988, y = key_y_s22[3], label = paste0(round(BAND_HI * 100), "%ile"), hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30") +
  annotate("text", x = 1988, y = key_y_s22[2], label = "median", hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30") +
  annotate("text", x = 1988, y = key_y_s22[1], label = paste0(round(BAND_LO * 100), "%ile"), hjust = 0, vjust = 0.5, size = pb_annot_size("largeFont", 8), colour = "grey30") +
  annotate("text", x = -Inf, y = Inf, label = "b", hjust = -0.6, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
  scale_colour_manual(values = c(PALETTE_MATERIAL_GROUPS, "World" = "black"), guide = "none") +
  scale_fill_manual(values = c(PALETTE_MATERIAL_GROUPS, "World" = "black"), guide = "none") +
  scale_x_continuous(breaks = seq(1980, FORECAST_END, 10)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(1970L + MA_YEARS, FORECAST_END), ylim = y_lim_s22, expand = FALSE, clip = "off") +
  labs(x = NULL, y = "Material consumption growth (%)") +
  theme_pb_large() +
  theme(plot.margin = margin(t = 5.5, r = 36, b = 5.5, l = 5.5)) # right margin: room for the bars at FORECAST_END


# Extended Data Figure 2: region panels (a) above the growth panel (b) ---------------

patchwork::wrap_plots(patchwork::wrap_elements(full = fig_s27b), p_s22, ncol = 1, heights = c(11.8, 7.7))

dir.create("Figures/Ext-Data-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Ext-Data-Figures/ExtFig02_RegionalTimeseries_Projection.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17.4, height = 19.5)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig02_RegionalTimeseries_Projection.svg", ggplot2::last_plot(), units = "cm", width = 17.4, height = 19.5)
clean_svg("Figures/SVG/Ext-Data-Figures/ExtFig02_RegionalTimeseries_Projection.svg")
write_csv(region_mat, "Figures/Ext-Data-Figures/RawData/ExtFig02a_RegionalTimeseries_History.csv")
write_csv(proj_region_mat, "Figures/Ext-Data-Figures/RawData/ExtFig02a_RegionalTimeseries_Projection.csv")
write_csv(
  bind_rows(
    hist_s22 |> transmute(series, year, period = "history", growth, lo = NA_real_, hi = NA_real_),
    band_s22 |> filter(year > 2024L) |> transmute(series, year, period = "projection", growth = med, lo, hi)
  ),
  "Figures/Ext-Data-Figures/RawData/ExtFig02b_DMC_Growth_Projection.csv"
)
cat("  Saved: Figures/Ext-Data-Figures/ExtFig02_RegionalTimeseries_Projection.png\n")

# EoF
