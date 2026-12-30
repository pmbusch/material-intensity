## =============================================================================
## ExtFig10 - SamplingBounds.R  -> Extended Data Figure 10
## Summary of every Monte Carlo sampled variable's bounds, in the format of
## summary_ratio_2060_2025.png: horizontal min-max bars, regions as coloured
## lines, open circle = current (2024) value.
##
## Values are ABSOLUTE endpoints (2024 value x ratio bounds), not ratios.
## Layout: 18 x 20 cm, five rows, panel letters a-m. In rows 1, 3 and 4 the
## regions are rows (same order everywhere), each variable is a column with its own x axis
## and the region names are written once at the left, in the region colour. A key of the
## bar and the circle sits below panel h.
##   Row 1: a population, b GDP per capita (range across SSPs in FORECAST_END),
##          c biomass consumption per capita (kg per person; bounds pooled over SSPs)
##   Row 2: d fossil fuel flow intensities (kg/$): per SSP cluster x region (SSP_SAMPLED; SSP4 excluded)
##   Row 3: e metal ore stock intensities (4 end uses), f non-metallic mineral stock intensities (2 end uses)
##   Row 4: g recycling / downcycling endpoint rates (one bar per region, starting at its 2024 rate;
##          black tick = central endpoint), h recycling convergence year (central value marked), key
##   Row 5: i non-metallic secondary room shares (in the order of the calculation: recovered waste
##          that becomes aggregate, then the room of each end use), j ore grade Fe,
##          k ore grade non-Fe, l mean lifetime, m Weibull shape
##
## Input:  Parameters/Simulation/flow_ratio_bounds.csv, stock_ratio_bounds.csv (01-Sampling.R),
##         Parameters/Simulation/intensity_2024.csv (2024 intensities), RECYCLING_FILE, MC_Assumptions.xlsx,
##         Parameters/IIASA-Trajectories/ssp_drivers.csv,
##         Parameters/Worldbank-GDP/gdp_region.csv and Parameters/UN-Population/population_region_historical.csv
##         (2024 GDP per capita in constant 2021 $; the SSP GDP per capita enters as an index)
## Output: Figures/Ext-Data-Figures/ExtFig10_SamplingBounds.png (+ SVG mirror), 18 x 20 cm;
##         Figures/Ext-Data-Figures/RawData/ExtFig10_SamplingBounds.csv (data behind the figure)
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")
library(patchwork)

FIG_DIR <- "Figures/Simulation/SamplingBounds"
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)

# Regions sorted by decreasing 2024 GDP per capita (top to bottom in every panel)
ssp_drivers <- readr::read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)
REGION_ORDER <- ssp_drivers |>
  dplyr::filter(variable == "GDP|PPP [per capita]", year == 2024L, region %in% names(PALETTE_REGIONS)) |>
  dplyr::group_by(region) |>
  dplyr::summarise(gdppc_2024 = mean(value), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(gdppc_2024)) |>
  dplyr::pull(region)
SSP_LEVELS <- SSP_SAMPLED # SSP4 excluded unless re-added in 00-CommonParameters.R
PALETTE_FIG <- c(PALETTE_REGIONS, "All regions" = "#000000")

pb_set_geom_defaults("wide")


# Step 1: 2024 intensities (value_2024) per region x material -----------------

cat("STEP 1: Load 2024 values and bounds\n")

intensity_2024 <- readr::read_csv("Parameters/Simulation/intensity_2024.csv", show_col_types = FALSE)
# Biomass is sampled per capita: 2024 value in kg per person (int_2024_pc)
int_biomass <- intensity_2024 |>
  dplyr::filter(material_group == "biomass", mat_key != "other_biomass") |>
  dplyr::select(region, mat_key, int_2024 = int_2024_pc)
int_fossil <- intensity_2024 |>
  dplyr::filter(material_group == "fossil_fuels", mat_key != "other_fossil") |>
  dplyr::select(region, mat_key, int_2024)
int_stock <- intensity_2024 |>
  dplyr::filter(material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  dplyr::select(region, material_group, mat_key, int_2024)

flow_ratio_bounds <- readr::read_csv("Parameters/Simulation/flow_ratio_bounds.csv", show_col_types = FALSE)
stock_ratio_bounds <- readr::read_csv("Parameters/Simulation/stock_ratio_bounds.csv", show_col_types = FALSE)


# Step 2: Shared axis and theme conventions ------------------------------------

# x axis: starts at 0 and ends at the next round value above the data (zero expansion),
# few breaks (narrow columns), tick at every half step, number on every 2nd tick
LAB_EVERY2_NUM <- \(b) ifelse(round(b / min(diff(b), na.rm = TRUE)) %% 2 == 0, scales::label_comma(drop0trailing = TRUE)(b), "")
LAB_EVERY2_PCT <- \(b) ifelse(round(b / min(diff(b), na.rm = TRUE)) %% 2 == 0, scales::label_percent(drop0trailing = TRUE)(b), "")

X_NUM <- scale_x_continuous(
  limits = \(l) range(scales::breaks_extended(n = 3, Q = c(1, 5, 2), only.loose = TRUE)(c(0, l[2]))),
  breaks = \(l) seq(l[1], l[2], by = diff(scales::breaks_extended(n = 3, Q = c(1, 5, 2), only.loose = TRUE)(l))[1] / 2),
  labels = LAB_EVERY2_NUM,
  expand = expansion(0)
)
X_PCT <- scale_x_continuous(
  limits = \(l) range(scales::breaks_extended(n = 3, Q = c(1, 5, 2), only.loose = TRUE)(c(0, l[2]))),
  breaks = \(l) seq(l[1], l[2], by = diff(scales::breaks_extended(n = 3, Q = c(1, 5, 2), only.loose = TRUE)(l))[1] / 2),
  labels = LAB_EVERY2_PCT,
  expand = expansion(0)
)

# All text 7 pt, panel titles 8 pt bold; wide column gaps so the end numbers of
# neighbouring x axes do not touch
THEME_ROW <- theme_pb_wide() +
  theme(
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(2, "pt"),
    axis.title = element_text(size = 7),
    axis.title.x = element_text(margin = margin(t = 2)),
    strip.text = element_text(size = 7, vjust = 0, lineheight = 0.9, margin = margin(t = 1, b = 2)),
    strip.clip = "off",
    panel.spacing.x = unit(0.6, "cm"),
    plot.title = element_text(size = 8, hjust = 0, lineheight = 0.95, margin = margin(b = 2)),
    plot.margin = margin(t = 5, r = 8.5, b = 3, l = 8.5, unit = "pt"),
    legend.position = "none"
  )

# Region names, written once at the left of every block with one row per region
# (same order as the rows); the text colour is the region colour of all panels
p_region <- ggplot(tibble::tibble(region = factor(REGION_ORDER, levels = rev(REGION_ORDER)))) +
  geom_text(aes(x = 1, y = region, label = region, colour = region), hjust = 1, fontface = "bold", size = pb_annot_size("wide", 7)) +
  scale_colour_manual(values = PALETTE_FIG, guide = "none") +
  scale_x_continuous(limits = c(0, 1), expand = expansion(0)) +
  scale_y_discrete(drop = TRUE) +
  coord_cartesian(clip = "off") +
  theme_void()


# Step 3: Flow intensities -- SSP clusters x regions ---------------------------

FLOW_LABELS <- c(
  "coal" = "Coal",
  "oil" = "Petroleum",
  "gas" = "Natural gas",
  "crops" = "Crops (and crop residues)",
  "grazed_biomass" = "Grazed biomass and fodder crops",
  "wood" = "Wood"
)

REGION_STEP <- 0.1 # cluster height = 7 * 0.1 = 0.7 -> 0.3 gap between SSPs

flow_data <- flow_ratio_bounds |>
  dplyr::inner_join(int_fossil, by = c("region", "mat_key")) |>
  dplyr::mutate(
    lo = int_2024 * ratio_min,
    hi = int_2024 * ratio_max,
    var_label = factor(FLOW_LABELS[mat_key], levels = FLOW_LABELS),
    unit = "kg/$",
    s = match(ssp, SSP_LEVELS),
    r = match(region, REGION_ORDER),
    y = s + (r - (length(REGION_ORDER) + 1) / 2) * REGION_STEP
  )

p_fossil <- ggplot(flow_data |> dplyr::filter(mat_key %in% c("coal", "oil", "gas"))) +
  geom_segment(aes(x = lo, xend = hi, y = y, yend = y, colour = region), linewidth = 0.5) +
  geom_point(aes(x = int_2024, y = y, colour = region), shape = 21, fill = "white", stroke = 0.4, size = 0.8) +
  scale_colour_manual(values = PALETTE_FIG, guide = "none") +
  X_NUM +
  scale_y_reverse(breaks = seq_along(SSP_LEVELS), labels = SSP_LEVELS) +
  facet_wrap(~var_label, ncol = 3, scales = "free_x", labeller = label_wrap_gen(width = 30)) +
  coord_cartesian(clip = "off") +
  labs(x = "kg/$ of GDP", y = NULL, title = "d  Fossil fuel flow intensity in the target year") +
  THEME_ROW +
  theme(plot.title.position = "plot")


# Step 4: Region-level variables -- one bar per region -------------------------

STOCK_LABELS <- c(
  "buildings" = "Buildings",
  "civil" = "Civil infrastructure",
  "machinery" = "Machinery",
  "sl_products" = "Short-lived products"
)
STOCK_KEYS <- c(
  paste0("metal_ores.", names(STOCK_LABELS)),
  "nonmetallic_minerals.buildings",
  "nonmetallic_minerals.civil"
)

stock_data <- stock_ratio_bounds |>
  dplyr::mutate(key = paste(material_group, mat_key, sep = ".")) |>
  dplyr::filter(key %in% STOCK_KEYS) |>
  dplyr::inner_join(int_stock |> dplyr::select(region, material_group, mat_key, int_2024), by = c("region", "material_group", "mat_key")) |>
  dplyr::transmute(
    material_group,
    var_label = factor(STOCK_LABELS[mat_key], levels = STOCK_LABELS),
    region = factor(region, levels = rev(REGION_ORDER)),
    lo = int_2024 * ratio_min,
    hi = int_2024 * ratio_max,
    now = int_2024
  )

p_metal <- ggplot(stock_data |> dplyr::filter(material_group == "metal_ores")) +
  geom_segment(aes(x = lo, xend = hi, y = region, yend = region, colour = region), linewidth = 0.8) +
  geom_point(aes(x = now, y = region, colour = region), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  scale_colour_manual(values = PALETTE_FIG, guide = "none") +
  X_NUM +
  scale_y_discrete(drop = TRUE) +
  facet_wrap(~var_label, nrow = 1, scales = "free_x") +
  coord_cartesian(clip = "off") +
  labs(x = "kg of stock per $ of GDP", y = NULL, title = "e  Metal ore stock intensity in the target year") +
  THEME_ROW +
  theme(axis.text.y = element_blank())

p_mineral <- p_metal +
  (stock_data |> dplyr::filter(material_group == "nonmetallic_minerals")) +
  labs(title = "f  Non-metallic mineral stock\n    intensity in the target year")

# SSP drivers: range across the sampled SSPs in FORECAST_END; point = 2024 value.
# GDP per capita = World Bank 2024 level (constant 2021 $) x SSP index, as the model
# builds it: the SSP dollar level is in 2017 $ and is used only as a growth index
gdppc_2024_region <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L) |>
  dplyr::inner_join(
    readr::read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |> dplyr::filter(year == 2024L),
    by = c("Region", "year")
  ) |>
  dplyr::transmute(region = Region, gdppc_2024 = GDP_PPP2021USD / population)

driver_data <- ssp_drivers |>
  dplyr::filter(variable %in% c("Population", "GDP|PPP [per capita]"), year %in% c(2024L, FORECAST_END), scenario %in% SSP_SAMPLED) |>
  dplyr::left_join(gdppc_2024_region, by = "region") |>
  dplyr::mutate(value = dplyr::if_else(variable == "Population", value, gdppc_2024 * index / 1e3)) |>
  dplyr::group_by(variable, region) |>
  dplyr::summarise(
    lo = min(value[year == FORECAST_END]),
    hi = max(value[year == FORECAST_END]),
    now = mean(value[year == 2024L]),
    .groups = "drop"
  ) |>
  dplyr::mutate(region = factor(region, levels = rev(REGION_ORDER)))

# Column header (strip) of both panels: year and what the bar is
p_pop <- ggplot(driver_data |> dplyr::filter(variable == "Population") |> dplyr::mutate(header = paste0(FORECAST_END, ", range\nacross SSPs"))) +
  geom_segment(aes(x = lo, xend = hi, y = region, yend = region, colour = region), linewidth = 0.8) +
  geom_point(aes(x = now, y = region, colour = region), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  scale_colour_manual(values = PALETTE_FIG, guide = "none") +
  X_NUM +
  scale_y_discrete(drop = TRUE) +
  facet_wrap(~header) +
  coord_cartesian(clip = "off") +
  labs(x = "Million people", y = NULL, title = "a  Population") +
  THEME_ROW +
  theme(axis.text.y = element_blank())

p_gdp <- p_pop +
  (driver_data |> dplyr::filter(variable == "GDP|PPP [per capita]") |> dplyr::mutate(header = paste0(FORECAST_END, ", range\nacross SSPs"))) +
  labs(x = "Thousand $ per person", title = "b  GDP per capita")

# Biomass: sampled per person, bounds pooled over SSPs (ssp = NA) -> one bar per region,
# shown as sampled: target-year kg per person = 2024 kg per person x per-person ratio
bio_data <- flow_ratio_bounds |>
  dplyr::filter(material_group == "biomass") |>
  dplyr::inner_join(int_biomass, by = c("region", "mat_key")) |>
  dplyr::mutate(
    lo = int_2024 * ratio_min,
    hi = int_2024 * ratio_max,
    now = int_2024,
    var_label = factor(FLOW_LABELS[mat_key], levels = FLOW_LABELS),
    region = factor(region, levels = rev(REGION_ORDER))
  )
stopifnot(nrow(bio_data) == 3 * length(REGION_ORDER), !anyNA(bio_data$lo), !anyNA(bio_data$hi))

p_bio <- p_metal +
  bio_data +
  facet_wrap(~var_label, nrow = 1, scales = "free_x", labeller = label_wrap_gen(width = 20)) +
  labs(x = "kg per person", title = "c  Biomass consumption per capita in the target year")


# Step 5: Recovery rates -- one column per rate, one row per region -------------

# Endpoint bounds are region-specific, never below the region's 2024 rate (as
# 03-RunSimulations.R): one bar per region from its 2024 rate (open circle) to
# max(workbook max, 2024 rate); black tick = central endpoint,
# max(workbook central, 2024 rate). The workbook min is not used.
recycling_raw <- readxl::read_excel(RECYCLING_FILE, sheet = "Recycling_EOL") |>
  dplyr::filter(!stringr::str_detect(Region, "—"))
downcycling_raw <- readxl::read_excel(RECYCLING_FILE, sheet = "Downcycling") |>
  dplyr::filter(!stringr::str_detect(Region, "—"))

RATE_VARS <- tibble::tribble(
  ~var_label, ~hi, ~central,
  "Recycling rate, Fe", RECYCLING_RATE_FE_MAX, RECYCLING_RATE_FE_CENTRAL,
  "Recycling rate, Cu", RECYCLING_RATE_CU_MAX, RECYCLING_RATE_CU_CENTRAL,
  "Recycling rate, Al", RECYCLING_RATE_AL_MAX, RECYCLING_RATE_AL_CENTRAL,
  "Recycling rate, other non-Fe", RECYCLING_RATE_OTHERNONFE_MAX, RECYCLING_RATE_OTHERNONFE_CENTRAL,
  "Downcycling rate, construction minerals", DOWNCYCLING_MAX, DOWNCYCLING_CENTRAL
)

rate_now <- dplyr::bind_rows(
  recycling_raw |> dplyr::transmute(var_label = "Recycling rate, Fe", region = Region, now = Recycling_rate_Fe),
  recycling_raw |> dplyr::transmute(var_label = "Recycling rate, Cu", region = Region, now = `Copper EOL-RR`),
  recycling_raw |> dplyr::transmute(var_label = "Recycling rate, Al", region = Region, now = `Aluminum EOL-RR`),
  recycling_raw |> dplyr::transmute(var_label = "Recycling rate, other non-Fe", region = Region, now = `OtherNonFE EOL-RR`),
  downcycling_raw |> dplyr::transmute(var_label = "Downcycling rate, construction minerals", region = Region, now = `Downcycling rate`)
)

# One cluster of regional bars per rate (same layout as the flow panels)
rate_data <- rate_now |>
  dplyr::filter(region %in% REGION_ORDER) |>
  dplyr::inner_join(RATE_VARS, by = "var_label") |>
  dplyr::mutate(
    lo = now,
    central = pmax(central, now),
    hi = pmax(hi, now),
    v = match(var_label, RATE_VARS$var_label),
    r = match(region, REGION_ORDER),
    y = v + (r - (length(REGION_ORDER) + 1) / 2) * REGION_STEP
  )

# Regions as rows (as the stock panels), one column per rate, same 0-100% axis in all columns
p_recyc <- ggplot(rate_data |> dplyr::mutate(region = factor(region, levels = rev(REGION_ORDER)), var_label = factor(var_label, levels = RATE_VARS$var_label))) +
  geom_segment(aes(x = lo, xend = hi, y = region, yend = region, colour = region), linewidth = 0.8) +
  geom_segment(aes(x = central, xend = central, y = as.integer(region) - 0.32, yend = as.integer(region) + 0.32), colour = "black", linewidth = 0.3) +
  geom_point(aes(x = now, y = region, colour = region), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  scale_colour_manual(values = PALETTE_FIG, guide = "none") +
  X_PCT +
  scale_y_discrete(drop = TRUE) +
  facet_wrap(
    ~var_label,
    nrow = 1,
    labeller = as_labeller(c(
      "Recycling rate, Fe" = "Recycling\nrate, Fe",
      "Recycling rate, Cu" = "Recycling\nrate, Cu",
      "Recycling rate, Al" = "Recycling\nrate, Al",
      "Recycling rate, other non-Fe" = "Recycling rate,\nother non-Fe",
      "Downcycling rate, construction minerals" = "Downcycling\nrate, minerals"
    ))
  ) +
  coord_cartesian(clip = "off") +
  labs(x = "% of end-of-life flow", y = NULL, title = "g  Recycling and downcycling rates") +
  THEME_ROW +
  theme(axis.text.y = element_blank(), panel.spacing.x = unit(0.65, "cm"))


# Step 6: Global scalars -------------------------------------------------------

# Global scalars (MC_PARAMS, 00-Parameters.R): bar = min-max, open circle = central value
scalar_data <- tibble::tribble(
  ~panel, ~item, ~lo, ~hi, ~now,
  "Target years", "Recycling convergence year", RECYC_CONVERGENCE_YR_MIN, RECYC_CONVERGENCE_YR_MAX, RECYC_CONVERGENCE_YR_CENTRAL,
  "Ore grade", "Fe", GRADE_ORE_FE_MIN, GRADE_ORE_FE_MAX, GRADE_ORE_FE_CENTRAL,
  "Ore grade", "Cu", GRADE_ORE_CU_MIN, GRADE_ORE_CU_MAX, GRADE_ORE_CU_CENTRAL,
  "Ore grade", "Al", GRADE_ORE_AL_MIN, GRADE_ORE_AL_MAX, GRADE_ORE_AL_CENTRAL,
  "Ore grade", "Other non-Fe", GRADE_ORE_OTHERNONFE_MIN, GRADE_ORE_OTHERNONFE_MAX, GRADE_ORE_OTHERNONFE_CENTRAL,
  # Secondary room, in the order of the calculation (03-RunSimulations.R): the pool of recycled
  # aggregate (downcycling rate x recovered waste to aggregate), then the room of buildings and
  # civil engineering (concrete share x coarse aggregate in concrete x max secondary) and of roads
  # (granular share x max secondary)
  "Secondary room", "Recovered waste to aggregate", SHARE_RECOVERED_TO_AGG_MIN, SHARE_RECOVERED_TO_AGG_MAX, SHARE_RECOVERED_TO_AGG_CENTRAL,
  "Secondary room", "Concrete share, buildings", SHARE_CONCRETE_BUILDINGS_MIN, SHARE_CONCRETE_BUILDINGS_MAX, SHARE_CONCRETE_BUILDINGS_CENTRAL,
  "Secondary room", "Concrete share, civil engineering", SHARE_CONCRETE_CIVIL_MIN, SHARE_CONCRETE_CIVIL_MAX, SHARE_CONCRETE_CIVIL_CENTRAL,
  "Secondary room", "Coarse aggregate share of concrete", SHARE_AGG_CONCRETE_MIN, SHARE_AGG_CONCRETE_MAX, SHARE_AGG_CONCRETE_CENTRAL,
  "Secondary room", "Max secondary share, buildings and civil", MAX_SECONDARY_BUILD_CIVIL_MIN, MAX_SECONDARY_BUILD_CIVIL_MAX, MAX_SECONDARY_BUILD_CIVIL_CENTRAL,
  "Secondary room", "Granular share, roads", SHARE_GRANULAR_ROAD_MIN, SHARE_GRANULAR_ROAD_MAX, SHARE_GRANULAR_ROAD_CENTRAL,
  "Secondary room", "Max secondary share, roads", MAX_SECONDARY_ROADS_MIN, MAX_SECONDARY_ROADS_MAX, MAX_SECONDARY_ROADS_CENTRAL
) |>
  dplyr::mutate(item = factor(item, levels = rev(unique(item))))

p_second <- ggplot(scalar_data |> dplyr::filter(panel == "Secondary room", !is.na(item)) |> droplevels()) +
  geom_segment(aes(x = lo, xend = hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  X_PCT +
  # one-line labels (two-line labels overlapped the neighbouring rows)
  scale_y_discrete(labels = c(
    "Max secondary share, buildings and civil" = "Max secondary, buildings & civil",
    "Max secondary share, roads" = "Max secondary, roads",
    "Concrete share, civil engineering" = "Concrete share, civil eng.",
    "Coarse aggregate share of concrete" = "Coarse aggregate in concrete"
  )) +
  coord_cartesian(clip = "off") +
  labs(x = "Share of demand or material (%)", y = NULL, title = "i  Secondary room, non-metallic minerals") +
  THEME_ROW +
  theme(plot.title.position = "plot")

# Years: axis cannot start at 0; round the range out to the nearest decade, label every 10 years
p_target <- ggplot(scalar_data |> dplyr::filter(panel == "Target years") |> droplevels()) +
  geom_segment(aes(x = lo, xend = hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  scale_x_continuous(
    limits = c(floor(RECYC_CONVERGENCE_YR_MIN / 10) * 10, ceiling(RECYC_CONVERGENCE_YR_MAX / 10) * 10),
    breaks = scales::breaks_width(5),
    labels = \(b) ifelse(b %% 10 == 0, b, ""),
    expand = expansion(0)
  ) +
  coord_cartesian(clip = "off") +
  # Panel title as a strip, so it sits right above the bar (level of the strips of panel g)
  facet_wrap(vars("h  Recycling\n    convergence year")) +
  labs(x = "Year", y = NULL) +
  THEME_ROW +
  theme(axis.text.y = element_blank(), strip.text = element_text(size = 8, hjust = 0, lineheight = 0.95, margin = margin(t = 1, b = 2)))

# Key of the bar and the circle (below panel h)
key_data <- tibble::tribble(
  ~y, ~colour, ~label,
  3.6, "grey45", "Sampled range (min–max)",
  2.3, "grey45", "2024 value",
  0.35, "black", "Black: one range for all\nregions, central value"
)
p_key <- ggplot(key_data) +
  geom_segment(data = key_data |> dplyr::filter(y != 2.3), aes(x = 0.02, xend = 0.16, y = y, yend = y, colour = colour), linewidth = 0.8) +
  geom_point(data = key_data |> dplyr::filter(y != 3.6), aes(x = 0.09, y = y, colour = colour), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  geom_text(aes(x = 0.21, y = y, label = label), hjust = 0, lineheight = 0.9, size = pb_annot_size("wide", 7)) +
  scale_colour_identity() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 4), expand = FALSE, clip = "off") +
  theme_void()

p_ore_fe <- ggplot(scalar_data |> dplyr::filter(panel == "Ore grade", item == "Fe")) +
  geom_segment(aes(x = lo, xend = hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  X_PCT +
  coord_cartesian(clip = "off") +
  labs(x = "% metal content", y = NULL, title = "j  Ore grade, Fe") +
  THEME_ROW +
  theme(axis.text.y = element_blank(), plot.title.position = "plot")

# Non-Fe grades span ~0.5% (Cu) to ~16% (Al): log axis from 0.3% to 30% (tick at
# every half decade, number on every 2nd tick), one row per metal
p_ore_nonfe <- ggplot(scalar_data |> dplyr::filter(panel == "Ore grade", item != "Fe") |> droplevels()) +
  geom_segment(aes(x = lo, xend = hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  scale_x_log10(
    limits = c(0.003, 0.3),
    breaks = c(0.003, 0.01, 0.03, 0.1, 0.3),
    labels = c("0.3%", "", "3%", "", "30%"),
    expand = expansion(0)
  ) +
  coord_cartesian(clip = "off") +
  labs(x = "% metal content (log scale)", y = NULL, title = "k  Ore grade, non-Fe") +
  THEME_ROW +
  theme(plot.title.position = "plot")

SUB_USE_LABELS <- c(
  "residential" = "Residential",
  "non_residential" = "Non-residential",
  "roads" = "Roads",
  "civil_engineering" = "Civil engineering",
  "machinery_group" = "Machinery",
  "vehicles_group" = "Vehicles",
  "durables" = "Durables",
  "packaging" = "Packaging"
)

life_data <- LIFETIME_SAMPLE_PARAMS |>
  dplyr::transmute(
    item = factor(SUB_USE_LABELS[sub_use], levels = rev(SUB_USE_LABELS)),
    lo = mean_life_min,
    hi = mean_life_max,
    now = mean_life,
    k_lo = k_min,
    k_hi = k_max,
    k_now = weibull_k
  )

p_life <- ggplot(life_data) +
  geom_segment(aes(x = lo, xend = hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  # Short-lived sub-uses: bars too short to read, print bounds to the right
  geom_text(
    data = life_data |> dplyr::filter(item %in% c("Machinery", "Vehicles", "Durables", "Packaging")),
    aes(x = hi, y = item, label = paste0(round(lo, 1), "–", round(hi, 1))),
    hjust = 0,
    nudge_x = 9,
    size = pb_annot_size("wide", 7)
  ) +
  X_NUM +
  coord_cartesian(clip = "off") +
  labs(x = "Years", y = NULL, title = "l  Mean lifetime") +
  THEME_ROW +
  theme(plot.title.position = "plot", axis.text.y = element_text(margin = margin(r = 4)))

p_shape <- ggplot(life_data) +
  geom_segment(aes(x = k_lo, xend = k_hi, y = item, yend = item), colour = "black", linewidth = 0.8) +
  geom_point(aes(x = k_now, y = item), shape = 21, fill = "white", stroke = 0.4, size = 1.0) +
  X_NUM +
  coord_cartesian(clip = "off") +
  labs(x = "Weibull shape k (–)", y = NULL, title = "m  Lifetime shape") +
  THEME_ROW +
  theme(axis.text.y = element_blank())


# Step 7: Assemble and save ----------------------------------------------------

cat("STEP 7: Assemble and save\n")

# Five rows. Rows 1, 3 and 4: one row per region, region names in a first column of
# fixed width (same width in the three rows), one column per variable
# (widths of the variable blocks = number of columns + gaps, so all columns of a row are equally wide)
row_drivers <- wrap_plots(p_region, p_pop, p_gdp, p_bio, nrow = 1, widths = unit(c(3.2, 1, 1, 3.52), c("cm", "null", "null", "null"))) +
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0)))
row_stock <- wrap_plots(p_region, p_metal, p_mineral, nrow = 1, widths = unit(c(3.2, 9.06, 4.28), c("cm", "null", "null"))) +
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0))) &
  theme(panel.spacing.x = unit(0.5, "cm"))
row_rates <- wrap_plots(p_region, p_recyc, (p_target / p_key) + plot_layout(heights = c(1, 3)), nrow = 1, widths = unit(c(3.2, 9.6, 3.3), c("cm", "null", "null"))) +
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0)))
row_scalars <- wrap_plots(p_second, (p_ore_fe / p_ore_nonfe) + plot_layout(heights = c(1, 3)), p_life, p_shape, nrow = 1, widths = c(2.1, 1.6, 2.35, 2.3)) +
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0)))

wrap_plots(
  wrap_elements(full = row_drivers),
  wrap_elements(full = p_fossil),
  wrap_elements(full = row_stock),
  wrap_elements(full = row_rates),
  wrap_elements(full = row_scalars),
  ncol = 1,
  heights = c(117, 109, 119.5, 118, 98.5)
) +
  plot_annotation(theme = theme(plot.margin = margin(t = 2, r = 8, b = 2, l = 2, unit = "pt")))

ggsave("Figures/Ext-Data-Figures/ExtFig10_SamplingBounds.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 18, height = 20)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig10_SamplingBounds.svg", ggplot2::last_plot(), units = "cm", width = 18, height = 20)
group_svg_layers("Figures/SVG/Ext-Data-Figures/ExtFig10_SamplingBounds.svg")

# Save figure data: every bar (lo-hi) and open circle (now) in one long table
dir.create("Figures/Ext-Data-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
write_csv(
  dplyr::bind_rows(
    driver_data |> dplyr::transmute(panel = "SSP drivers", variable, region = as.character(region), lo, hi, now),
    bio_data |> dplyr::transmute(panel = "Flow intensity (kg/person)", variable = as.character(var_label), region = as.character(region), lo, hi, now),
    flow_data |> dplyr::transmute(panel = paste0("Flow intensity (", unit, ")"), variable = as.character(var_label), region, ssp, lo, hi, now = int_2024),
    stock_data |> dplyr::transmute(panel = paste("Stock intensity (kg/$),", material_group), variable = as.character(var_label), region = as.character(region), lo, hi, now),
    rate_data |> dplyr::transmute(panel = "Recovery rates", variable = var_label, region, lo, hi, now, central),
    scalar_data |> dplyr::transmute(panel, variable = as.character(item), region = "All regions", lo, hi, central = now),
    life_data |> dplyr::transmute(panel = "Mean lifetime (years)", variable = as.character(item), region = "All regions", lo, hi, central = now),
    life_data |> dplyr::transmute(panel = "Weibull shape k", variable = as.character(item), region = "All regions", lo = k_lo, hi = k_hi, central = k_now)
  ),
  "Figures/Ext-Data-Figures/RawData/ExtFig10_SamplingBounds.csv"
)

cat("  Saved", "Figures/Ext-Data-Figures/ExtFig10_SamplingBounds.png", "\n")

# EoF
