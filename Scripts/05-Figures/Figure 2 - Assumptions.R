## =============================================================================
## Figure 2 - Assumptions.R  -> Figures/Fig2 - Assumptions.png
## Eight-panel Kaya figure: historical (1970-2024) + MC projected (2025-FORECAST_END).
##   (a) Global population
##   (b) World GDP per capita
##   (c) M/G Biomass sub-materials (kg/$); the per-person version (tons per person)
##       is saved on its own to Figures/Exploratory/Fig2c_Biomass_perCapita.png
##   (d) S/G Metal ores by end-use (gold ore is a flow, not a stock: only in panel g)
##   (e) M/G Fossil fuels sub-materials
##   (f) S/G Non-metallic minerals by end-use
##   (g) Total material consumption (Gt): history = UNEP DMC of the four material
##       groups (all their items, incl. gold ore, other fossil fuels, other biomass);
##       projection = the model's primary consumption, anchored to UNEP 2024
##   (h) Total in-use stock (Gt)
##
## Projection: MC median (dashed) + P25–P75 band + min–max band across the runs.
## Pop/GDP: each run blends the two SSPs bracketing its single
## continuous ssp_u draw (see 03-RunSimulations.R); no
## discrete ssp_label exists in results, so world pop/GDP per run are
## reconstructed region-by-region from that blend (SECTION C2).
## M/G, S/G: derived post-hoc as DMC or stock / world GDP per run.
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")
library(patchwork)

# ── Constants ----------------------------------------------------------------

# Figure size. Rows of unequal panel height (ROW_H_CM, used as relative heights):
# row 2 is the tallest, panel d has three labels stacked over its near-zero lines.
# The fixed label angles further down were set on a 26.1 cm tall figure with panels
# about 5 cm tall: ANGLE_ADJ flattens them by the change in panel height of each row
FIG_W_CM <- 17.4
FIG_H_CM <- 20
ROW_H_CM <- c(3.0, 4.8, 3.9, 3.4)
ANGLE_ADJ <- ROW_H_CM / 5

HIST_END <- 2024L
PROJ_END <- FORECAST_END # central projection horizon, Scripts/00-CommonParameters.R
CI_LO <- 0.25
CI_HI <- 0.75

BIOMASS_CATS <- c("Crops", "Crop Residues", "Grazed biomass and fodder crops", "Wood", "Other biomass")
BIOMASS_CATS_NAMED <- c("Crops", "Crop Residues", "Grazed biomass and fodder crops", "Wood")
FOSSIL_CATS <- c("Coal", "Natural Gas", "Petroleum", "Other fossil fuels")
FOSSIL_CATS_NAMED <- c("Coal", "Natural Gas", "Petroleum")
STOCK_ENDUSE_HIST <- c("buildings", "civil_infrastructure", "machinery", "short_lived")

POP_COLOR <- "#1F618D"
GDPCAP_COLOR <- "#117A65"
RIBBON_ALPHA_MINMAX <- 0.12
RIBBON_ALPHA_IQR <- 0.32
HIST_LW <- 0.65
PROJ_LW <- 0.65

LABEL_SZ <- 2.8
FONT_TITLE <- 11.5
FONT_AXIS_T <- 9.5
FONT_AXIS_L <- 9.0
FONT_BUMP <- theme(
  axis.text = element_text(size = FONT_AXIS_L),
  axis.title = element_text(size = FONT_AXIS_T),
  plot.title = element_text(size = FONT_TITLE)
)

LABEL_YEAR <- 1982L
STACK_LABEL_YEAR <- 2005L
HIST_LABEL_YEAR <- 2020L
POWER_LABEL_YEAR <- 1990L # panel d: label on the historical power-sector line
SIDE_BAR_W <- 1.35 # panels g/h: composition bar width (3x the 0.45 range bars of panels c-f)
HIST_LABEL_X <- HIST_END + 0.8 # panels g/h: x where the HIST_END share labels start, just right of the historical stack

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

F_LABEL_ENDUSES <- c("Roads", "Civil eng.", "Residential Bldg", "Non-residential Bldg")

# ── Shared plot layers -------------------------------------------------------

present_line_top <- list(
  geom_vline(xintercept = HIST_END, colour = "grey45", linewidth = 0.3, linetype = "dotted"),
  annotate(
    "text",
    x = HIST_END - 2,
    y = Inf,
    label = "Present (2024)",
    hjust = 1.05,
    vjust = 0.5,
    size = LABEL_SZ,
    colour = "grey45",
    angle = 90
  )
)
present_line_bot <- list(
  geom_vline(xintercept = HIST_END, colour = "grey45", linewidth = 0.3, linetype = "dotted"),
  annotate(
    "text",
    x = HIST_END - 2,
    y = -Inf,
    label = "Present (2024)",
    hjust = -0.05,
    vjust = 0.5,
    size = LABEL_SZ,
    colour = "grey45",
    angle = 90
  )
)
present_line_right <- list(
  geom_vline(xintercept = HIST_END, colour = "grey45", linewidth = 0.3, linetype = "dotted"),
  annotate(
    "text",
    x = HIST_END + 2,
    y = Inf,
    label = "Present (2024)",
    hjust = 1.05,
    vjust = 0.5,
    size = LABEL_SZ,
    colour = "grey45",
    angle = 90
  )
)
present_line <- list(geom_vline(xintercept = HIST_END, colour = "grey45", linewidth = 0.3, linetype = "dotted"))


x_sc <- scale_x_continuous(breaks = seq(1970, PROJ_END, 10), labels = function(x) {
  ifelse(x %in% seq(1970, 2050, 20), x, "")
})
y_sc <- scale_y_continuous(expand = expansion(mult = c(0, 0.05)))
co <- coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, NA), clip = "off", expand = FALSE)
X_RANGE_YR <- PROJ_END - 1970 # shared x-axis span, used to normalise label slope -> angle

panel_tag <- function(ltr, side = c("left", "right")) {
  side <- match.arg(side)
  annotate(
    "text",
    x = if (side == "left") -Inf else Inf,
    y = Inf,
    label = ltr,
    hjust = if (side == "left") -0.5 else 1.5,
    vjust = 1.5,
    fontface = "bold",
    size = 14 * 5 / 14 * 0.8,
    colour = "black"
  )
}

# Compute Min/P25/P50/P75/Max envelope; group_cols is a character vector of column names
env_quantiles <- function(df, val_col, group_cols) {
  df |>
    group_by(across(all_of(group_cols))) |>
    summarise(
      p_min = min(.data[[val_col]], na.rm = TRUE),
      p25 = quantile(.data[[val_col]], CI_LO, na.rm = TRUE),
      p50 = median(.data[[val_col]], na.rm = TRUE),
      p75 = quantile(.data[[val_col]], CI_HI, na.rm = TRUE),
      p_max = max(.data[[val_col]], na.rm = TRUE),
      .groups = "drop"
    )
}


# ── SECTION A: Load historical data -----------------------------------------

cat("A: Loading historical data\n")

pop_world_hist <- read_csv("Parameters/UN-Population/population_world_historical.csv", show_col_types = FALSE)
gdp_world_hist <- read_csv("Parameters/Worldbank-GDP/gdp_world.csv", show_col_types = FALSE)
pop_region_hist <- read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE)
gdp_region_hist <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE)
ssp_drivers <- read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)
dmc_hist <- read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE)
stock_hist_raw <- read_csv("Parameters/Intermediate/stock_trajectory_1970_2024.csv", show_col_types = FALSE)
stock_subenduse_hist <- read_csv("Parameters/Intermediate/stock_trajectory_subenduse.csv", show_col_types = FALSE)


# ── SECTION B: Load MC results -----------------------------------------------

cat("B: Loading MC results\n")

results <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::select(run_id, region, material_group, material_key, year, in_use_stock_Mt, primary_consumption_Mt) |>
  # gold ore stays as "metal_gold": a flow, counted in panel g only (no stock)
  mutate(
    material_group = ifelse(material_group %in% !!unname(METAL_KEYS), "metal_ores", material_group),
    # The four power-sector end uses (03-RunSimulations.R) shown as one "Power sector" end use
    material_key = ifelse(startsWith(material_key, "Power: "), "Power sector", material_key)
  ) |>
  collect()
cat("  Runs:", n_distinct(results$run_id), "| Years:", paste(range(results$year), collapse = "-"), "\n")

# One row per run with its continuous SSP blend (population & GDP/capita independent)
run_ssp <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  collect()


# ── SECTION C: 2024 regional GDP/population baselines ------------------------
# (region-level anchors for the continuous per-run SSP blend built in C2)

cat("C: Regional 2024 baselines\n")

gdp_2024_region <- gdp_region_hist |>
  filter(year == HIST_END) |>
  rename(region = Region, gdp_2024 = GDP_PPP2021USD) |>
  dplyr::select(region, gdp_2024)

pop_2024_region <- pop_region_hist |>
  filter(year == HIST_END) |>
  rename(region = Region, pop_2024 = population) |>
  dplyr::select(region, pop_2024)


# ── SECTION C2: Per-run world GDP & population from the continuous blend ----
# Each run blends two bracketing SSPs independently for population and for
# GDP-per-capita (see 03-RunSimulations.R STEP 3/4). World GDP total is not
# itself one of the two draws -- it is reconstructed region-by-region as
# GDP_2024 * pop_idx_blend(region,t) * gdppc_idx_blend(region,t), since
# GDP_total_index = Population_index * GDP_per_capita_index exactly (see
# Scripts/03-SSP Trajectories/01-preprocess_ssp_drivers.R, Step 5).

cat("C2: Per-run world GDP/population from continuous SSP blend\n")

pop_idx_region <- ssp_drivers |>
  filter(variable == "Population", year >= HIST_END, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, pop_idx = index)

gdppc_idx_region <- ssp_drivers |>
  filter(variable == "GDP|PPP [per capita]", year >= HIST_END, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, gdppc_idx = index)

pop_idx_blend <- run_ssp |>
  dplyr::select(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  left_join(pop_idx_region |> rename(ssp_lo = scenario), by = "ssp_lo", relationship = "many-to-many") |>
  left_join(
    pop_idx_region |> rename(ssp_hi = scenario, pop_idx_hi = pop_idx),
    by = c("ssp_hi", "region", "year")
  ) |>
  mutate(pop_idx_blend = ssp_share_lo * pop_idx + (1 - ssp_share_lo) * pop_idx_hi) |>
  dplyr::select(run_id, region, year, pop_idx_blend)

gdppc_idx_blend <- run_ssp |>
  dplyr::select(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  left_join(gdppc_idx_region |> rename(ssp_lo = scenario), by = "ssp_lo", relationship = "many-to-many") |>
  left_join(
    gdppc_idx_region |> rename(ssp_hi = scenario, gdppc_idx_hi = gdppc_idx),
    by = c("ssp_hi", "region", "year")
  ) |>
  mutate(gdppc_idx_blend = ssp_share_lo * gdppc_idx + (1 - ssp_share_lo) * gdppc_idx_hi) |>
  dplyr::select(run_id, region, year, gdppc_idx_blend)

world_pop_by_run <- pop_idx_blend |>
  left_join(pop_2024_region, by = "region") |>
  mutate(pop_run = pop_2024 * pop_idx_blend) |>
  group_by(run_id, year) |>
  summarise(world_pop = sum(pop_run, na.rm = TRUE), .groups = "drop")

world_gdp_by_run <- pop_idx_blend |>
  left_join(gdppc_idx_blend, by = c("run_id", "region", "year")) |>
  left_join(gdp_2024_region, by = "region") |>
  mutate(gdp_run = gdp_2024 * pop_idx_blend * gdppc_idx_blend) |>
  group_by(run_id, year) |>
  summarise(world_gdp = sum(gdp_run, na.rm = TRUE), .groups = "drop")


# ── SECTION D: Historical M/G and S/G by sub-material / end-use -------------

cat("D: Historical M/G and S/G\n")

biomass_hist <- dmc_hist |>
  filter(
    material_category %in%
      c(BIOMASS_CATS_NAMED, "Wild catch and harvest", "Non-wild animal products", "Products mainly from biomass nec.")
  ) |>
  mutate(material_category = if_else(material_category %in% BIOMASS_CATS_NAMED, material_category, "Other biomass")) |>
  group_by(year, material_category) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  left_join(pop_world_hist |> dplyr::select(year, population), by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  # mg = kg per person (panel c: biomass is sampled per capita);
  # mg_gdp = kg/$ (per-GDP copy of the panel, Figures/Exploratory/)
  mutate(mg = DMC_Mt * 1e9 / population, mg_gdp = DMC_Mt * 1e9 / GDP_PPP2021USD)

fossil_hist <- dmc_hist |>
  filter(
    material_category %in%
      c(
        FOSSIL_CATS_NAMED,
        "Oil shale and tar sands",
        "Refined fossil fuels mainly for fuel e.g. LPG gasoline diesel",
        "Other products mainly from fossil fuels e.g. plastics"
      )
  ) |>
  mutate(
    material_category = if_else(material_category %in% FOSSIL_CATS_NAMED, material_category, "Other fossil fuels")
  ) |>
  group_by(year, material_category) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  mutate(mg = DMC_Mt * 1e9 / GDP_PPP2021USD)

# Power sector history (panels d/f): EIA installed capacity per region, 1980-HIST_END
# (01-PrepareData/05-Aggregate_EIA_Capacity.R) x the model's static material
# intensities (power_material_intensity.csv, t/GW and t/GWh). EIA aggregates are
# split into model technologies with each region's 2025 model anchor mix (fossil
# -> coal/gas/oil, solar -> PV/CSP, wind -> onshore/offshore), held constant;
# batteries = BATTERY_GWH_PER_GW x (solar + wind) GW, as in the model. Pumped
# storage and tide/wave have no model technology.
eia_gw <- read_csv("Parameters/EIA-Capacity/capacity_region_historical.csv", show_col_types = FALSE) |>
  filter(year <= HIST_END)

EIA_SPLIT <- c(coal = "fossil", gas = "fossil", oil = "fossil", solar_pv = "solar", solar_csp = "solar", wind_onshore = "wind", wind_offshore = "wind")
power_split <- read_csv("Parameters/Simulation/power_capacity_anchor.csv", show_col_types = FALSE) |>
  mutate(eia_tech = coalesce(unname(EIA_SPLIT[tech]), tech)) |>
  group_by(region, eia_tech) |>
  mutate(split = if (sum(cap_2025_gw) > 0) cap_2025_gw / sum(cap_2025_gw) else 1 / n()) |>
  ungroup() |>
  dplyr::select(region, tech, eia_tech, split)

power_units_hist <- eia_gw |>
  inner_join(power_split, by = c("region", "eia_tech"), relationship = "many-to-many") |>
  transmute(region, year, unit_key = tech, units = gw * split)
power_units_hist <- bind_rows(
  power_units_hist,
  eia_gw |>
    filter(eia_tech %in% c("solar", "wind")) |>
    group_by(region, year) |>
    summarise(units = BATTERY_GWH_PER_GW * sum(gw), .groups = "drop") |>
    mutate(unit_key = "battery")
)

# Region x year x model material (Metal_Fe, Metal_Cu, Metal_Al, Metal_OtherNonFe, Non-metallic minerals), Mt
POWER_MATERIAL_LABEL <- c(setNames(names(METAL_KEYS), METAL_KEYS), "nonmetallic_minerals" = "Non-metallic minerals")
power_hist_region <- power_units_hist |>
  inner_join(read_csv("Parameters/Simulation/power_material_intensity.csv", show_col_types = FALSE), by = "unit_key", relationship = "many-to-many") |>
  mutate(material = unname(POWER_MATERIAL_LABEL[material_group])) |>
  group_by(Region = region, material, year) |>
  summarise(power_Mt = sum(units * t_per_unit) / 1e6, .groups = "drop") # GW x t/GW -> Mt

# Same carve-out as the model (02-PowerSector.R): the power stock is removed from
# civil engineering, per region x material, in every historical year
stock_subenduse_hist <- stock_subenduse_hist |>
  left_join(power_hist_region |> mutate(sub_use = POWER_CARVEOUT_SUB_USE), by = c("Region", "material", "sub_use", "year")) |>
  mutate(stock_Mt = stock_Mt - coalesce(power_Mt, 0)) |>
  dplyr::select(-power_Mt)
neg_hist <- stock_subenduse_hist |> filter(sub_use == POWER_CARVEOUT_SUB_USE, stock_Mt < 0)
if (nrow(neg_hist) > 0) {
  print(neg_hist |> arrange(stock_Mt) |> head(20) |> as.data.frame())
  stop("Historical power carve-out makes ", POWER_CARVEOUT_SUB_USE, " stock negative (", nrow(neg_hist), " region x material x year cells) -- see table above")
}

power_hist_mg <- power_hist_region |>
  mutate(is_metal = material != "Non-metallic minerals") |>
  group_by(year, is_metal) |>
  summarise(stock_Mt = sum(power_Mt), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD)) |>
  mutate(end_use_label = "Power sector", mg = stock_Mt * 1e9 / GDP_PPP2021USD)

# EIA starts in 1980: S/G extended back to 1970 (display only) with the average
# annual change over 1980-1990, linear from the 1980 value (floored at 0)
POWER_BACKCAST_FROM <- 1970L
power_slope <- power_hist_mg |>
  group_by(is_metal) |>
  summarise(mg_1980 = mg[year == 1980L], slope = (mg[year == 1990L] - mg[year == 1980L]) / 10, .groups = "drop")
power_hist_mg <- bind_rows(
  power_slope |>
    tidyr::crossing(year = seq(POWER_BACKCAST_FROM, 1979L)) |>
    transmute(year, is_metal, end_use_label = "Power sector", mg = pmax(0, mg_1980 - slope * (1980L - year))),
  power_hist_mg
) |>
  arrange(is_metal, year)

power_hist_metal <- power_hist_mg |> filter(is_metal)
power_hist_nonmet <- power_hist_mg |> filter(!is_metal)

cat(
  "  Power sector (EIA x model t/GW), world stock", HIST_END, ": metals", round(power_hist_metal$stock_Mt[power_hist_metal$year == HIST_END]),
  "Mt, minerals", round(power_hist_nonmet$stock_Mt[power_hist_nonmet$year == HIST_END]), "Mt (model 2025 carve-out:",
  round(sum(read_csv("Parameters/Simulation/power_carveout_2025.csv", show_col_types = FALSE) |> filter(material != "Non-metallic minerals") |> pull(carve_Mt))), "/",
  round(sum(read_csv("Parameters/Simulation/power_carveout_2025.csv", show_col_types = FALSE) |> filter(material == "Non-metallic minerals") |> pull(carve_Mt))), "Mt)\n"
)

# Panels e/f: 8 sub-end-use historical lines from sub-enduse stock file (civil engineering net of power)
metal_hist_eu <- stock_subenduse_hist |>
  filter(material %in% names(METAL_KEYS)) |>
  mutate(end_use_label = SUB_USE_LABELS[sub_use]) |>
  group_by(year, end_use_label) |>
  summarise(stock_Mt = sum(stock_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  mutate(mg = stock_Mt * 1e9 / GDP_PPP2021USD)

nonmet_hist_eu <- stock_subenduse_hist |>
  filter(material == "Non-metallic minerals") |>
  mutate(end_use_label = SUB_USE_LABELS[sub_use]) |>
  group_by(year, end_use_label) |>
  summarise(stock_Mt = sum(stock_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  mutate(mg = stock_Mt * 1e9 / GDP_PPP2021USD)


# ── SECTION E: MC projection envelopes (Min / P25 / P50 / P75 / Max) --------

cat("E: MC projection envelopes\n")

## Pop: one value per (run, year) from the continuous SSP blend
pop_env <- world_pop_by_run |> mutate(v = world_pop / 1e9) |> env_quantiles("v", "year")

## GDP/cap: same
gdpcap_env <- world_pop_by_run |>
  left_join(world_gdp_by_run, by = c("run_id", "year")) |>
  mutate(gdpcap = world_gdp / world_pop / 1e3) |>
  env_quantiles("gdpcap", "year")

## Biomass per capita (kg per person) and per GDP (kg/$) per run × sub-material × year
biomass_run <- results |>
  filter(material_group == "biomass", material_key %in% BIOMASS_CATS) |>
  group_by(run_id, material_key, year) |>
  summarise(M_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(world_gdp_by_run, by = c("run_id", "year")) |>
  left_join(world_pop_by_run, by = c("run_id", "year")) |>
  mutate(mg = M_Mt * 1e9 / world_pop, mg_gdp = M_Mt * 1e9 / world_gdp)
biomass_env <- biomass_run |> env_quantiles("mg", c("material_key", "year"))
biomass_env_gdp <- biomass_run |> env_quantiles("mg_gdp", c("material_key", "year"))

## Fossil M/G per run × sub-material × year
fossil_env <- results |>
  filter(material_group == "fossil_fuels", material_key %in% FOSSIL_CATS) |>
  group_by(run_id, material_key, year) |>
  summarise(M_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(world_gdp_by_run, by = c("run_id", "year")) |>
  mutate(mg = M_Mt * 1e9 / world_gdp) |>
  env_quantiles("mg", c("material_key", "year"))

## Metal S/G per run × end-use × year
metal_env <- results |>
  filter(material_group == "metal_ores") |>
  group_by(run_id, material_key, year) |>
  summarise(stock_Mt = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(world_gdp_by_run, by = c("run_id", "year")) |>
  mutate(mg = stock_Mt * 1e9 / world_gdp) |>
  rename(end_use_label = material_key) |>
  env_quantiles("mg", c("end_use_label", "year"))

## Non-metallic S/G per run × end-use × year
nonmet_env <- results |>
  filter(material_group == "nonmetallic_minerals") |>
  group_by(run_id, material_key, year) |>
  summarise(stock_Mt = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(world_gdp_by_run, by = c("run_id", "year")) |>
  mutate(mg = stock_Mt * 1e9 / world_gdp) |>
  rename(end_use_label = material_key) |>
  env_quantiles("mg", c("end_use_label", "year"))

## Total primary DMC
dmc_env <- results |>
  group_by(run_id, year) |>
  summarise(DMC_Gt = sum(primary_consumption_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  env_quantiles("DMC_Gt", "year")

## Total in-use stock (metal + non-metallic only)
stock_env <- results |>
  filter(material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  group_by(run_id, year) |>
  summarise(stock_Gt = sum(in_use_stock_Mt, na.rm = TRUE) / 1e6, .groups = "drop") |>
  env_quantiles("stock_Gt", "year")

# Panel g: per-run total material consumption growth 2024 -> PROJ_END (ratio
# and %/yr); median and 2.5th-97.5th percentiles across runs (as Table 1).
# 2024 = base year, the same in every run (mc_state_2024.csv, 03-RunSimulations.R)
dmc_growth_g <- results |>
  filter(year == PROJ_END) |>
  group_by(run_id) |>
  summarise(M_end = sum(primary_consumption_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  mutate(
    M2024 = sum(readr::read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE)$primary_consumption_Mt) / 1e3,
    ratio = M_end / M2024,
    cagr = 100 * (ratio^(1 / (PROJ_END - 2024L)) - 1)
  )
cat("  Panel g -- total material consumption growth 2024 ->", PROJ_END, "across runs:\n")
print(
  tibble::tibble(
    stat = c("p2.5", "median", "p97.5"),
    Gt_2024 = round(quantile(dmc_growth_g$M2024, c(0.025, 0.5, 0.975), names = FALSE), 1),
    Gt_end = round(quantile(dmc_growth_g$M_end, c(0.025, 0.5, 0.975), names = FALSE), 1),
    ratio = round(quantile(dmc_growth_g$ratio, c(0.025, 0.5, 0.975), names = FALSE), 2),
    pct_yr = round(quantile(dmc_growth_g$cagr, c(0.025, 0.5, 0.975), names = FALSE), 2)
  ) |>
    as.data.frame()
)


# ── SECTION F: Historical stacked data for panels g/h -----------------------

cat("F: Historical totals for g/h\n")

# UNEP DMC of every item of the four material groups (the items the projection
# covers; the model is anchored to the same UNEP 2024 values, 03-RunSimulations.R)
dmc_total_hist <- dmc_hist |>
  left_join(
    readxl::read_excel("Inputs/Dict_Materials.xlsx", sheet = "Categories") |>
      dplyr::select(material_category = Material_22, mat_group = Material_group),
    by = "material_category"
  ) |>
  filter(mat_group %in% c("Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals"), year <= HIST_END) |>
  group_by(year, mat_group) |>
  summarise(DMC_Gt = sum(DMC_Mt, na.rm = TRUE) / 1e3, .groups = "drop")
stopifnot(n_distinct(dmc_total_hist$mat_group) == 4)
cat("  Panel g -- UNEP total", HIST_END, ":", round(sum(dmc_total_hist$DMC_Gt[dmc_total_hist$year == HIST_END]), 1), "Gt\n")

mat_order <- dmc_total_hist |>
  group_by(mat_group) |>
  summarise(total = sum(DMC_Gt), .groups = "drop") |>
  arrange(total) |>
  pull(mat_group)
dmc_total_hist <- dmc_total_hist |> mutate(mat_group = factor(mat_group, levels = mat_order))
dmc_total_hist_sum <- dmc_total_hist |> group_by(year) |> summarise(DMC_Gt = sum(DMC_Gt), .groups = "drop")

dmc_stack_labels <- dmc_total_hist |>
  filter(year == STACK_LABEL_YEAR) |>
  arrange(desc(mat_group)) |>
  mutate(
    cum_top = cumsum(DMC_Gt),
    cum_bot = dplyr::lag(cum_top, default = 0),
    label_y = (cum_top + cum_bot) / 2,
    label = as.character(mat_group)
  )

stock_total_hist <- stock_hist_raw |>
  filter(material %in% c("Metal ores", "Non-metallic minerals"), end_use %in% STOCK_ENDUSE_HIST) |>
  mutate(end_use_label = ENDUSE_LABELS[end_use]) |>
  group_by(year, end_use_label) |>
  summarise(stock_Gt = sum(stock_Mt, na.rm = TRUE) / 1e6, .groups = "drop") |> # to thousand Gt
  filter(year <= HIST_END)

enduse_order <- stock_total_hist |>
  group_by(end_use_label) |>
  summarise(total = sum(stock_Gt), .groups = "drop") |>
  arrange(total) |>
  pull(end_use_label)
stock_total_hist <- stock_total_hist |> mutate(end_use_label = factor(end_use_label, levels = enduse_order))
stock_total_hist_sum <- stock_total_hist |> group_by(year) |> summarise(stock_Gt = sum(stock_Gt), .groups = "drop")

stock_stack_labels <- stock_total_hist |>
  filter(year == STACK_LABEL_YEAR) |>
  arrange(desc(end_use_label)) |>
  mutate(cum_top = cumsum(stock_Gt), cum_bot = dplyr::lag(cum_top, default = 0), label_y = (cum_top + cum_bot) / 2) |>
  filter(end_use_label %in% c("Buildings", "Civil infrastructure"))


# ── SECTION F2: Anchor MC envelopes to actual 2024 values --------------------
# The MC-reconstructed 2024 value (SSP blend / stock-flow init) does not
# exactly equal the historical series it's spliced onto. Swap each envelope's
# HIST_END row for the true historical value so the dashed projection and its
# band start exactly where the solid historical line ends.

cat("F2: Anchoring MC envelopes to 2024 historical values\n")

pop_env <- pop_env |>
  filter(year > HIST_END) |>
  bind_rows(
    pop_world_hist |>
      filter(year == HIST_END) |>
      transmute(
        year,
        p_min = population / 1e9,
        p25 = population / 1e9,
        p50 = population / 1e9,
        p75 = population / 1e9,
        p_max = population / 1e9
      )
  )

gdpcap_env <- gdpcap_env |>
  filter(year > HIST_END) |>
  bind_rows(
    gdp_world_hist |>
      left_join(pop_world_hist, by = "year") |>
      filter(year == HIST_END) |>
      transmute(
        year,
        p_min = GDP_PPP2021USD / population / 1e3,
        p25 = GDP_PPP2021USD / population / 1e3,
        p50 = GDP_PPP2021USD / population / 1e3,
        p75 = GDP_PPP2021USD / population / 1e3,
        p_max = GDP_PPP2021USD / population / 1e3
      )
  )

biomass_env <- biomass_env |>
  filter(year > HIST_END) |>
  bind_rows(
    biomass_hist |>
      filter(year == HIST_END) |>
      transmute(material_key = material_category, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
  )
biomass_env_gdp <- biomass_env_gdp |>
  filter(year > HIST_END) |>
  bind_rows(
    biomass_hist |>
      filter(year == HIST_END) |>
      transmute(material_key = material_category, year, p_min = mg_gdp, p25 = mg_gdp, p50 = mg_gdp, p75 = mg_gdp, p_max = mg_gdp)
  )

fossil_env <- fossil_env |>
  filter(year > HIST_END) |>
  bind_rows(
    fossil_hist |>
      filter(year == HIST_END) |>
      transmute(material_key = material_category, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
  )

metal_env <- metal_env |>
  filter(year > HIST_END) |>
  bind_rows(
    metal_hist_eu |>
      filter(year == HIST_END) |>
      transmute(end_use_label, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
  )

nonmet_env <- nonmet_env |>
  filter(year > HIST_END) |>
  bind_rows(
    nonmet_hist_eu |>
      filter(year == HIST_END) |>
      transmute(end_use_label, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
  )

# Anchor the power projection to the EIA HIST_END value, as for every other end use
metal_env <- bind_rows(
  metal_env,
  power_hist_metal |> filter(year == HIST_END) |> transmute(end_use_label, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
)
nonmet_env <- bind_rows(
  nonmet_env,
  power_hist_nonmet |> filter(year == HIST_END) |> transmute(end_use_label, year, p_min = mg, p25 = mg, p50 = mg, p75 = mg, p_max = mg)
)

dmc_env <- dmc_env |>
  filter(year > HIST_END) |>
  bind_rows(
    dmc_total_hist_sum |>
      filter(year == HIST_END) |>
      transmute(year, p_min = DMC_Gt, p25 = DMC_Gt, p50 = DMC_Gt, p75 = DMC_Gt, p_max = DMC_Gt)
  )

stock_env <- stock_env |>
  filter(year > HIST_END) |>
  bind_rows(
    stock_total_hist_sum |>
      filter(year == HIST_END) |>
      transmute(year, p_min = stock_Gt, p25 = stock_Gt, p50 = stock_Gt, p75 = stock_Gt, p_max = stock_Gt)
  )


# ── SECTION F3: Mean composition bars for panels g/h --------------------------
# One stacked bar right of each panel at PROJ_END: the mean of the per-run shares
# over all runs (same statistic as Figure 3 panel b and S08; not one run's mix),
# split by material (g) or end use (h), stacked to the
# median total in the same order as the historical areas, labelled with % shares.

cat("F3: Mean composition bars\n")

run_total_g <- results |>
  filter(year == PROJ_END) |>
  group_by(run_id) |>
  summarise(v = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")

# One bar at PROJ_END, outside the box; the HIST_END composition is
# labelled directly on the historical stack (hist_lab_g / hist_lab_h below)
bar_g <- results |>
  filter(year == PROJ_END) |>
  mutate(
    mat_group = case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% c("metal_ores", "metal_gold") ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    )
  ) |>
  group_by(run_id, year, mat_group) |>
  summarise(v = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  group_by(run_id) |>
  mutate(run_share = v / sum(v)) |>
  group_by(year, mat_group) |>
  summarise(share = mean(run_share), .groups = "drop") |>
  mutate(v = share * median(run_total_g$v) / 1e3, mat_group = factor(mat_group, levels = mat_order)) |>
  # last factor level at the bottom, as in the stacked historical area
  arrange(year, desc(mat_group)) |>
  group_by(year) |>
  mutate(ymax = cumsum(v), ymin = dplyr::lag(ymax, default = 0), share = v / sum(v)) |>
  ungroup() |>
  mutate(x0 = PROJ_END + 1)

run_total_h <- results |>
  filter(year == PROJ_END, material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  group_by(run_id) |>
  summarise(v = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop")

bar_h <- results |>
  filter(year == PROJ_END, material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  mutate(
    end_use_label = case_when(
      material_key %in% c("Residential", "Non-residential") ~ "Buildings",
      material_key %in% c("Roads", "Civil engineering") ~ "Civil infrastructure",
      material_key %in% c("Machinery", "Vehicles") ~ "Machinery",
      material_key %in% c("Durables", "Packaging") ~ "Short-lived products",
      material_key == "Power sector" ~ "Power sector"
    )
  ) |>
  group_by(run_id, year, end_use_label) |>
  summarise(v = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop") |>
  group_by(run_id) |>
  mutate(run_share = v / sum(v)) |>
  group_by(year, end_use_label) |>
  summarise(share = mean(run_share), .groups = "drop") |>
  mutate(v = share * median(run_total_h$v) / 1e6) |>
  # Power sector (not in the historical stacked area) on top of the historical end-use order
  mutate(end_use_label = factor(end_use_label, levels = c("Power sector", enduse_order))) |>
  arrange(year, desc(end_use_label)) |>
  group_by(year) |>
  mutate(ymax = cumsum(v), ymin = dplyr::lag(ymax, default = 0), share = v / sum(v)) |>
  ungroup() |>
  mutate(x0 = PROJ_END + 1)
stopifnot(!anyNA(bar_g$mat_group), !anyNA(bar_h$end_use_label))

# HIST_END shares, written on the historical stacked areas (same stacking order)
hist_lab_g <- dmc_total_hist |>
  filter(year == HIST_END) |>
  arrange(desc(mat_group)) |>
  mutate(ymax = cumsum(DMC_Gt), ymin = dplyr::lag(ymax, default = 0), share = DMC_Gt / sum(DMC_Gt))
hist_lab_h <- stock_total_hist |>
  filter(year == HIST_END) |>
  arrange(desc(end_use_label)) |>
  mutate(ymax = cumsum(stock_Gt), ymin = dplyr::lag(ymax, default = 0), share = stock_Gt / sum(stock_Gt))


# ── SECTION G: Build panels --------------------------------------------------

cat("G: Building panels\n")

# Direct-label angle = local tangent of the line at the label year: slope from
# (year-10) to (year+10), normalised by the panel's y-range / x-range so the
# angle reflects the line's visual slope, then atan()'d into [-90, 90] degrees
# and snapped to 0 whenever it falls within +-10 degrees of horizontal.

# Historical line-label data for panels c/d
bio_yrange <- max(biomass_env$p_max, biomass_hist$mg, na.rm = TRUE)
bio_slope <- biomass_hist |>
  filter(year %in% c(LABEL_YEAR - 10, LABEL_YEAR + 10)) |>
  dplyr::select(material_category, year, mg) |>
  pivot_wider(names_from = year, values_from = mg, names_prefix = "yr") |>
  mutate(
    angle = atan(
      (.data[[paste0("yr", LABEL_YEAR + 10)]] - .data[[paste0("yr", LABEL_YEAR - 10)]]) / 20 / (bio_yrange / X_RANGE_YR)
    ) *
      180 /
      pi,
    angle = if_else(abs(angle) <= 10, 0, angle)
  ) |>
  dplyr::select(material_category, angle) |>
  mutate(angle = case_when(material_category == "Wood" ~ -20, str_detect(material_category, "Grazed") ~ -50, T ~ angle))

bio_labels <- biomass_hist |>
  filter(year == LABEL_YEAR) |>
  mutate(label_x = str_remove(material_category, " and fodder crops")) |>
  left_join(bio_slope, by = "material_category")

fossil_yrange <- max(fossil_env$p_max, fossil_hist$mg, na.rm = TRUE)
fossil_slope <- fossil_hist |>
  filter(year %in% c(LABEL_YEAR - 10, LABEL_YEAR + 10)) |>
  dplyr::select(material_category, year, mg) |>
  pivot_wider(names_from = year, values_from = mg, names_prefix = "yr") |>
  mutate(
    angle = atan(
      (.data[[paste0("yr", LABEL_YEAR + 10)]] - .data[[paste0("yr", LABEL_YEAR - 10)]]) /
        20 /
        (fossil_yrange / X_RANGE_YR)
    ) *
      180 /
      pi,
    angle = if_else(abs(angle) <= 10, 0, angle)
  ) |>
  dplyr::select(material_category, angle) |>
  mutate(angle = case_when(material_category == "Coal" ~ 0, T ~ angle))
fossil_labels <- fossil_hist |> filter(year == LABEL_YEAR) |> left_join(fossil_slope, by = "material_category")

# Direct historical labels for panels e/f (at HIST_LABEL_YEAR); year+10 falls in
# the projection period, so its value comes from the MC median (p50), matching
# the dashed median line the label sits on.
metal_yrange <- max(metal_env$p_max, metal_hist_eu$mg, na.rm = TRUE)
metal_slope <- metal_hist_eu |>
  filter(year == HIST_LABEL_YEAR - 10) |>
  dplyr::select(end_use_label, mg_lo = mg) |>
  left_join(
    metal_env |> filter(year == HIST_LABEL_YEAR + 4) |> dplyr::select(end_use_label, mg_hi = p50),
    by = "end_use_label"
  ) |>
  mutate(
    angle = atan((mg_hi - mg_lo) / 20 / (metal_yrange / X_RANGE_YR)) * 180 / pi,
    angle = if_else(abs(angle) <= 10, 0, angle)
  ) |>
  dplyr::select(end_use_label, angle) |>
  mutate(angle = case_when(str_detect(end_use_label, "Non-") ~ -15, end_use_label == "Civil eng." ~ 5, T ~ angle))
metal_hist_labels <- metal_hist_eu |>
  filter(year == HIST_LABEL_YEAR) |>
  left_join(metal_slope, by = "end_use_label") |>
  mutate(aux_label = str_replace(end_use_label, "tial Bldg", "tial\nBldg"))

nonmet_yrange <- max(nonmet_env$p_max, nonmet_hist_eu$mg, na.rm = TRUE)
nonmet_slope <- nonmet_hist_eu |>
  filter(year == HIST_LABEL_YEAR - 10) |>
  dplyr::select(end_use_label, mg_lo = mg) |>
  left_join(
    nonmet_env |> filter(year == HIST_LABEL_YEAR + 4) |> dplyr::select(end_use_label, mg_hi = p50),
    by = "end_use_label"
  ) |>
  mutate(
    angle = atan((mg_hi - mg_lo) / 20 / (nonmet_yrange / X_RANGE_YR)) * 180 / pi,
    angle = if_else(abs(angle) <= 10, 0, angle)
  ) |>
  dplyr::select(end_use_label, angle) |>
  mutate(angle = case_when(end_use_label == "Roads" ~ 0, end_use_label == "Residential Bldg" ~ 25, T ~ angle))

nonmet_hist_labels <- nonmet_hist_eu |>
  filter(year == HIST_LABEL_YEAR, end_use_label %in% F_LABEL_ENDUSES) |>
  left_join(nonmet_slope, by = "end_use_label")


# ranges
bio_range <- biomass_env |>
  filter(year == PROJ_END) |>
  mutate(
    pos_x = case_when(
      material_key == "Crops" ~ 0,
      material_key == "Crop Residues" ~ 1,
      str_detect(material_key, "Grazed") ~ 2,
      material_key == "Wood" ~ 3,
      material_key == "Other biomass" ~ 4,
      T ~ 0
    )
  )
bio_range_gdp <- biomass_env_gdp |>
  filter(year == PROJ_END) |>
  inner_join(bio_range |> dplyr::select(material_key, pos_x), by = "material_key")

fossil_range <- fossil_env |>
  filter(year == PROJ_END) |>
  mutate(
    pos_x = case_when(
      material_key == "Coal" ~ 0,
      material_key == "Petroleum" ~ 1,
      str_detect(material_key, "Natural") ~ 2,
      material_key == "Other fossil fuels" ~ 3,
      T ~ 0
    )
  )

# (no Roads range: MISO roads hold no metal, so there is no metal-roads stock)
metal_range <- metal_env |>
  filter(year == PROJ_END) |>
  mutate(
    pos_x = case_when(
      str_detect(end_use_label, "Civil") ~ 1,
      end_use_label == "Machinery" ~ 2,
      end_use_label == "Residential" ~ 0,
      end_use_label == "Non-residential" ~ 1,
      end_use_label == "Vehicles" ~ 2,
      end_use_label == "Durables" ~ 0,
      end_use_label == "Packaging" ~ 1,
      end_use_label == "Power sector" ~ 3,
      T ~ 0
    )
  )

nonmet_range <- nonmet_env |>
  filter(year == PROJ_END) |>
  mutate(
    pos_x = case_when(
      end_use_label == "Residential" ~ 0,
      end_use_label == "Non-residential" ~ 1,
      end_use_label == "Roads" ~ 2,
      str_detect(end_use_label, "Civil") ~ 3,
      end_use_label == "Power sector" ~ 4,
      T ~ 0
    )
  )


## Panel (a) — Population -------------------------------------------------------

pop_hist <- pop_world_hist |> filter(year <= HIST_END) |> mutate(v = population / 1e9)

p1 <- ggplot() +
  geom_ribbon(
    data = pop_env,
    aes(x = year, ymin = p_min, ymax = p_max),
    fill = POP_COLOR,
    alpha = RIBBON_ALPHA_MINMAX
  ) +
  geom_ribbon(data = pop_env, aes(x = year, ymin = p25, ymax = p75), fill = POP_COLOR, alpha = RIBBON_ALPHA_IQR) +
  geom_line(data = pop_hist, aes(x = year, y = v), colour = POP_COLOR, linewidth = HIST_LW) +
  geom_line(
    data = pop_env |> filter(year >= HIST_END),
    aes(x = year, y = p50),
    colour = POP_COLOR,
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  # custom legend (lower-right, below the projection): nested Min-Max / P25-P75 bands + median,
  # rows spaced 1.2 apart
  # fmt: skip
  annotate("rect",xmin = 2031,xmax = 2042,ymin = 0.9,ymax = 5.7,fill = "grey50",alpha = RIBBON_ALPHA_MINMAX,colour = NA) +
  # fmt: skip
  annotate("rect",xmin = 2031,xmax = 2042,ymin = 2.1,ymax = 4.5,fill = "grey50",alpha = RIBBON_ALPHA_IQR,colour = NA) +
  # fmt: skip
  annotate("segment", x = 2030, xend = 2043, y = 3.3, yend = 3.3, colour = "grey35", linewidth = PROJ_LW,linetype="dashed") +
  annotate("text", x = 2044, y = 5.7, label = "Max", hjust = 0, vjust = 0.5, size = LABEL_SZ, colour = "grey30") +
  # fmt: skip
  annotate("text", x = 2044, y = 4.5,  label = paste0(round(CI_HI * 100), "%ile") , hjust = 0, vjust = 0.5, size = LABEL_SZ, colour = "grey30") +
  annotate("text", x = 2044, y = 3.3, label = "median", hjust = 0, vjust = 0.5, size = LABEL_SZ, colour = "grey30") +
  # fmt: skip
  annotate("text", x = 2044, y = 2.1,  label = paste0(round(CI_LO * 100), "%ile") , hjust = 0, vjust = 0.5, size = LABEL_SZ, colour = "grey30") +
  annotate("text", x = 2044, y = 0.9, label = "Min", hjust = 0, vjust = 0.5, size = LABEL_SZ, colour = "grey30") +
  present_line_bot +
  x_sc +
  y_sc +
  co +
  panel_tag("a") +
  labs(x = NULL, y = "Population (billion)", title = "Population") +
  theme_pb_large() +
  FONT_BUMP


## Panel (b) — GDP per capita ---------------------------------------------------

gdp_cap_hist <- gdp_world_hist |>
  left_join(pop_world_hist, by = "year") |>
  filter(year <= HIST_END) |>
  mutate(v = GDP_PPP2021USD / population / 1e3)

p2 <- ggplot() +
  geom_ribbon(
    data = gdpcap_env,
    aes(x = year, ymin = p_min, ymax = p_max),
    fill = GDPCAP_COLOR,
    alpha = RIBBON_ALPHA_MINMAX
  ) +
  geom_ribbon(data = gdpcap_env, aes(x = year, ymin = p25, ymax = p75), fill = GDPCAP_COLOR, alpha = RIBBON_ALPHA_IQR) +
  geom_line(data = gdp_cap_hist, aes(x = year, y = v), colour = GDPCAP_COLOR, linewidth = HIST_LW) +
  geom_line(
    data = gdpcap_env |> filter(year >= HIST_END),
    aes(x = year, y = p50),
    colour = GDPCAP_COLOR,
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  present_line_top +
  x_sc +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), breaks = seq(0, 100, 5), labels = function(x) {
    ifelse(x %% 10 == 0, x, "")
  }) +
  co +
  panel_tag("b") +
  labs(x = NULL, y = "GDP per capita ('000 $/p)", title = "GDP per capita") +
  theme_pb_large() +
  FONT_BUMP


## Panel (c) — Biomass: per-person copy (Figures/Exploratory), then the per-GDP panel of the figure ----

p3 <- ggplot() +
  geom_ribbon(
    data = biomass_env,
    aes(x = year, ymin = p_min, ymax = p_max, fill = material_key),
    alpha = RIBBON_ALPHA_MINMAX,
    show.legend = FALSE
  ) +
  geom_ribbon(
    data = biomass_env,
    aes(x = year, ymin = p25, ymax = p75, fill = material_key),
    alpha = RIBBON_ALPHA_IQR,
    show.legend = FALSE
  ) +
  geom_line(data = biomass_hist, aes(x = year, y = mg, colour = material_category), linewidth = HIST_LW) +
  geom_line(
    data = biomass_env |> filter(year >= HIST_END),
    aes(x = year, y = p50, colour = material_key),
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  geom_rect(
    data = bio_range,
    aes(
      xmin = PROJ_END + pos_x + 1,
      xmax = PROJ_END + pos_x + 1 + 0.45,
      ymin = p_min,
      ymax = pmax(p_max, p_min + 15), # min visible height: Other biomass's range is ~0 wide
      fill = material_key
    ),
    color = NA
  ) +
  # Fixed label spots next to each line
  geom_text(
    data = bio_labels |>
      dplyr::select(material_category, label_x) |>
      dplyr::inner_join(
        tibble::tribble(
          ~label_x, ~x, ~y, ~angle,
          "Grazed biomass", 1989, 1370, -14,
          "Crops", 1977, 1070, 0,
          "Crop Residues", 1986, 570, 0,
          "Wood", 1980, 270, 0,
          "Other biomass", 1996, 120, 0
        ),
        by = "label_x"
      ),
    aes(x = x, y = y, colour = material_category, label = label_x, angle = atan(ANGLE_ADJ[2] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  # Axis in tons per person (data stay in kg per person; only the labels convert)
  scale_y_continuous(breaks = seq(0, 2500, 250), labels = function(x) {
    ifelse(x %% 500 == 0, ifelse(x == 0, "0", sprintf("%.1f", x / 1000)), "")
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 2500), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_MATERIALS, guide = "none") +
  scale_fill_manual(values = PALETTE_MATERIALS, guide = "none") +
  panel_tag("c") +
  labs(x = NULL, y = "Consumption per capita (tons/person)", title = "Biomass consumption per capita") +
  theme_pb_large() +
  FONT_BUMP

# Panel c of the figure: biomass intensity (kg/$)
p3_gdp <- ggplot() +
  geom_ribbon(
    data = biomass_env_gdp,
    aes(x = year, ymin = p_min, ymax = p_max, fill = material_key),
    alpha = RIBBON_ALPHA_MINMAX,
    show.legend = FALSE
  ) +
  geom_ribbon(
    data = biomass_env_gdp,
    aes(x = year, ymin = p25, ymax = p75, fill = material_key),
    alpha = RIBBON_ALPHA_IQR,
    show.legend = FALSE
  ) +
  geom_line(data = biomass_hist, aes(x = year, y = mg_gdp, colour = material_category), linewidth = HIST_LW) +
  geom_line(
    data = biomass_env_gdp |> filter(year >= HIST_END),
    aes(x = year, y = p50, colour = material_key),
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  geom_rect(
    data = bio_range_gdp,
    aes(
      xmin = PROJ_END + pos_x + 1,
      xmax = PROJ_END + pos_x + 1 + 0.45,
      ymin = p_min,
      ymax = pmax(p_max, p_min + 0.0018), # min visible height: Other biomass's range is ~0 wide

      fill = material_key
    ),
    color = NA
  ) +
  # Fixed label spots and angles (from the hand-edited SVG), next to each line
  geom_text(
    data = bio_labels |>
      dplyr::select(material_category, label_x) |>
      dplyr::inner_join(
        tibble::tribble(
          ~label_x, ~x, ~y, ~angle,
          "Grazed biomass", 1982, 0.141, -50,
          "Crops", 1979, 0.105, -9,
          "Crop Residues", 1985, 0.081, -12,
          "Wood", 1982.5, 0.050, -15,
          "Other biomass", 1985, 0.010, 0
        ),
        by = "label_x"
      ),
    aes(x = x, y = y, colour = material_category, label = label_x, angle = atan(ANGLE_ADJ[2] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.2, 0.025), labels = function(x) {
    ifelse(abs(x / 0.05 - round(x / 0.05)) < 1e-9, x, "") # tolerance: %% on decimals misses e.g. 0.3
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.2), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_MATERIALS, guide = "none") +
  scale_fill_manual(values = PALETTE_MATERIALS, guide = "none") +
  panel_tag("c", side = "right") +
  labs(x = NULL, y = "Material consumption\nper GDP (kg/$)", title = "Biomass material flow intensity") +
  theme_pb_large() +
  FONT_BUMP


## Panel (e) — M/G Fossil fuels ------------------------------------------------

p4 <- ggplot() +
  geom_ribbon(
    data = fossil_env,
    aes(x = year, ymin = p_min, ymax = p_max, fill = material_key),
    alpha = RIBBON_ALPHA_MINMAX,
    show.legend = FALSE
  ) +
  geom_ribbon(
    data = fossil_env,
    aes(x = year, ymin = p25, ymax = p75, fill = material_key),
    alpha = RIBBON_ALPHA_IQR,
    show.legend = FALSE
  ) +
  geom_line(data = fossil_hist, aes(x = year, y = mg, colour = material_category), linewidth = HIST_LW) +
  geom_line(
    data = fossil_env |> filter(year >= HIST_END),
    aes(x = year, y = p50, colour = material_key),
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  geom_rect(
    data = fossil_range,
    aes(
      xmin = PROJ_END + pos_x + 1,
      xmax = PROJ_END + pos_x + 1 + 0.45,
      ymin = p_min,
      ymax = p_max,
      fill = material_key
    ),
    color = NA
  ) +
  # Fixed label spots and angles (from the hand-edited SVG), next to each line
  geom_text(
    data = tibble::tribble(
      ~material_category, ~x, ~y, ~angle,
      "Coal", 1984, 0.090, 0,
      "Petroleum", 1987.4, 0.048, -17,
      "Natural Gas", 1982, 0.0268, 0,
      "Other fossil fuels", 1987, 0.0073, 0
    ),
    aes(x = x, y = y, colour = material_category, label = material_category, angle = atan(ANGLE_ADJ[3] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.10, 0.025), labels = function(x) {
    ifelse(abs(x / 0.05 - round(x / 0.05)) < 1e-9, ifelse(x == 0, "0", sprintf("%.2f", x)), "") # 2 decimals: 0.05, 0.10
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.10), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_MATERIALS, guide = "none") +
  scale_fill_manual(values = PALETTE_MATERIALS, guide = "none") +
  panel_tag("e", side = "right") +
  labs(x = NULL, y = "Material consumption\nper GDP (kg/$)", title = "Fossil fuels material flow intensity") +
  theme_pb_large() +
  FONT_BUMP


## Panel (d) — S/G Metal ores by end-use (8 sub-end-uses) ----------------------

p5 <- ggplot() +
  geom_ribbon(
    data = metal_env,
    aes(x = year, ymin = p_min, ymax = p_max, fill = end_use_label),
    alpha = RIBBON_ALPHA_MINMAX,
    show.legend = FALSE
  ) +
  geom_ribbon(
    data = metal_env,
    aes(x = year, ymin = p25, ymax = p75, fill = end_use_label),
    alpha = RIBBON_ALPHA_IQR,
    show.legend = FALSE
  ) +
  geom_line(data = metal_hist_eu, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = power_hist_metal, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(
    data = metal_env |> filter(year >= HIST_END),
    aes(x = year, y = p50, colour = end_use_label),
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  geom_rect(
    data = metal_range,
    aes(
      xmin = PROJ_END + pos_x + 1,
      xmax = PROJ_END + pos_x + 1 + 0.45,
      ymin = p_min,
      ymax = p_max,
      fill = end_use_label
    ),
    color = NA
  ) +
  # Horizontal direct labels at fixed spots next to each historical line (the
  # lines cross and bunch, so slope-following labels overlapped); the three
  # near-zero lines (packaging, durables, power sector) share one row above them
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Civil eng.", 1985, 0.0935, 0,
      "Residential Bldg", 1993, 0.0617, 0,
      "Machinery", 2014.5, 0.0490, 0,
      "Non-residential Bldg", 1998, 0.0341, -14,
      "Vehicles", 1978.5, 0.0323, 7.6,
      "Packaging", 1981.3, 0.0200, 0,
      "Durables", 1988.1, 0.0121, 0,
      "Power sector", 2010.9, 0.0113, 0
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = atan(ANGLE_ADJ[2] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  # Leader lines from the Packaging / Power sector labels to their near-zero lines
  geom_segment(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~xend, ~yend,
      "Packaging", 1977.4, 0.0154, 1981.9, 0.00045,
      "Power sector", 2010.6, 0.0082, 2013.9, 0.0028
    ),
    aes(x = x, y = y, xend = xend, yend = yend, colour = end_use_label),
    linewidth = 0.18, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.15, 0.025), labels = function(x) {
    ifelse(abs(x / 0.05 - round(x / 0.05)) < 1e-9, ifelse(x == 0, "0", sprintf("%.2f", x)), "") # 2 decimals: 0.05, 0.10, 0.15
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.15), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  scale_fill_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  panel_tag("d", side = "right") +
  labs(x = "", y = "Metal stock per GDP\n(kg metal/$)", title = "Metals stock intensity") + # stock is metal mass, not ore
  theme_pb_large() +
  FONT_BUMP


## Panel (f) — S/G Non-metallic minerals by end-use (8 sub, 4 labeled) ---------

p6 <- ggplot() +
  geom_ribbon(
    data = nonmet_env,
    aes(x = year, ymin = p_min, ymax = p_max, fill = end_use_label),
    alpha = RIBBON_ALPHA_MINMAX,
    show.legend = FALSE
  ) +
  geom_ribbon(
    data = nonmet_env,
    aes(x = year, ymin = p25, ymax = p75, fill = end_use_label),
    alpha = RIBBON_ALPHA_IQR,
    show.legend = FALSE
  ) +
  geom_line(data = nonmet_hist_eu, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = power_hist_nonmet, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(
    data = nonmet_env |> filter(year >= HIST_END),
    aes(x = year, y = p50, colour = end_use_label),
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  geom_rect(
    data = nonmet_range,
    aes(
      xmin = PROJ_END + pos_x + 1,
      xmax = PROJ_END + pos_x + 1 + 0.45,
      ymin = p_min,
      ymax = p_max,
      fill = end_use_label
    ),
    color = NA
  ) +
  # Fixed label spots (as in panel d): Roads above its peak, the building
  # lines' labels on their own side, Civil eng. below the lowest line
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Roads", 1993, 3.40, 0,
      "Residential Bldg", 1987, 1.53, 17,
      "Non-residential Bldg", 1999, 2.32, 0,
      "Civil eng.", 2015, 1.06, 17,
      "Power sector", 2007.3, 0.21, 0
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = atan(ANGLE_ADJ[3] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  # Line from the Non-residential Bldg label (between Roads and Residential) to its line
  geom_segment(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~xend, ~yend,
      "Non-residential Bldg", 2011, 2.21, 2019, 1.86
    ),
    aes(x = x, y = y, xend = xend, yend = yend, colour = end_use_label),
    linewidth = 0.25, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 4, 0.5), labels = function(x) {
    ifelse(x %% 1 == 0, x, "")
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 4), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  scale_fill_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  panel_tag("f") +
  labs(x = "", y = "Stock per GDP (kg/$)", title = "Non-metallic minerals stock intensity") +
  theme_pb_large() +
  FONT_BUMP


## Panel (g) — Total material consumption --------------------------------------

p7 <- ggplot() +
  geom_area(
    data = dmc_total_hist,
    aes(x = year, y = DMC_Gt, fill = mat_group),
    position = "stack", alpha = 0.5, colour = NA
  ) +
  geom_line(data = dmc_total_hist_sum, aes(x = year, y = DMC_Gt), colour = "black", linewidth = HIST_LW) +
  # Fixed label spots and angles (from the hand-edited SVG)
  geom_text(
    data = dmc_stack_labels |>
      dplyr::select(mat_group, label) |>
      dplyr::inner_join(
        tibble::tribble(
          ~label, ~x, ~y, ~angle,
          "Non-metallic minerals", 2002.5, 6.7, 0,
          "Biomass", 2004.9, 37.4, 25,
          "Fossil fuels", 2007.8, 59.2, 33,
          "Metal ores", 1997.5, 64.5, 30.5
        ),
        by = "label"
      ),
    aes(x = x, y = y, label = label, colour = mat_group, angle = atan(ANGLE_ADJ[4] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, hjust = 0.5, vjust = 0.5, fontface = "bold", show.legend = FALSE
  ) +
  annotate("segment", x = 2000.5, y = 63.5, xend = 2005, yend = 65, colour = PALETTE_MATERIAL_GROUPS[["Metal ores"]], alpha = 0.5, linewidth = 0.18) +
  geom_ribbon(data = dmc_env, aes(x = year, ymin = p25, ymax = p75), fill = "grey60", alpha = RIBBON_ALPHA_IQR) +
  geom_line(
    data = dmc_env |> filter(year >= HIST_END),
    aes(x = year, y = p50),
    colour = "black",
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  # Mean PROJ_END composition by material (SECTION F3)
  geom_rect(
    data = bar_g,
    aes(xmin = x0, xmax = x0 + SIDE_BAR_W, ymin = ymin, ymax = ymax, fill = mat_group),
    alpha = 0.5, colour = "black", linewidth = 0.15
  ) +
  geom_text(
    data = bar_g |> filter(share >= 0.05),
    aes(
      x = x0 + SIDE_BAR_W + 0.3, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = mat_group,
      hjust = ifelse(ymax == max(ymax), 0, 0.5) # top segment: label starts at its middle (clear of the label below)
    ),
    angle = 90, vjust = 1, size = LABEL_SZ # rotated, reading upward, right of the bar
  ) +
  # HIST_END shares on the historical stack (no bar)
  geom_text(
    data = hist_lab_g |> filter(share >= 0.05),
    aes(x = HIST_LABEL_X, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = mat_group),
    hjust = 0, vjust = 0.5, size = LABEL_SZ # horizontal: rotated labels overlapped on thin bands
  ) +
  present_line +
  x_sc +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), breaks = seq(0, 300, 50), labels = function(x) {
    ifelse(x %% 100 == 0, x, "")
  }) +
  co +
  scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  panel_tag("g") +
  labs(x = NULL, y = "Material consumption (Gt)", title = "Total material consumption") +
  theme_pb_large() +
  FONT_BUMP


## Panel (h) — Total in-use stock ----------------------------------------------

p8 <- ggplot() +
  geom_area(
    data = stock_total_hist,
    aes(x = year, y = stock_Gt, fill = end_use_label),
    position = "stack", alpha = 0.5, colour = NA
  ) +
  geom_line(data = stock_total_hist_sum, aes(x = year, y = stock_Gt), colour = "black", linewidth = HIST_LW) +
  # Fixed label spots and angles (from the hand-edited SVG)
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Civil infrastructure", 2004.8, 0.115, 0,
      "Buildings", 2014.3, 0.752, 23
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = atan(ANGLE_ADJ[4] * tan(angle * pi / 180)) * 180 / pi),
    size = LABEL_SZ, hjust = 0.5, vjust = 0.5, fontface = "bold", show.legend = FALSE
  ) +
  geom_ribbon(data = stock_env, aes(x = year, ymin = p25, ymax = p75), fill = "grey60", alpha = RIBBON_ALPHA_IQR) +
  geom_line(
    data = stock_env |> filter(year >= HIST_END),
    aes(x = year, y = p50),
    colour = "black",
    linewidth = PROJ_LW,
    linetype = "dashed"
  ) +
  # Mean PROJ_END composition by end use (SECTION F3)
  geom_rect(
    data = bar_h,
    aes(xmin = x0, xmax = x0 + SIDE_BAR_W, ymin = ymin, ymax = ymax, fill = end_use_label),
    alpha = 0.5, colour = "black", linewidth = 0.15
  ) +
  geom_text(
    data = bar_h |> filter(share >= 0.05),
    aes(x = x0 + SIDE_BAR_W + 0.3, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = end_use_label),
    angle = 90, hjust = 0.5, vjust = 1, size = LABEL_SZ # rotated, reading upward, right of the bar
  ) +
  # HIST_END shares on the historical stack (no bar)
  geom_text(
    data = hist_lab_h |> filter(share >= 0.05),
    aes(x = HIST_LABEL_X, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = end_use_label),
    hjust = 0, vjust = 0.5, size = LABEL_SZ # horizontal: rotated labels overlapped on thin bands
  ) +
  present_line +
  x_sc +
  y_sc +
  co +
  scale_fill_manual(values = PALETTE_ENDUSE, guide = "none") +
  scale_colour_manual(values = PALETTE_ENDUSE, guide = "none") +
  panel_tag("h") +
  labs(x = "", y = "In-use stock ('000 Gt)", title = "Total stock") +
  theme_pb_large() +
  FONT_BUMP


# ── SECTION H: Assemble and save --------------------------------------------

cat("H: Assembling figure\n")

# No x axis title (some panels carried an empty one that took a line) and small
# top/bottom margins: the height goes to the panels
fig <- wrap_plots(p1, p2, p3_gdp, p5, p4, p6, p7, p8, ncol = 2, heights = ROW_H_CM) &
  theme(
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    axis.title.x = element_blank(),
    plot.margin = margin(3, 16, 3, 5.5) # right: room for the g/h composition-bar labels
  )

ggsave("Figures/Fig2 - Assumptions.png", fig, units = "cm", dpi = 600, width = FIG_W_CM, height = FIG_H_CM)
ggsave("Figures/SVG/Fig2 - Assumptions.svg", fig, units = "cm", width = FIG_W_CM, height = FIG_H_CM)
group_svg_layers("Figures/SVG/Fig2 - Assumptions.svg")

cat("  Saved: Figures/Fig2 - Assumptions.png\n")

# Per-person copy of panel c (biomass in tons per person)
dir.create("Figures/Exploratory/", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Exploratory/Fig2c_Biomass_perCapita.png", p3, units = "cm", dpi = 600, width = 8.7, height = 8.7)


## Save figure data, one file per panel ----------------------------------------
## series = historical | projection (MC envelope) | range_2060 | near_median_2060 (series name kept; now the mean of the per-run shares over all runs)

dir.create("Figures/RawData/", showWarnings = FALSE, recursive = TRUE)

readr::write_csv(
  dplyr::bind_rows(pop_hist |> dplyr::mutate(series = "historical"), pop_env |> dplyr::mutate(series = "projection")),
  "Figures/RawData/fig2a.csv"
)
readr::write_csv(
  dplyr::bind_rows(gdp_cap_hist |> dplyr::mutate(series = "historical"), gdpcap_env |> dplyr::mutate(series = "projection")),
  "Figures/RawData/fig2b.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    biomass_hist |> dplyr::mutate(series = "historical"),
    biomass_env_gdp |> dplyr::mutate(series = "projection"),
    bio_range_gdp |> dplyr::mutate(series = "range_2060")
  ),
  "Figures/RawData/fig2c.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    fossil_hist |> dplyr::mutate(series = "historical"),
    fossil_env |> dplyr::mutate(series = "projection"),
    fossil_range |> dplyr::mutate(series = "range_2060")
  ),
  "Figures/RawData/fig2d.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    metal_hist_eu |> dplyr::mutate(series = "historical"),
    power_hist_metal |> dplyr::mutate(series = "historical"),
    metal_env |> dplyr::mutate(series = "projection"),
    metal_range |> dplyr::mutate(series = "range_2060")
  ),
  "Figures/RawData/fig2e.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    nonmet_hist_eu |> dplyr::mutate(series = "historical"),
    power_hist_nonmet |> dplyr::mutate(series = "historical"),
    nonmet_env |> dplyr::mutate(series = "projection"),
    nonmet_range |> dplyr::mutate(series = "range_2060")
  ),
  "Figures/RawData/fig2f.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    dmc_total_hist |> dplyr::mutate(series = "historical"),
    dmc_env |> dplyr::mutate(series = "projection"),
    bar_g |> dplyr::mutate(series = "near_median_2060")
  ),
  "Figures/RawData/fig2g.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    stock_total_hist |> dplyr::mutate(series = "historical"),
    stock_env |> dplyr::mutate(series = "projection"),
    bar_h |> dplyr::mutate(series = "near_median_2060")
  ),
  "Figures/RawData/fig2h.csv"
)
cat("  Saved: Figures/RawData/fig2{a..h}.csv\n")

# EoF
