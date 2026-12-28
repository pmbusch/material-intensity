## =============================================================================
## AssumptionsSpaghetti.R  -> Figures/Other/Assumptions_Spaghetti.png
## Figure 2 layout (eight panels, same order and letters) with every MC run drawn
## as a line instead of the Min-Max / P25-P75 bands:
##   grey  = all runs
##   green = low material growth: bottom LOW_SHARE of total material growth
##           2024-FORECAST_END (mf_total_cagr, as in Figures 3 and 5)
##   dashed = median of all runs, in the line's Figure 2 colour
## Historical lines as in Figure 2. Every run starts from the HIST_END historical
## value (Figure 2 SECTION F2), so projections fan out from where history ends.
## Panels g/h: the side bar is the mean 2060 composition of the low-growth runs,
## stacked to their median total (Figure 2 uses near-median runs instead).
## Metal ores in panels d/g exclude gold, as in Figure 2; mf_total_cagr includes it.
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")
library(patchwork)

pb_set_geom_defaults("largeFont")

cat("=== Assumptions spaghetti ===\n\n")

# Constants --------

HIST_END <- 2024L
PROJ_END <- FORECAST_END
FIG_VARIANT_ID <- "window_2024_2060"
LOW_SHARE <- 0.10 # low-growth set: bottom 10% of runs

LOW_COLOR <- "#2d7d46" # same green as SSP_COLORS["SSP1"]
ALL_COLOR <- "grey65"
ALL_LW <- 0.1
LOW_LW <- 0.1
ALL_ALPHA <- 0.45
LOW_ALPHA <- 0.45
POP_COLOR <- "#1F618D"
GDPCAP_COLOR <- "#117A65"
HIST_LW <- 0.65
MED_LW <- 0.45

LABEL_SZ <- pb_annot_size("largeFont", 8)
TAG_SZ <- pb_annot_size("largeFont", 11.2)
FONT_BUMP <- theme(
  axis.text = element_text(size = 9),
  axis.title = element_text(size = 9.5),
  plot.title = element_text(size = 11.5)
)

STACK_LABEL_YEAR <- 2005L
SIDE_BAR_W <- 1.35
HIST_LABEL_X <- HIST_END + 0.8

BIOMASS_CATS <- c("Crops", "Crop Residues", "Grazed biomass and fodder crops", "Wood", "Other biomass")
BIOMASS_CATS_NAMED <- c("Crops", "Crop Residues", "Grazed biomass and fodder crops", "Wood")
FOSSIL_CATS <- c("Coal", "Natural Gas", "Petroleum", "Other fossil fuels")
FOSSIL_CATS_NAMED <- c("Coal", "Natural Gas", "Petroleum")
STOCK_ENDUSE_HIST <- c("buildings", "civil_infrastructure", "machinery", "short_lived")
METAL_CATS <- c("Ferrous ores", "Non-ferrous ores")
NONMET_CATS <- c(
  "Non-metallic minerals - construction dominant",
  "Non-metallic minerals - industrial or agricultural dominant"
)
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
# MC end-use keys -> Figure 2 display labels (so each run meets its historical line)
MC_KEY_LABELS <- c("Residential" = "Residential Bldg", "Non-residential" = "Non-residential Bldg", "Civil engineering" = "Civil eng.")

x_sc <- scale_x_continuous(breaks = seq(1970, PROJ_END, 10), labels = function(x) ifelse(x %in% seq(1970, 2050, 20), x, ""))
y_sc <- scale_y_continuous(expand = expansion(mult = c(0, 0.05)))
co <- coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, NA), clip = "off", expand = FALSE)
present_line <- geom_vline(xintercept = HIST_END, colour = "grey45", linewidth = 0.3, linetype = "dotted")


# Low-growth runs --------

growth <- arrow::read_parquet("Results/MC/mc_decoupling.parquet") |>
  filter(variant_id == FIG_VARIANT_ID, material_group == "Total") |>
  transmute(run_id, mat_cagr = mf_total_cagr) |>
  tidyr::drop_na(mat_cagr) |>
  mutate(low = mat_cagr <= quantile(mat_cagr, LOW_SHARE))
low_runs <- growth$run_id[growth$low]
cat(
  "  Runs:", nrow(growth), "| low-growth:", length(low_runs),
  "| CAGR threshold:", round(max(growth$mat_cagr[growth$low]) * 100, 2), "%/yr\n"
)


# Load historical data --------

pop_world_hist <- read_csv("Parameters/UN-Population/population_world_historical.csv", show_col_types = FALSE)
gdp_world_hist <- read_csv("Parameters/Worldbank-GDP/gdp_world.csv", show_col_types = FALSE)
pop_region_hist <- read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE)
gdp_region_hist <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE)
ssp_drivers <- read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)
dmc_hist <- read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE)
stock_hist_raw <- read_csv("Parameters/Intermediate/stock_trajectory_1970_2024.csv", show_col_types = FALSE)
stock_subenduse_hist <- read_csv("Parameters/Intermediate/stock_trajectory_subenduse.csv", show_col_types = FALSE)
hist_flows_model <- read_csv("Results/MC/hist_flows_model_basis.csv", show_col_types = FALSE)


# Load MC results --------

results <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  filter(material_group != "metal_gold") |> # gold ore (a flow) is not shown, as in Figure 2
  mutate(
    material_group = ifelse(material_group %in% !!unname(METAL_KEYS), "metal_ores", material_group),
    material_key = ifelse(startsWith(material_key, "Power: "), "Power sector", material_key)
  ) |>
  group_by(run_id, material_group, material_key, year) |>
  summarise(in_use_stock_Mt = sum(in_use_stock_Mt, na.rm = TRUE), primary_consumption_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  collect() |>
  mutate(material_key = coalesce(unname(MC_KEY_LABELS[material_key]), material_key))
cat("  Runs:", n_distinct(results$run_id), "| Years:", paste(range(results$year), collapse = "-"), "\n")

run_ssp <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  collect()


# Per-run world GDP and population from the continuous SSP blend --------
# Same reconstruction as Figure 2 - Assumptions.R, SECTION C2

gdp_2024_region <- gdp_region_hist |>
  filter(year == HIST_END) |>
  rename(region = Region, gdp_2024 = GDP_PPP2021USD) |>
  dplyr::select(region, gdp_2024)
pop_2024_region <- pop_region_hist |>
  filter(year == HIST_END) |>
  rename(region = Region, pop_2024 = population) |>
  dplyr::select(region, pop_2024)

pop_idx_region <- ssp_drivers |>
  filter(variable == "Population", year >= HIST_END, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, pop_idx = index)
gdppc_idx_region <- ssp_drivers |>
  filter(variable == "GDP|PPP [per capita]", year >= HIST_END, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, gdppc_idx = index)

pop_idx_blend <- run_ssp |>
  left_join(pop_idx_region |> rename(ssp_lo = scenario), by = "ssp_lo", relationship = "many-to-many") |>
  left_join(pop_idx_region |> rename(ssp_hi = scenario, pop_idx_hi = pop_idx), by = c("ssp_hi", "region", "year")) |>
  mutate(pop_idx_blend = ssp_share_lo * pop_idx + (1 - ssp_share_lo) * pop_idx_hi) |>
  dplyr::select(run_id, region, year, pop_idx_blend)
gdppc_idx_blend <- run_ssp |>
  left_join(gdppc_idx_region |> rename(ssp_lo = scenario), by = "ssp_lo", relationship = "many-to-many") |>
  left_join(gdppc_idx_region |> rename(ssp_hi = scenario, gdppc_idx_hi = gdppc_idx), by = c("ssp_hi", "region", "year")) |>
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


# Historical M/G and S/G by sub-material / end-use --------

biomass_hist <- dmc_hist |>
  filter(material_category %in% c(BIOMASS_CATS_NAMED, "Wild catch and harvest", "Non-wild animal products", "Products mainly from biomass nec.")) |>
  mutate(material_category = if_else(material_category %in% BIOMASS_CATS_NAMED, material_category, "Other biomass")) |>
  group_by(year, material_category) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  mutate(mg = DMC_Mt * 1e9 / GDP_PPP2021USD)

fossil_hist <- dmc_hist |>
  filter(
    material_category %in%
      c(FOSSIL_CATS_NAMED, "Oil shale and tar sands", "Refined fossil fuels mainly for fuel e.g. LPG gasoline diesel", "Other products mainly from fossil fuels e.g. plastics")
  ) |>
  mutate(material_category = if_else(material_category %in% FOSSIL_CATS_NAMED, material_category, "Other fossil fuels")) |>
  group_by(year, material_category) |>
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD), year <= HIST_END) |>
  mutate(mg = DMC_Mt * 1e9 / GDP_PPP2021USD)

# Power sector history: EIA capacity x model intensities, as Figure 2 SECTION D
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
POWER_MATERIAL_LABEL <- c(setNames(names(METAL_KEYS), METAL_KEYS), "nonmetallic_minerals" = "Non-metallic minerals")
power_hist_region <- power_units_hist |>
  inner_join(read_csv("Parameters/Simulation/power_material_intensity.csv", show_col_types = FALSE), by = "unit_key", relationship = "many-to-many") |>
  mutate(material = unname(POWER_MATERIAL_LABEL[material_group])) |>
  group_by(Region = region, material, year) |>
  summarise(power_Mt = sum(units * t_per_unit) / 1e6, .groups = "drop")

stock_subenduse_hist <- stock_subenduse_hist |>
  left_join(power_hist_region |> mutate(sub_use = POWER_CARVEOUT_SUB_USE), by = c("Region", "material", "sub_use", "year")) |>
  mutate(stock_Mt = stock_Mt - coalesce(power_Mt, 0)) |>
  dplyr::select(-power_Mt)

power_hist_mg <- power_hist_region |>
  mutate(is_metal = material != "Non-metallic minerals") |>
  group_by(year, is_metal) |>
  summarise(stock_Mt = sum(power_Mt), .groups = "drop") |>
  left_join(gdp_world_hist, by = "year") |>
  filter(!is.na(GDP_PPP2021USD)) |>
  mutate(end_use_label = "Power sector", mg = stock_Mt * 1e9 / GDP_PPP2021USD)

# EIA starts in 1980: extended back to 1970 with the 1980-1990 slope, as Figure 2
power_slope <- power_hist_mg |>
  group_by(is_metal) |>
  summarise(mg_1980 = mg[year == 1980L], slope = (mg[year == 1990L] - mg[year == 1980L]) / 10, .groups = "drop")
power_hist_mg <- bind_rows(
  power_slope |>
    tidyr::crossing(year = seq(1970L, 1979L)) |>
    transmute(year, is_metal, end_use_label = "Power sector", mg = pmax(0, mg_1980 - slope * (1980L - year))),
  power_hist_mg
) |>
  arrange(is_metal, year)
power_hist_metal <- power_hist_mg |> filter(is_metal)
power_hist_nonmet <- power_hist_mg |> filter(!is_metal)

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

pop_hist <- pop_world_hist |> filter(year <= HIST_END) |> mutate(v = population / 1e9)
gdp_cap_hist <- gdp_world_hist |>
  left_join(pop_world_hist, by = "year") |>
  filter(year <= HIST_END) |>
  mutate(v = GDP_PPP2021USD / population / 1e3)


# Historical stacks for panels g/h --------

dmc_total_hist <- dmc_hist |>
  mutate(
    mat_group = case_when(
      material_category %in% BIOMASS_CATS ~ "Biomass",
      material_category %in% FOSSIL_CATS ~ "Fossil fuels",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(mat_group), year <= HIST_END) |>
  group_by(year, mat_group) |>
  summarise(DMC_Gt = sum(DMC_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  # Metals/minerals: historical primary on the model basis, as Figure 2 SECTION F
  bind_rows(
    hist_flows_model |>
      filter(year <= HIST_END) |>
      mutate(mat_group = if_else(material == "Non-metallic minerals", "Non-metallic minerals", "Metal ores")) |>
      group_by(year, mat_group) |>
      summarise(DMC_Gt = sum(primary_Mt, na.rm = TRUE) / 1e3, .groups = "drop")
  )
mat_order <- dmc_total_hist |>
  group_by(mat_group) |>
  summarise(total = sum(DMC_Gt), .groups = "drop") |>
  arrange(total) |>
  pull(mat_group)
dmc_total_hist <- dmc_total_hist |> mutate(mat_group = factor(mat_group, levels = mat_order))
dmc_total_hist_sum <- dmc_total_hist |> group_by(year) |> summarise(DMC_Gt = sum(DMC_Gt), .groups = "drop")

stock_total_hist <- stock_hist_raw |>
  filter(material %in% c("Metal ores", "Non-metallic minerals"), end_use %in% STOCK_ENDUSE_HIST) |>
  mutate(end_use_label = ENDUSE_LABELS[end_use]) |>
  group_by(year, end_use_label) |>
  summarise(stock_Gt = sum(stock_Mt, na.rm = TRUE) / 1e6, .groups = "drop") |>
  filter(year <= HIST_END)
enduse_order <- stock_total_hist |>
  group_by(end_use_label) |>
  summarise(total = sum(stock_Gt), .groups = "drop") |>
  arrange(total) |>
  pull(end_use_label)
stock_total_hist <- stock_total_hist |> mutate(end_use_label = factor(end_use_label, levels = enduse_order))
stock_total_hist_sum <- stock_total_hist |> group_by(year) |> summarise(stock_Gt = sum(stock_Gt), .groups = "drop")


# Run-level spaghetti data, one long table --------
# panel = Figure 2 panel letter; line = sub-material / end use within the panel

spag <- bind_rows(
  world_pop_by_run |> filter(year > HIST_END) |> transmute(panel = "a", line = "Population", run_id, year, v = world_pop / 1e9),
  world_pop_by_run |>
    filter(year > HIST_END) |>
    left_join(world_gdp_by_run, by = c("run_id", "year")) |>
    transmute(panel = "b", line = "GDP per capita", run_id, year, v = world_gdp / world_pop / 1e3),
  results |>
    filter(material_group == "biomass", material_key %in% BIOMASS_CATS) |>
    group_by(run_id, line = material_key, year) |>
    summarise(M_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
    left_join(world_gdp_by_run, by = c("run_id", "year")) |>
    transmute(panel = "c", line, run_id, year, v = M_Mt * 1e9 / world_gdp),
  results |>
    filter(material_group == "metal_ores") |>
    group_by(run_id, line = material_key, year) |>
    summarise(S_Mt = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop") |>
    left_join(world_gdp_by_run, by = c("run_id", "year")) |>
    transmute(panel = "d", line, run_id, year, v = S_Mt * 1e9 / world_gdp),
  results |>
    filter(material_group == "fossil_fuels", material_key %in% FOSSIL_CATS) |>
    group_by(run_id, line = material_key, year) |>
    summarise(M_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
    left_join(world_gdp_by_run, by = c("run_id", "year")) |>
    transmute(panel = "e", line, run_id, year, v = M_Mt * 1e9 / world_gdp),
  results |>
    filter(material_group == "nonmetallic_minerals") |>
    group_by(run_id, line = material_key, year) |>
    summarise(S_Mt = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop") |>
    left_join(world_gdp_by_run, by = c("run_id", "year")) |>
    transmute(panel = "f", line, run_id, year, v = S_Mt * 1e9 / world_gdp),
  results |>
    group_by(run_id, year) |>
    summarise(v = sum(primary_consumption_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
    mutate(panel = "g", line = "Total"),
  results |>
    filter(material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
    group_by(run_id, year) |>
    summarise(v = sum(in_use_stock_Mt, na.rm = TRUE) / 1e6, .groups = "drop") |>
    mutate(panel = "h", line = "Total")
)

# HIST_END anchor of each panel x line: every run starts at the historical value
anchors <- bind_rows(
  pop_hist |> filter(year == HIST_END) |> transmute(panel = "a", line = "Population", v),
  gdp_cap_hist |> filter(year == HIST_END) |> transmute(panel = "b", line = "GDP per capita", v),
  biomass_hist |> filter(year == HIST_END) |> transmute(panel = "c", line = material_category, v = mg),
  metal_hist_eu |> filter(year == HIST_END) |> transmute(panel = "d", line = end_use_label, v = mg),
  power_hist_metal |> filter(year == HIST_END) |> transmute(panel = "d", line = end_use_label, v = mg),
  fossil_hist |> filter(year == HIST_END) |> transmute(panel = "e", line = material_category, v = mg),
  nonmet_hist_eu |> filter(year == HIST_END) |> transmute(panel = "f", line = end_use_label, v = mg),
  power_hist_nonmet |> filter(year == HIST_END) |> transmute(panel = "f", line = end_use_label, v = mg),
  dmc_total_hist_sum |> filter(year == HIST_END) |> transmute(panel = "g", line = "Total", v = DMC_Gt),
  stock_total_hist_sum |> filter(year == HIST_END) |> transmute(panel = "h", line = "Total", v = stock_Gt)
)
spag <- bind_rows(
  spag,
  spag |>
    distinct(panel, line, run_id) |>
    inner_join(anchors, by = c("panel", "line")) |>
    mutate(year = HIST_END)
) |>
  arrange(panel, line, run_id, year) |>
  mutate(group_id = paste(line, run_id))
stopifnot(nrow(anti_join(spag |> distinct(panel, line), anchors, by = c("panel", "line"))) == 0)

spag_med <- spag |>
  group_by(panel, line, year) |>
  summarise(v = median(v), .groups = "drop")

# Spaghetti layers per panel: all runs, low-growth runs, white casing for the median
spag_layers <- list()
for (p in unique(spag$panel)) {
  d <- spag |> filter(panel == p)
  spag_layers[[p]] <- list(
    geom_line(data = d |> filter(!run_id %in% low_runs), aes(x = year, y = v, group = group_id), colour = ALL_COLOR, linewidth = ALL_LW, alpha = ALL_ALPHA),
    geom_line(data = d |> filter(run_id %in% low_runs), aes(x = year, y = v, group = group_id), colour = LOW_COLOR, linewidth = LOW_LW, alpha = LOW_ALPHA),
    # casing starts once runs have spread, or it cuts a gap right after HIST_END
    geom_line(data = spag_med |> filter(panel == p, year >= HIST_END + 8L), aes(x = year, y = v, group = line), colour = "white", linewidth = MED_LW + 0.35)
  )
}
med_a_h <- spag_med |> filter(panel %in% c("g", "h"))

panel_max <- spag |> group_by(panel) |> summarise(v_max = max(v), .groups = "drop")
print(as.data.frame(panel_max))


# Low-growth composition bars for panels g/h --------
# Mean 2060 composition of the low-growth runs, stacked to their median total,
# in the same order as the historical areas

run_total_g <- results |>
  filter(year == PROJ_END, run_id %in% low_runs) |>
  group_by(run_id) |>
  summarise(v = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
bar_g <- results |>
  filter(year == PROJ_END, run_id %in% low_runs) |>
  mutate(
    mat_group = case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group == "metal_ores" ~ "Metal ores",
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
  arrange(year, desc(mat_group)) |>
  group_by(year) |>
  mutate(ymax = cumsum(v), ymin = dplyr::lag(ymax, default = 0), share = v / sum(v)) |>
  ungroup() |>
  mutate(x0 = PROJ_END + 1)

run_total_h <- results |>
  filter(year == PROJ_END, run_id %in% low_runs, material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  group_by(run_id) |>
  summarise(v = sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop")
bar_h <- results |>
  filter(year == PROJ_END, run_id %in% low_runs, material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  mutate(
    end_use_label = case_when(
      material_key %in% c("Residential Bldg", "Non-residential Bldg") ~ "Buildings",
      material_key %in% c("Roads", "Civil eng.") ~ "Civil infrastructure",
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
  mutate(end_use_label = factor(end_use_label, levels = c("Power sector", enduse_order))) |>
  arrange(year, desc(end_use_label)) |>
  group_by(year) |>
  mutate(ymax = cumsum(v), ymin = dplyr::lag(ymax, default = 0), share = v / sum(v)) |>
  ungroup() |>
  mutate(x0 = PROJ_END + 1)
stopifnot(!anyNA(bar_g$mat_group), !anyNA(bar_h$end_use_label))

hist_lab_g <- dmc_total_hist |>
  filter(year == HIST_END) |>
  arrange(desc(mat_group)) |>
  mutate(ymax = cumsum(DMC_Gt), ymin = dplyr::lag(ymax, default = 0), share = DMC_Gt / sum(DMC_Gt))
hist_lab_h <- stock_total_hist |>
  filter(year == HIST_END) |>
  arrange(desc(end_use_label)) |>
  mutate(ymax = cumsum(stock_Gt), ymin = dplyr::lag(ymax, default = 0), share = stock_Gt / sum(stock_Gt))


# Panel (a): population --------

p1 <- ggplot() +
  spag_layers$a +
  geom_line(data = pop_hist, aes(x = year, y = v), colour = POP_COLOR, linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "a"), aes(x = year, y = v), colour = POP_COLOR, linewidth = MED_LW, linetype = "dashed") +
  # Key, upper-left above the historical line
  annotate("segment", x = 1974, xend = 1982, y = 9.6, yend = 9.6, colour = ALL_COLOR, linewidth = 0.6) +
  annotate("segment", x = 1974, xend = 1982, y = 8.8, yend = 8.8, colour = LOW_COLOR, linewidth = 0.6) +
  annotate("segment", x = 1974, xend = 1982, y = 8, yend = 8, colour = "grey30", linewidth = MED_LW, linetype = "dashed") +
  annotate("text", x = 1983.5, y = 9.6, label = paste0("All runs (", scales::comma(nrow(growth)), ")"), hjust = 0, size = LABEL_SZ, colour = "grey30") +
  annotate("text", x = 1983.5, y = 8.8, label = paste0("Low material growth (", length(low_runs), ")"), hjust = 0, size = LABEL_SZ, colour = LOW_COLOR) +
  annotate("text", x = 1983.5, y = 8, label = "Median of all runs", hjust = 0, size = LABEL_SZ, colour = "grey30") +
  present_line +
  x_sc +
  y_sc +
  co +
  annotate("text", x = -Inf, y = Inf, label = "a", hjust = -0.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = NULL, y = "Population (billion)", title = "Population") +
  theme_pb_large() +
  FONT_BUMP


# Panel (b): GDP per capita --------

p2 <- ggplot() +
  spag_layers$b +
  geom_line(data = gdp_cap_hist, aes(x = year, y = v), colour = GDPCAP_COLOR, linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "b"), aes(x = year, y = v), colour = GDPCAP_COLOR, linewidth = MED_LW, linetype = "dashed") +
  present_line +
  x_sc +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), breaks = seq(0, 100, 5), labels = function(x) ifelse(x %% 10 == 0, x, "")) +
  co +
  annotate("text", x = -Inf, y = Inf, label = "b", hjust = -0.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = NULL, y = "GDP per capita ('000 $/p)", title = "GDP per capita") +
  theme_pb_large() +
  FONT_BUMP


# Panel (c): M/G biomass --------

p3 <- ggplot() +
  spag_layers$c +
  geom_line(data = biomass_hist, aes(x = year, y = mg, colour = material_category), linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "c"), aes(x = year, y = v, colour = line), linewidth = MED_LW, linetype = "dashed") +
  geom_text(
    data = tibble::tribble(
      ~line, ~lab, ~x, ~y, ~angle,
      "Grazed biomass and fodder crops", "Grazed biomass", 1982, 0.141, -50,
      "Crops", "Crops", 1979, 0.105, -9,
      "Crop Residues", "Crop Residues", 1985, 0.081, -12,
      "Wood", "Wood", 1982.5, 0.050, -15,
      "Other biomass", "Other biomass", 1985, 0.010, 0
    ),
    aes(x = x, y = y, colour = line, label = lab, angle = angle),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.2, 0.025), labels = function(x) ifelse(abs(x / 0.05 - round(x / 0.05)) < 1e-9, x, "")) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.2), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_MATERIALS, guide = "none") +
  annotate("text", x = Inf, y = Inf, label = "c", hjust = 1.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = NULL, y = "Material consumption per GDP (kg/$)", title = "Biomass material flow intensity") +
  theme_pb_large() +
  FONT_BUMP


# Panel (e): M/G fossil fuels --------

p4 <- ggplot() +
  spag_layers$e +
  geom_line(data = fossil_hist, aes(x = year, y = mg, colour = material_category), linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "e"), aes(x = year, y = v, colour = line), linewidth = MED_LW, linetype = "dashed") +
  geom_text(
    data = tibble::tribble(
      ~line, ~x, ~y, ~angle,
      "Coal", 1984, 0.090, 0,
      "Petroleum", 1987.4, 0.048, -17,
      "Natural Gas", 1982, 0.0268, 0,
      "Other fossil fuels", 1987, 0.0073, 0
    ),
    aes(x = x, y = y, colour = line, label = line, angle = angle),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.12, 0.02), labels = function(x) ifelse(abs(x / 0.04 - round(x / 0.04)) < 1e-9, x, "")) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.12), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_MATERIALS, guide = "none") +
  annotate("text", x = Inf, y = Inf, label = "e", hjust = 1.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = NULL, y = "Material consumption per GDP (kg/$)", title = "Fossil fuels material flow intensity") +
  theme_pb_large() +
  FONT_BUMP


# Panel (d): S/G metals by end-use --------

p5 <- ggplot() +
  spag_layers$d +
  geom_line(data = metal_hist_eu, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = power_hist_metal, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "d"), aes(x = year, y = v, colour = line), linewidth = MED_LW, linetype = "dashed") +
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Civil eng.", 1985, 0.0935, 0,
      "Residential Bldg", 1993, 0.0617, 0,
      "Machinery", 2014.5, 0.0490, 0,
      "Non-residential Bldg", 1998, 0.0341, -14,
      "Vehicles", 1978.5, 0.0323, 7.6,
      "Packaging", 1981.3, 0.0188, 0,
      "Durables", 1988.1, 0.0121, 0,
      "Power sector", 2010.9, 0.0113, 0
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = angle),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  geom_segment(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~xend, ~yend,
      "Packaging", 1977.4, 0.0142, 1981.9, 0.00045,
      "Power sector", 2010.6, 0.0082, 2013.9, 0.0028
    ),
    aes(x = x, y = y, xend = xend, yend = yend, colour = end_use_label),
    linewidth = 0.18, show.legend = FALSE
  ) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 0.15, 0.025), labels = function(x) {
    ifelse(abs(x / 0.05 - round(x / 0.05)) < 1e-9, ifelse(x == 0, "0", sprintf("%.2f", x)), "")
  }) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 0.15), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  annotate("text", x = Inf, y = Inf, label = "d", hjust = 1.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = "", y = "Metal stock per GDP (kg metal/$)", title = "Metals stock intensity") +
  theme_pb_large() +
  FONT_BUMP


# Panel (f): S/G non-metallic minerals by end-use --------

p6 <- ggplot() +
  spag_layers$f +
  geom_line(data = nonmet_hist_eu, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = power_hist_nonmet, aes(x = year, y = mg, colour = end_use_label), linewidth = HIST_LW) +
  geom_line(data = spag_med |> filter(panel == "f"), aes(x = year, y = v, colour = line), linewidth = MED_LW, linetype = "dashed") +
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Roads", 1993, 3.40, 0,
      "Residential Bldg", 1998.2, 1.72, 25,
      "Non-residential Bldg", 1987.9, 0.94, 19.3,
      "Civil eng.", 2015.6, 1.33, 22.8,
      "Vehicles", 1979, 0.24, 0,
      "Power sector", 2007.3, 0.21, 0
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = angle),
    size = LABEL_SZ, show.legend = FALSE
  ) +
  annotate("segment", x = 1980, y = 0.131, xend = 1982.3, yend = 0, colour = PALETTE_SUBENDUSE[["Vehicles"]], alpha = 0.5, linewidth = 0.18) +
  present_line +
  x_sc +
  scale_y_continuous(breaks = seq(0, 4, 0.5), labels = function(x) ifelse(x %% 1 == 0, x, "")) +
  coord_cartesian(xlim = c(1970, PROJ_END), ylim = c(0, 4), clip = "off", expand = FALSE) +
  scale_colour_manual(values = PALETTE_SUBENDUSE, guide = "none") +
  annotate("text", x = -Inf, y = Inf, label = "f", hjust = -0.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = "", y = "Stock per GDP (kg/$)", title = "Non-metallic minerals stock intensity") +
  theme_pb_large() +
  FONT_BUMP


# Panel (g): total material consumption --------

p7 <- ggplot() +
  geom_area(data = dmc_total_hist, aes(x = year, y = DMC_Gt, fill = mat_group), position = "stack", alpha = 0.5, colour = NA) +
  geom_line(data = dmc_total_hist_sum, aes(x = year, y = DMC_Gt), colour = "black", linewidth = HIST_LW) +
  geom_text(
    data = tibble::tribble(
      ~mat_group, ~x, ~y, ~angle,
      "Non-metallic minerals", 2002.5, 6.7, 0,
      "Biomass", 2004.9, 37.4, 25,
      "Fossil fuels", 2007.8, 59.2, 33,
      "Metal ores", 2000.5, 67.3, 30.5
    ),
    aes(x = x, y = y, label = mat_group, colour = mat_group, angle = angle),
    size = LABEL_SZ, fontface = "bold", show.legend = FALSE
  ) +
  annotate("segment", x = 2001.8, y = 64.7, xend = 2006.5, yend = 64.8, colour = PALETTE_MATERIAL_GROUPS[["Metal ores"]], alpha = 0.5, linewidth = 0.18) +
  spag_layers$g +
  geom_line(data = med_a_h |> filter(panel == "g"), aes(x = year, y = v), colour = "black", linewidth = MED_LW, linetype = "dashed") +
  geom_rect(data = bar_g, aes(xmin = x0, xmax = x0 + SIDE_BAR_W, ymin = ymin, ymax = ymax, fill = mat_group), alpha = 0.5, colour = "black", linewidth = 0.15) +
  geom_text(
    data = bar_g |> filter(share >= 0.05),
    aes(x = x0 + SIDE_BAR_W + 0.3, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = mat_group),
    hjust = 0, vjust = 0.5, size = LABEL_SZ
  ) +
  annotate("text", x = PROJ_END - 6, y = 40, label = paste0("Low-growth\nmix, ", PROJ_END), hjust = 1, lineheight = 0.9, size = LABEL_SZ, colour = LOW_COLOR) +
  annotate("segment", x = PROJ_END - 5.5, y = 40, xend = PROJ_END + 0.6, yend = 40, colour = LOW_COLOR, linewidth = 0.25, arrow = arrow(length = unit(0.1, "cm"), type = "closed")) +
  geom_text(
    data = hist_lab_g |> filter(share >= 0.05),
    aes(x = HIST_LABEL_X, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = mat_group),
    hjust = 0, vjust = 0.5, size = LABEL_SZ
  ) +
  present_line +
  x_sc +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), breaks = seq(0, 400, 50), labels = function(x) ifelse(x %% 100 == 0, x, "")) +
  co +
  scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  annotate("text", x = -Inf, y = Inf, label = "g", hjust = -0.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = NULL, y = "Material consumption (Gt)", title = "Total material consumption") +
  theme_pb_large() +
  FONT_BUMP


# Panel (h): total in-use stock --------

p8 <- ggplot() +
  geom_area(data = stock_total_hist, aes(x = year, y = stock_Gt, fill = end_use_label), position = "stack", alpha = 0.5, colour = NA) +
  geom_line(data = stock_total_hist_sum, aes(x = year, y = stock_Gt), colour = "black", linewidth = HIST_LW) +
  geom_text(
    data = tibble::tribble(
      ~end_use_label, ~x, ~y, ~angle,
      "Civil infrastructure", 2004.8, 0.115, 0,
      "Buildings", 2014.3, 0.752, 23
    ),
    aes(x = x, y = y, label = end_use_label, colour = end_use_label, angle = angle),
    size = LABEL_SZ, fontface = "bold", show.legend = FALSE
  ) +
  spag_layers$h +
  geom_line(data = med_a_h |> filter(panel == "h"), aes(x = year, y = v), colour = "black", linewidth = MED_LW, linetype = "dashed") +
  geom_rect(data = bar_h, aes(xmin = x0, xmax = x0 + SIDE_BAR_W, ymin = ymin, ymax = ymax, fill = end_use_label), alpha = 0.5, colour = "black", linewidth = 0.15) +
  geom_text(
    data = bar_h |> filter(share >= 0.05),
    aes(x = x0 + SIDE_BAR_W + 0.3, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = end_use_label),
    hjust = 0, vjust = 0.5, size = LABEL_SZ
  ) +
  annotate("text", x = PROJ_END - 6, y = 0.7, label = paste0("Low-growth\nmix, ", PROJ_END), hjust = 1, lineheight = 0.9, size = LABEL_SZ, colour = LOW_COLOR) +
  annotate("segment", x = PROJ_END - 5.5, y = 0.7, xend = PROJ_END + 0.6, yend = 0.7, colour = LOW_COLOR, linewidth = 0.25, arrow = arrow(length = unit(0.1, "cm"), type = "closed")) +
  geom_text(
    data = hist_lab_h |> filter(share >= 0.05),
    aes(x = HIST_LABEL_X, y = (ymin + ymax) / 2, label = scales::percent(share, accuracy = 1), colour = end_use_label),
    hjust = 0, vjust = 0.5, size = LABEL_SZ
  ) +
  present_line +
  x_sc +
  y_sc +
  co +
  scale_fill_manual(values = PALETTE_ENDUSE, guide = "none") +
  scale_colour_manual(values = PALETTE_ENDUSE, guide = "none") +
  annotate("text", x = -Inf, y = Inf, label = "h", hjust = -0.5, vjust = 1.5, fontface = "bold", size = TAG_SZ) +
  labs(x = "", y = "In-use stock ('000 Gt)", title = "Total stock") +
  theme_pb_large() +
  FONT_BUMP


# Assemble and save --------

fig <- wrap_plots(p1, p2, p3, p5, p4, p6, p7, p8, ncol = 2) &
  theme(
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.margin = margin(5.5, 16, 5.5, 5.5)
  )

ggsave("Figures/Other/Assumptions_Spaghetti.png", fig, units = "cm", dpi = 600, width = 8.7 * 2, height = 8.7 * 3, bg = "white")
ggsave("Figures/SVG/Other/Assumptions_Spaghetti.svg", fig, units = "cm", width = 8.7 * 2, height = 8.7 * 3, bg = "transparent")


# Save figure data --------

dir.create("Figures/Other/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(growth, "Figures/Other/RawData/Assumptions_Spaghetti_run_growth.csv")
readr::write_csv(spag_med, "Figures/Other/RawData/Assumptions_Spaghetti_median_all_runs.csv")
readr::write_csv(
  bind_rows(bar_g |> mutate(panel = "g", item = as.character(mat_group)), bar_h |> mutate(panel = "h", item = as.character(end_use_label))) |>
    dplyr::select(panel, item, share, ymin, ymax),
  "Figures/Other/RawData/Assumptions_Spaghetti_lowgrowth_composition.csv"
)

# Low-growth vs all runs, 2060, for the text
print(
  spag |>
    filter(year == PROJ_END, panel %in% c("a", "b", "g", "h")) |>
    mutate(low = run_id %in% low_runs) |>
    group_by(panel, low) |>
    summarise(p05 = quantile(v, 0.05), median = median(v), p95 = quantile(v, 0.95), .groups = "drop") |>
    as.data.frame()
)

# No group_svg_layers() here: over an hour with one SVG path per run x line

cat("  Saved: Figures/Other/Assumptions_Spaghetti.png (+ SVG)\n")

# EoF
