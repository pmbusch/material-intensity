## =============================================================================
## 03-RunSimulations.R
## Monte Carlo runner. Reads LHS draws, 2024 intensities and bounds from 01 + static
## data, rebuilds all trajectories upfront, runs N_RUNS simulations in parallel.
##
## Arguments (Rscript Scripts/04-Simulation/03-RunSimulations.R <matrix> <folder>):
##   1. input matrix of draws (default Parameters/Simulation/mc_input_matrix.csv)
##   2. output folder (default Results/MC)
## Every other runner (03b-RunGroupSimulations.R, 03c-RunRecoverySimulations.R)
## builds its own draws and calls this script with these two arguments, so there
## is one copy of the model. Optional column recovery_rate_forced (03c only): the
## 2060 recycling and downcycling rate of every region, replacing the sampled one
## (share_recovered_to_agg is then 1).
##
## Flow model:         biomass and fossil fuels, one equation: 2024 mass x
##                     population index x GDP-per-capita index x intensity index
##                     (FLOW_MATERIALS: crop residues follow crops, other fossil
##                     fuels follow petroleum); gold ore (metal_gold, fixed 2024
##                     intensity per GDP)
## Stock model (DSM):  metals (metal_fe, metal_cu, metal_al, metal_othernonfe)
##                     + nonmetallic_minerals
##                     8 sub_uses; intensity sampled at super_category level (4),
##                     applied proportionally across sub_uses; mean lifetime and
##                     Weibull shape sampled per sub_use (8 independent draws each).
##
## UNITS NOTE (important):
##   metals  -> base *_Mt columns (primary_consumption_Mt, secondary_supply_Mt,
##              new_additions_Mt, replacement_Mt, waste_Mt) are ORE-equivalent
##              (metal / grade); the matching *_Mt_pure columns are METAL mass.
##              Both forms are mass-consistent (base = pure / grade).
##   non-metals/biomass/fossil -> carrier == reported mass (no separate ore
##              stage, grade == 1), so *_Mt_pure mirrors the base columns.
##
## Output: <output folder>/mc_results.parquet
##   key: run_id, region, material_group, material_key, year
##   value: total_inflow_Mt, in_use_stock_Mt,
##          primary_consumption_Mt, secondary_supply_Mt,
##          new_additions_Mt, replacement_Mt, waste_Mt          (ore-equiv for metals)
##          primary_consumption_Mt_raw  (primary_consumption_Mt before the UNEP 2024 factor)
##          primary_consumption_Mt_pure, secondary_supply_Mt_pure,
##          new_additions_Mt_pure, replacement_Mt_pure, waste_Mt_pure (metal mass)
##          secondary_spilled_Mt        (recovered surplus: pool beyond what demand can absorb)
##          not_recovered_Mt, not_recovered_Mt_pureMetal (waste not recovered)
##            mass balance per region x year x material:
##            waste = not_recovered + secondary + secondary_spilled (allocate_eol)
##          run_neg_primary, run_total_spill_Mt  (per-run diagnostic flags)
##          ssp_lo, ssp_hi, ssp_share_lo, ssp_label
##            (SSP blend used for this run's population, GDP-percap, flow-
##             intensity bounds and power-sector bracket; ssp_label = SSP whose
##             world GDP/cap growth is closest to the run's target -- see STEP 4)
## Also: <output folder>/mc_ssp_assignment.csv (one row per run: target and
##   achieved world GDP/cap growth, world population growth, blend, label)
## Also: Parameters/Simulation/recycling_pool_weights.csv (2024 end-of-life outflow
##   by region x material group: weights to pool recycling / downcycling rates
##   over regions and metals in the figures, pool_recycling_rates())
##
## Paths: every sampled quantity (intensities, ore grades, recycling and
## downcycling rates) moves from its 2024 value to its endpoint at a constant
## annual rate (path_constant_rate(), Scripts/00-Functions/path_functions.R):
## by TARGET_YEAR, recycling rates by the sampled recyc_convergence_yr.
## Intensity endpoints are region-specific ratios to 2024:
## piecewise uniform around the region's central value (u < 0.5: between min and
## central; u > 0.5: between central and max; bounds from 01-Sampling.R), u
## shared by all regions. Biomass bounds are the change in use per person,
## divided here by the run's GDP-per-capita index of the region in FORECAST_END;
## "Other biomass" stays constant per person in FORECAST_END.
## Target-stock growth moves from the last observed rate, log(S_2024 / S_2023), to
## the model rate with weight 1 - exp(-(year - 2024) / STOCK_GROWTH_BLEND_YRS) on
## the model rate (00-Parameters.R): without it the first-year inflow jumps.
## Per-capita ceiling on construction stock (STOCK_PC_CAP_CONSTRUCTION, sampled,
## t per person), applied after the growth transition: per run x region, the stock of non-metallic minerals in the
## four construction sub_uses per person follows a saturation curve that starts
## at the region's 2024 value and flattens towards max(ceiling, the region's
## 2024 value) (saturate_to_ceiling()). The same yearly factor scales the
## buildings and civil stock of the metals.
## Output: <output folder>/cap_binding.csv (run_id, region, cap_draw, pc_2024,
##   pc_2060_uncapped, pc_2060_capped, f = factor in FORECAST_END)
## UNEP 2024 anchor: primary_consumption_Mt of each stock material is multiplied
## by one constant factor, UNEP 2024 DMC / 2024 primary on the model basis (world
## factor for the four metals, by region for non-metallic minerals)
## (STEP 4b) -> Parameters/Simulation/base_year_anchor.csv
## Also: <output folder>/hist_flows_model_basis.csv (history on the model basis)
## Also: <output folder>/mc_state_2024.csv (2024 state, the same in every run:
##   keys and columns of mc_results.parquet without run_id; base year of every
##   change, growth rate and decoupling window downstream)
##
## Power sector (inputs from 02-PowerSector.R; no new sampled parameters):
##   the run's coal/gas/oil draws -> fossil index -> bracketing scenarios of one
##   reference model (POWER_REFERENCE_MODEL, any SSP) -> capacity path (GW) per
##   region x tech;
##   batteries = BATTERY_GWH_PER_GW x (PV + wind) GW + EV pack kWh x BEV stock
##   (million vehicles; oil index among EV_REFERENCE_MODEL scenarios). One DSM per technology
##   (fixed lifetimes), materials = units x fixed t/unit, reported as 4 extra
##   end uses ("Power: ...") of the metal groups and nonmetallic_minerals,
##   pooled with the other end uses for recycling / downcycling. EV battery
##   material is added to the "Vehicles" end use instead (not power). The 2025
##   power-sector stock is carved out of the civil-engineering base stock
##   (EV battery part: vehicles).
##   Extra outputs (<output folder>): mc_power_capacity.csv, mc_power_materials.csv,
##   mc_power_run_link.csv (run fossil index), mc_power_run_brackets.csv
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")
source("Scripts/00-Functions/dsm_functions.R", encoding = "UTF-8")

library(furrr)
library(arrow)
library(future)

# Arguments: input matrix of draws and output folder (defaults = main run)
run_args <- commandArgs(TRUE)
MC_INPUT_MATRIX <- if (length(run_args) >= 1) run_args[1] else "Parameters/Simulation/mc_input_matrix.csv"
MC_OUT_DIR <- if (length(run_args) >= 2) run_args[2] else "Results/MC"
dir.create(MC_OUT_DIR, showWarnings = FALSE, recursive = TRUE)

cat("=== MC Runner | seed:", GLOBAL_SEED, "===\n")
cat("  Draws:", MC_INPUT_MATRIX, "| Output folder:", MC_OUT_DIR, "\n\n")

# -- Label maps ---------------------------------------------------------------
# Flow materials: reported material (UNEP category, or "Other ..." bucket of the
# minor categories) -> material group and the intensity it follows (mat_key)
FLOW_MATERIALS <- tibble::tribble(
  ~material_group , ~material_key                     , ~mat_key         ,
  "biomass"       , "Crops"                           , "crops"          ,
  "biomass"       , "Crop Residues"                   , "crops"          , # follows the crops intensity
  "biomass"       , "Grazed biomass and fodder crops" , "grazed_biomass" ,
  "biomass"       , "Wood"                            , "wood"           ,
  "biomass"       , "Other biomass"                   , "other_biomass"  ,
  "fossil_fuels"  , "Coal"                            , "coal"           ,
  "fossil_fuels"  , "Natural Gas"                     , "gas"            ,
  "fossil_fuels"  , "Petroleum"                       , "oil"            ,
  "fossil_fuels"  , "Other fossil fuels"              , "oil" # mostly oil shale and tar sands: follows the petroleum intensity
)

# sub_use raw key -> display label
SUB_USE_LABELS <- c(
  "residential" = "Residential",
  "non_residential" = "Non-residential",
  "roads" = "Roads",
  "civil_engineering" = "Civil engineering",
  "machinery_group" = "Machinery",
  "vehicles_group" = "Vehicles",
  "durables" = "Durables",
  "packaging" = "Packaging",
  setNames(POWER_LIFE_CLASSES$label, POWER_LIFE_CLASSES$sub_use) # "Power: ..." end uses
)

# sub_use -> mat_key (Excel super_category) whose stock intensity it follows
SUB_USE_MATKEY <- tibble::tibble(
  sub_use = c("residential", "non_residential", "roads", "civil_engineering", "durables", "packaging", "machinery_group", "vehicles_group"),
  mat_key = rep(c("buildings", "civil", "sl_products", "machinery"), each = 2)
)
# Draw column of a sampled intensity: intensity_<mat_key><suffix>_global
INTENSITY_COL_SUFFIX <- c(biomass = "", fossil_fuels = "", metal_ores = "_metalOres", nonmetallic_minerals = "_nonMetallic")


# =============================================================================
# STEP 1: Load LHS draws
# =============================================================================
cat("STEP 1: Load LHS draws\n")

mc_input_matrix <- readr::read_csv(MC_INPUT_MATRIX, show_col_types = FALSE)
N_RUNS <- nrow(mc_input_matrix)
cat("  Runs:", N_RUNS, "| Cols:", ncol(mc_input_matrix), "\n")

# Per-capita ceiling on construction stock (STOCK_PC_CAP_CONSTRUCTION): a matrix
# without its column runs with no ceiling (used to compare runs with / without it)
if (!"stock_pc_cap_construction" %in% names(mc_input_matrix)) {
  cat("  NOTE: no stock_pc_cap_construction column in the input matrix -> no per-capita ceiling on construction stock\n")
  mc_input_matrix$stock_pc_cap_construction <- NA_real_
}


# =============================================================================
# STEP 2: Read 2024 intensities, recycling anchors and ratio bounds
# =============================================================================
cat("\nSTEP 2: Read bounds\n")

# Recycling rates (collection/EOL fraction) per stock metal: Fe and other non-Fe
# Fe from Recycling_rate_Fe; Cu, Al and other non-Fe from their EOL-RR columns
# (read_recycling_now(), Scripts/00-Functions/recycling_functions.R: the same
# table the figures use)
recycling_now <- read_recycling_now(RECYCLING_FILE)
recycling_now_metal <- list(
  metal_fe = recycling_now |> dplyr::filter(material_group == "metal_fe") |> dplyr::select(region, rate_now),
  metal_cu = recycling_now |> dplyr::filter(material_group == "metal_cu") |> dplyr::select(region, rate_now),
  metal_al = recycling_now |> dplyr::filter(material_group == "metal_al") |> dplyr::select(region, rate_now),
  metal_othernonfe = recycling_now |> dplyr::filter(material_group == "metal_othernonfe") |> dplyr::select(region, rate_now)
)

# Downcycling (non-metallic minerals): one 2024 anchor per region, shared by the
# four giving/receiving sectors (residential, non-residential, civil engineering, roads)
downcycling_now <- recycling_now |> dplyr::filter(material_group == "nonmetallic_minerals") |> dplyr::select(region, rate_now)

# Weights to pool rates over regions and metals (pool_recycling_rates(), figures):
# 2024 end-of-life outflow of the base year by region x metal (metal mass); by
# region for non-metallic minerals (the four sectors that downcycle)
recycling_pool_weights <- readr::read_csv("Parameters/Intermediate/flow_trajectory_subenduse.csv", show_col_types = FALSE) |>
  dplyr::filter(
    year == 2024L,
    material %in% names(METAL_KEYS) |
      (material == "Non-metallic minerals" & sub_use %in% c("residential", "non_residential", "civil_engineering", "roads"))
  ) |>
  dplyr::mutate(material_group = dplyr::if_else(material %in% names(METAL_KEYS), unname(METAL_KEYS[material]), "nonmetallic_minerals")) |>
  dplyr::group_by(region = Region, material_group) |>
  dplyr::summarise(outflow_2024_Mt = sum(pmax(0, outflow_Mt), na.rm = TRUE), .groups = "drop")
readr::write_csv(recycling_pool_weights, "Parameters/Simulation/recycling_pool_weights.csv")

# Region-specific intensity ratio bounds (endpoint / 2024), built in 01-Sampling.R:
#   flows  -> per region x SSP (ScenarioMIP R10 bounds, GDP-weighted to model regions)
#   stocks -> per region, SSP-independent (Stock_Bounds sheet, End_use via classify_super)
flow_ratio_bounds <- readr::read_csv("Parameters/Simulation/flow_ratio_bounds.csv", show_col_types = FALSE)
stock_ratio_bounds <- readr::read_csv("Parameters/Simulation/stock_ratio_bounds.csv", show_col_types = FALSE)


# =============================================================================
# STEP 3: Static data (SSP drivers, GDP, UNEP anchors, age profiles)
# =============================================================================
cat("\nSTEP 3: Load static data\n")

DSM_START <- 2025L
YEARS_DSM <- seq(DSM_START, FORECAST_END)
N_YR <- length(YEARS_DSM)

ssp_drivers <- readr::read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)

pop_idx <- ssp_drivers |>
  filter(variable == "Population", year >= DSM_START, year <= FORECAST_END) |>
  dplyr::select(scenario, region, year, pop_index = index)
gdp_percap_idx <- ssp_drivers |>
  filter(variable == "GDP|PPP [per capita]", year >= DSM_START, year <= FORECAST_END) |>
  dplyr::select(scenario, region, year, gdp_percap_index = index)

gdp_base_vals <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  filter(year == 2024L) |>
  dplyr::select(region = Region, GDP_PPP2021USD)

# NOTE: gdp_full is consumed only to derive regions_vec / ssp_labels below.
# Kept minimal; drop entirely if those vectors are sourced elsewhere.
gdp_full <- ssp_drivers |>
  filter(variable == "GDP|PPP", year >= 2024L, year <= FORECAST_END) |>
  dplyr::select(scenario, region, year, gdp_index = index) |>
  left_join(gdp_base_vals, by = "region") |>
  mutate(gdp_billion_usd = GDP_PPP2021USD * gdp_index / 1e9)

unep_dmc <- readr::read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE)

# Collapse minor UNEP categories into "Other *" buckets; keep Crop Residues split out.
dict_mat <- readxl::read_excel("Inputs/Dict_Materials.xlsx", sheet = "Categories") %>%
  dplyr::select(Material_22, Material_group) |>
  rename(material_category = Material_22)
unep_dmc <- unep_dmc |>
  left_join(dict_mat) |>
  mutate(
    material_category = case_when(
      Material_group == "Biomass" & !material_category %in% FLOW_MATERIALS$material_key ~ "Other biomass",
      Material_group == "Fossil fuels" & !material_category %in% FLOW_MATERIALS$material_key ~ "Other fossil fuels",
      T ~ material_category
    )
  ) %>%
  group_by(Region, year, Material_group, material_category) %>%
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop")

# 2024 mass anchor of every flow material, per region (ie_key: its intensity in STEP 4)
anchor_year <- max(unep_dmc$year[unep_dmc$year <= 2024L])
flow_anchor <- unep_dmc |>
  filter(year == anchor_year) |>
  inner_join(FLOW_MATERIALS, by = c("material_category" = "material_key"), keep = TRUE) |>
  transmute(region = Region, material_group, mat_key, material_key, M_2024_Mt = DMC_Mt, ie_key = paste(region, material_group, mat_key))

# Gold ore: a flow with fixed 2024 world intensity per world GDP, regional 2024
# shares held (no stock, recycling or grade); 2024 gold ore DMC from the non-Fe split (01-PrepareData/07)
nonfe_split <- readr::read_csv("Parameters/MaterialFlows/nonfe_split_region.csv", show_col_types = FALSE)
m_2024_gold <- nonfe_split |>
  filter(nonfe_sub == "Gold", year == anchor_year) |>
  dplyr::select(region = Region, M_2024_Mt = DMC_Mt)

# 2024 stock baseline -> nested lookup [material][region][sub_use] = stock_Mt
stock_2024_raw <- readr::read_csv("Parameters/MISO-Stock/stock_2024_total.csv", show_col_types = FALSE) |>
  rename(region = Region)

# Power-sector carve-out (02-PowerSector.R): the 2025 generation + storage stock
# is removed from the civil-engineering base stock (EV batteries: vehicles) before the stock-per-GDP rule;
# its age profile is scaled by the same factor below (the DSM starts from cohorts)
power_carveout <- readr::read_csv("Parameters/Simulation/power_carveout_2025.csv", show_col_types = FALSE)
stopifnot(all(power_carveout$remaining_Mt >= 0))
carve_scale <- power_carveout |> transmute(material, region, sub_use, carve_scale = remaining_Mt / stock_Mt)
stock_2024_raw <- stock_2024_raw |>
  left_join(
    power_carveout |> dplyr::select(material, region, sub_use, carve_Mt),
    by = c("material", "region", "sub_use")
  ) |>
  mutate(stock_Mt = stock_Mt - dplyr::coalesce(carve_Mt, 0)) |>
  dplyr::select(-carve_Mt)

# Last observed stock log-growth, log(S_2024 / S_2023), from the historical DSM;
# start rate of the growth transition (STEP 5). Civil engineering and vehicles:
# without the power-sector stock of each year (carve_Mt, carve_prev_Mt = 2023),
# whose build is modelled on its own -- with it, that build would be counted twice
stock_growth_hist <- readr::read_csv(
  "Parameters/Intermediate/stock_trajectory_subenduse.csv",
  show_col_types = FALSE
) |>
  filter(year %in% c(2023L, 2024L)) |>
  dplyr::select(material, region = Region, sub_use, year, stock_Mt) |>
  tidyr::pivot_wider(names_from = year, values_from = stock_Mt, names_prefix = "S_") |>
  left_join(power_carveout |> dplyr::select(material, region, sub_use, carve_Mt, carve_prev_Mt), by = c("material", "region", "sub_use")) |>
  mutate(g_hist = log((S_2024 - dplyr::coalesce(carve_Mt, 0)) / (S_2023 - dplyr::coalesce(carve_prev_Mt, 0)))) |>
  filter(is.finite(g_hist))

# Weight on model (Kaya) stock growth per YEARS_DSM: 0 in 2024, approaches 1
# exponentially (no end year)
w_growth_model <- 1 - exp(-(YEARS_DSM - 2024L) / STOCK_GROWTH_BLEND_YRS)

# Age profiles: cohorts are annual; any cohort following a gap (and the first,
# 1900 cohort, which holds all pre-1900 stock) is spread evenly over its
# preceding `gap` years -> no staircase artifact in survival curves.
age_profile_raw <- readr::read_csv("Parameters/MISO-Stock/stock_2024_age_profile.csv", show_col_types = FALSE) |>
  rename(region = Region) |>
  group_by(material, region, sub_use, cohort_year) |>
  summarise(surviving_stock_Mt = sum(surviving_stock_Mt), .groups = "drop")

age_profile_raw <- age_profile_raw |>
  filter(cohort_year >= 1884L) |>
  group_by(material, region, sub_use) |>
  arrange(cohort_year, .by_group = TRUE) |>
  mutate(gap = c(5L, diff(cohort_year))) |>
  ungroup() |>
  mutate(years = purrr::map2(cohort_year, gap, ~ seq.int(.x - .y + 1L, .x)), stock_per_yr = surviving_stock_Mt / gap) |>
  tidyr::unnest(years) |>
  transmute(material, region, sub_use, cohort_year = years, surviving_stock_Mt = stock_per_yr)

# Carve-out applied to the civil-engineering and vehicles cohorts (same factor as the base stock)
age_profile_raw <- age_profile_raw |>
  left_join(carve_scale, by = c("material", "region", "sub_use")) |>
  mutate(surviving_stock_Mt = surviving_stock_Mt * dplyr::coalesce(carve_scale, 1)) |>
  dplyr::select(-carve_scale)

# Power-sector 2025 age profile: cohort shape of the donor sub_use with the
# closest lifetime (POWER_LIFE_CLASSES), all materials pooled, as shares
# -> lookup [region][donor_sub_use] = list(cohort_years, shares)
power_age_lookup <- age_profile_raw |>
  filter(sub_use %in% POWER_LIFE_CLASSES$donor_sub_use) |>
  group_by(region, sub_use, cohort_year) |>
  summarise(s = sum(surviving_stock_Mt), .groups = "drop") |>
  group_by(region, sub_use) |>
  mutate(share = s / sum(s)) |>
  ungroup() |>
  arrange(cohort_year) |>
  split(~region) |>
  lapply(function(rd) {
    split(rd, ~sub_use) |> lapply(function(sd) list(cohort_years = as.integer(sd$cohort_year), shares = sd$share))
  })

# Stock rows of the DSM: one per material x region x sub_use with a 2024 stock,
# cohorts (list columns) and a sampled lifetime. ie_key: the stock intensity it
# follows (STEP 4); g_hist: historical 2024 stock log-growth (NA = none)
stock_rows <- stock_2024_raw |>
  dplyr::distinct(material, region, sub_use, s2024 = stock_Mt) |>
  filter(material %in% c(names(METAL_KEYS), "Non-metallic minerals"), s2024 > 0, sub_use %in% LIFETIME_SAMPLE_PARAMS$sub_use) |>
  inner_join(SUB_USE_MATKEY, by = "sub_use") |>
  inner_join(
    age_profile_raw |>
      arrange(cohort_year) |>
      group_by(material, region, sub_use) |>
      summarise(cohort_years = list(as.integer(cohort_year)), cohort_stocks = list(surviving_stock_Mt), .groups = "drop"),
    by = c("material", "region", "sub_use")
  ) |>
  left_join(stock_growth_hist |> dplyr::select(material, region, sub_use, g_hist), by = c("material", "region", "sub_use")) |>
  mutate(
    is_metal = material %in% names(METAL_KEYS),
    material_group = if_else(is_metal, unname(METAL_KEYS[material]), "nonmetallic_minerals"),
    intensity_group = if_else(is_metal, "metal_ores", "nonmetallic_minerals"), # all metals share the stock-intensity draws
    ie_key = paste(region, intensity_group, mat_key)
  ) |>
  arrange(material, region, sub_use)
stopifnot(!anyDuplicated(stock_rows[c("material", "region", "sub_use")]))

# Dense [region x year] matrices per SSP -> avoids repeated joins in the hot loop.
regions_vec <- sort(unique(gdp_full$region))
ssp_labels <- sort(unique(gdp_full$scenario))

make_mat <- function(df, val_col) {
  out <- list()
  for (s in ssp_labels) {
    sub <- df |> filter(scenario == s)
    m <- matrix(
      NA_real_,
      nrow = length(regions_vec),
      ncol = N_YR,
      dimnames = list(regions_vec, as.character(YEARS_DSM))
    )
    for (r in regions_vec) {
      for (yi in seq_along(YEARS_DSM)) {
        v <- sub[[val_col]][sub$region == r & sub$year == YEARS_DSM[yi]]
        if (length(v) > 0) m[r, yi] <- v[1]
      }
    }
    out[[s]] <- m
  }
  out
}
pop_mat <- make_mat(pop_idx, "pop_index")
gdppc_mat <- make_mat(gdp_percap_idx, "gdp_percap_index")

# Power sector: scenario capacity factor paths [scenario, region, tech, year],
# 2025 anchor GW [region, tech], material intensity [unit, material_group] (t/GW, t/GWh)
power_factor <- readr::read_csv("Parameters/Simulation/power_capacity_factor.csv", show_col_types = FALSE) |>
  filter(year %in% YEARS_DSM)
stopifnot(all(power_factor$region %in% regions_vec))
power_scen_ids <- sort(unique(power_factor$scen_id))
# EV techs (million vehicles) ride along; run_one turns them into battery GWh
POWER_TECH_KEYS <- c(POWER_TECHS$tech, VEHICLE_TECHS$tech)
power_factor_arr <- array(
  0,
  dim = c(length(power_scen_ids), length(regions_vec), length(POWER_TECH_KEYS), N_YR),
  dimnames = list(power_scen_ids, regions_vec, POWER_TECH_KEYS, as.character(YEARS_DSM))
)
power_factor_arr[cbind(
  match(power_factor$scen_id, power_scen_ids),
  match(power_factor$region, regions_vec),
  match(power_factor$tech, POWER_TECH_KEYS),
  match(power_factor$year, YEARS_DSM)
)] <- power_factor$factor_gw

power_anchor <- readr::read_csv("Parameters/Simulation/power_capacity_anchor.csv", show_col_types = FALSE)
power_anchor_mat <- matrix(
  0,
  length(regions_vec),
  length(POWER_TECH_KEYS),
  dimnames = list(regions_vec, POWER_TECH_KEYS)
)
power_anchor_mat[cbind(
  match(power_anchor$region, regions_vec),
  match(power_anchor$tech, POWER_TECH_KEYS)
)] <- power_anchor$cap_2025_gw

power_mi <- readr::read_csv("Parameters/Simulation/power_material_intensity.csv", show_col_types = FALSE)
power_mi_mat <- tapply(power_mi$t_per_unit, list(power_mi$unit_key, power_mi$material_group), sum)
power_mi_mat[is.na(power_mi_mat)] <- 0

# Unit (technology or battery) -> lifetime class (= power end use)
POWER_UNIT_CLASS <- c(
  setNames(POWER_TECHS$sub_use, POWER_TECHS$tech),
  "battery" = "power_battery",
  setNames(rep("power_battery", nrow(VEHICLE_TECHS)), VEHICLE_TECHS$unit_key)
)

# EV battery 2024 age profile (IEA BEV sales by year) -> lookup [region][unit_key] = list(cohort_years, shares)
ev_age_raw <- readr::read_csv("Parameters/Simulation/power_ev_age_2024.csv", show_col_types = FALSE) |>
  filter(share > 0) |>
  arrange(cohort_year)
ev_age_lookup <- lapply(split(ev_age_raw, ev_age_raw$region), function(rd) {
  lapply(split(rd, rd$unit_key), function(ud) list(cohort_years = as.integer(ud$cohort_year), shares = ud$share))
})

# Regional 2024 anchors for world aggregation (World Bank GDP, UN population),
# same anchors as the figure scripts: world pop / GDP of a run = sum over
# regions of anchor x blended index (pop_mat / gdppc_mat are 2024 = 1)
world_anchor <- tibble::tibble(region = regions_vec) |>
  left_join(gdp_base_vals, by = "region") |>
  left_join(
    readr::read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
      filter(year == 2024L) |>
      dplyr::select(region = Region, pop_2024 = population),
    by = "region"
  )
stopifnot(!anyNA(world_anchor$GDP_PPP2021USD), !anyNA(world_anchor$pop_2024))
pop0_vec <- setNames(world_anchor$pop_2024, world_anchor$region)
gdppc0_vec <- setNames(world_anchor$GDP_PPP2021USD / world_anchor$pop_2024, world_anchor$region)
gdppc0_world <- sum(pop0_vec * gdppc0_vec) / sum(pop0_vec)
SSP_GROWTH_YRS <- FORECAST_END - 2024L
END_COL <- as.character(FORECAST_END)

# World GDP/cap annual growth 2024 -> FORECAST_END of each pure sampled SSP
# (SSP_SAMPLED; SSP4 excluded), ranked low -> high
ssp_rank_gdp <- tibble::tibble(scenario = SSP_SAMPLED) |>
  mutate(
    g = purrr::map_dbl(scenario, \(s) {
      p <- pop0_vec * pop_mat[[s]][regions_vec, END_COL]
      (sum(p * gdppc0_vec * gdppc_mat[[s]][regions_vec, END_COL]) / sum(p) / gdppc0_world)^(1 / SSP_GROWTH_YRS) - 1
    })
  ) |>
  arrange(g)
stopifnot(!anyNA(ssp_rank_gdp$g))

cat("  Static data loaded.\n")


# =============================================================================
# STEP 4: Rebuild per-run derived quantities (UPFRONT, vectorized over all runs)
# =============================================================================
cat("\nSTEP 4: Rebuild trajectories from LHS draws\n")

# -- SSP position (one draw -> population, GDP/capita, flow bounds, power) -----
# ssp_u = target world GDP/cap annual growth 2024 -> FORECAST_END, spread evenly
# between the lowest- and highest-growth SSP. The two rank-neighbour SSPs whose
# growth brackets the target are blended with the share that reproduces it,
# world growth computed exactly as run_one blends the regional indices:
#   pop_r(s) = pop0_r * (s idx_lo + (1 - s) idx_hi), same for GDP/cap,
#   world GDP/cap = sum(pop_r gdppc_r) / sum(pop_r)   (s = ssp_share_lo)
# The same pair and share drive population, GDP/cap, the biomass/fossil flow
# bounds (build_endpoints) and the power-sector bracket (fossil draws).
N_SSP <- nrow(ssp_rank_gdp)
ssp_target <- ssp_rank_gdp$g[1] + mc_input_matrix$ssp_u * (ssp_rank_gdp$g[N_SSP] - ssp_rank_gdp$g[1])
ssp_k <- findInterval(ssp_target, ssp_rank_gdp$g, rightmost.closed = TRUE, all.inside = TRUE) # pair (k, k+1)

# World growth of each adjacent pair on a fine share grid; must be strictly
# monotone in the share (else the inversion is ambiguous) -> inverse by interpolation
S_GRID <- seq(0, 1, length.out = 10001L)
ssp_share_lo_vec <- rep(NA_real_, N_RUNS)
for (k in seq_len(N_SSP - 1L)) {
  s_lo <- ssp_rank_gdp$scenario[k]
  s_hi <- ssp_rank_gdp$scenario[k + 1L]
  p_grid <- outer(pop0_vec * pop_mat[[s_lo]][regions_vec, END_COL], S_GRID) +
    outer(pop0_vec * pop_mat[[s_hi]][regions_vec, END_COL], 1 - S_GRID)
  y_grid <- outer(gdppc0_vec * gdppc_mat[[s_lo]][regions_vec, END_COL], S_GRID) +
    outer(gdppc0_vec * gdppc_mat[[s_hi]][regions_vec, END_COL], 1 - S_GRID)
  g_grid <- (colSums(p_grid * y_grid) / colSums(p_grid) / gdppc0_world)^(1 / SSP_GROWTH_YRS) - 1
  if (!all(diff(g_grid) < 0)) {
    stop("World GDP/cap growth is not monotone in the blend share for ", s_lo, "-", s_hi)
  }
  in_k <- ssp_k == k
  # rev(): growth decreases with the share on the lower SSP; rule 2: float noise at the pair ends
  ssp_share_lo_vec[in_k] <- stats::approx(
    rev(g_grid),
    rev(S_GRID),
    xout = ssp_target[in_k],
    ties = "ordered",
    rule = 2
  )$y
}
ssp_lo_vec <- ssp_rank_gdp$scenario[ssp_k]
ssp_hi_vec <- ssp_rank_gdp$scenario[ssp_k + 1L]
stopifnot(!anyNA(ssp_share_lo_vec), all(ssp_share_lo_vec >= 0 & ssp_share_lo_vec <= 1))

# Label: SSP whose own world growth is closest to the run's target
ssp_label_vec <- ssp_rank_gdp$scenario[apply(abs(outer(ssp_target, ssp_rank_gdp$g, "-")), 1, which.min)]

ssp_bracket <- tibble::tibble(
  run_id = mc_input_matrix$run_id,
  ssp_lo = ssp_lo_vec,
  ssp_hi = ssp_hi_vec,
  ssp_share_lo = ssp_share_lo_vec
)

# Achieved world growth per run (population and GDP/cap, same blend) -> check
# against the target; saved for the figure scripts
ssp_pop_end <- matrix(0, N_RUNS, length(regions_vec)) # run x region, FORECAST_END
ssp_gdppc_end <- matrix(0, N_RUNS, length(regions_vec))
for (s in SSP_SAMPLED) {
  w_s <- ssp_share_lo_vec * (ssp_lo_vec == s) + (1 - ssp_share_lo_vec) * (ssp_hi_vec == s) # run's weight on SSP s
  ssp_pop_end <- ssp_pop_end + outer(w_s, pop0_vec * pop_mat[[s]][regions_vec, END_COL])
  ssp_gdppc_end <- ssp_gdppc_end + outer(w_s, gdppc0_vec * gdppc_mat[[s]][regions_vec, END_COL])
}
ssp_assignment <- ssp_bracket |>
  mutate(
    ssp_u = mc_input_matrix$ssp_u,
    ssp_label = ssp_label_vec,
    gdppc_growth_target = ssp_target,
    gdppc_growth = (rowSums(ssp_pop_end * ssp_gdppc_end) / rowSums(ssp_pop_end) / gdppc0_world)^(1 / SSP_GROWTH_YRS) -
      1,
    pop_growth = (rowSums(ssp_pop_end) / sum(pop0_vec))^(1 / SSP_GROWTH_YRS) - 1
  )
stopifnot(max(abs(ssp_assignment$gdppc_growth - ssp_target)) < 1e-7)
readr::write_csv(ssp_assignment, file.path(MC_OUT_DIR, "mc_ssp_assignment.csv"))

cat(
  "  SSP rank (world GDP/capita growth, %/yr):",
  paste(sprintf("%s %.2f", ssp_rank_gdp$scenario, 100 * ssp_rank_gdp$g), collapse = " < "),
  "\n"
)

# Share of runs per SSP label vs an equal split; warn beyond SSP_SHARE_TOL
# (relative deviation, 00-Parameters.R)
ssp_share_check <- tibble::tibble(ssp = ssp_rank_gdp$scenario) |>
  mutate(
    n_runs = purrr::map_int(ssp, \(s) sum(ssp_label_vec == s)),
    share = n_runs / N_RUNS,
    equal_share = 1 / N_SSP,
    rel_dev = share / equal_share - 1
  )
cat("  Runs per SSP label vs equal split (tolerance +/-", 100 * SSP_SHARE_TOL, "% relative):\n")
print(ssp_share_check |> mutate(dplyr::across(c(share, equal_share, rel_dev), \(x) round(x, 3))) |> as.data.frame())
if (any(abs(ssp_share_check$rel_dev) > SSP_SHARE_TOL)) {
  warning(
    "SSP label shares depart from an equal split by more than ",
    100 * SSP_SHARE_TOL,
    "% (relative): ",
    paste(
      sprintf("%s %+.0f%%", ssp_share_check$ssp, 100 * ssp_share_check$rel_dev)[
        abs(ssp_share_check$rel_dev) > SSP_SHARE_TOL
      ],
      collapse = ", "
    )
  )
}

# -- Intensity ratios (endpoint / 2024) per run x region x material ---------------
# Semi-uniform rule, as for the global scalars: u < 0.5 -> between min and
# central, else between central and max. u = the run's draw for the material
# (one column of the input matrix, shared by all regions); min, central, max =
# the region's own bounds (01-Sampling.R; central = median of the scenarios for
# flows, midpoint for stocks).
#   bounds by SSP (fossil fuels): the ratio under each of the run's two SSPs
#     (ratio_side), blended with the run's SSP weights
#   bounds without SSP (stocks, biomass): the ratio itself
# Materials without a draw column keep their 2024 value (ratio 1).
# Biomass bounds are the change in use per person: the intensity ratio is that
# change divided by the run's GDP-per-capita index of the region in FORECAST_END
# (so "Other biomass", without a draw, stays constant per person).
ssp_side <- bind_rows(
  ssp_bracket |> transmute(run_id, side = "ssp_lo", ssp = ssp_lo, side_share = ssp_share_lo),
  ssp_bracket |> transmute(run_id, side = "ssp_hi", ssp = ssp_hi, side_share = 1 - ssp_share_lo)
)
ratio_side <- bind_rows(flow_ratio_bounds, stock_ratio_bounds) |>
  mutate(col = paste0("intensity_", mat_key, INTENSITY_COL_SUFFIX[material_group], "_global")) |>
  inner_join(
    mc_input_matrix |>
      dplyr::select(run_id, starts_with("intensity_")) |>
      tidyr::pivot_longer(-run_id, names_to = "col", values_to = "u_global"),
    by = "col",
    relationship = "many-to-many"
  ) |>
  mutate(
    ratio = if_else(
      u_global < 0.5,
      ratio_min + 2 * u_global * (ratio_central - ratio_min),
      ratio_central + 2 * (u_global - 0.5) * (ratio_max - ratio_central)
    )
  ) |>
  left_join(ssp_side, by = c("run_id", "ssp")) |>
  filter(is.na(ssp) | !is.na(side)) # bounds by SSP: only the run's two SSPs

intensity_ratio <- bind_rows(
  flow_anchor |> dplyr::distinct(region, material_group, mat_key),
  stock_rows |> dplyr::distinct(region, material_group = intensity_group, mat_key)
) |>
  tidyr::crossing(run_id = mc_input_matrix$run_id) |>
  left_join(
    ratio_side |>
      group_by(run_id, region, material_group, mat_key) |>
      summarise(ratio = sum(dplyr::coalesce(side_share, 1) * ratio), .groups = "drop"),
    by = c("run_id", "region", "material_group", "mat_key")
  )
cat(
  "  Intensities kept at their 2024 value (no draw):",
  paste(unique(paste(intensity_ratio$material_group, intensity_ratio$mat_key)[is.na(intensity_ratio$ratio)]), collapse = ", "),
  "\n"
)
intensity_ratio <- intensity_ratio |>
  left_join(
    tibble::tibble(
      run_id = rep(mc_input_matrix$run_id, length(regions_vec)),
      region = rep(regions_vec, each = N_RUNS),
      gdppc_end_index = as.vector(sweep(ssp_gdppc_end, 2, gdppc0_vec[regions_vec], "/"))
    ),
    by = c("run_id", "region")
  ) |>
  mutate(
    ratio = dplyr::coalesce(ratio, 1) / if_else(material_group == "biomass", gdppc_end_index, 1),
    ie_key = paste(region, material_group, mat_key)
  )
stopifnot(all(intensity_ratio$ratio > 0))
intensity_by_run <- split(intensity_ratio, intensity_ratio$run_id)

# -- Power sector: fossil draws -> bracketing emissions scenarios -------------
# No new draws. Under EACH of the run's two SSPs, its 2060 coal/gas/oil ratios
# (same u as the flows, that SSP's own bounds) are averaged with the region's
# 2024 fossil energy shares -> fossil index. The two scenarios of the power
# reference model (POWER_REFERENCE_MODEL, any SSP) whose index brackets it are
# interpolated linearly (clamped at the ends); the two SSP results are blended
# with the run's SSP weights. Regional index -> capacity path; world index (2024
# energy weights): saved per run only (mc_power_run_link.csv), warming does not
# use it. EV stocks: same rule with the run's oil ratio
# (oil index) among the scenarios of EV_REFERENCE_MODEL.
power_shares <- readr::read_csv("Parameters/Simulation/power_fossil_shares.csv", show_col_types = FALSE)
power_scen_index <- readr::read_csv("Parameters/Simulation/power_scenario_index.csv", show_col_types = FALSE)
power_scenarios <- readr::read_csv("Parameters/Simulation/power_scenarios.csv", show_col_types = FALSE)

run_fossil_side <- ratio_side |>
  filter(material_group == "fossil_fuels") |>
  inner_join(power_shares |> dplyr::select(region, mat_key = fuel, share, world_weight), by = c("region", "mat_key")) |>
  group_by(run_id, side, ssp, side_share, region, world_weight) |>
  summarise(
    fossil_index = sum(share * ratio),
    # the run's oil ratio alone -> brackets the EV stocks
    oil_index = sum((mat_key == "oil") * ratio),
    n_fuel = n(),
    .groups = "drop"
  )
stopifnot(all(run_fossil_side$n_fuel == 3L), nrow(run_fossil_side) == N_RUNS * 2L * length(regions_vec))

# One reference model per sector: the bracket uses all of that model's
# scenarios (any SSP), so the two neighbours never come from different models
power_ref_scen <- power_scenarios$scen_id[stringr::str_detect(power_scenarios$model, POWER_REFERENCE_MODEL)]
ev_ref_scen <- power_scenarios$scen_id[stringr::str_detect(power_scenarios$model, EV_REFERENCE_MODEL)]
stopifnot(length(power_ref_scen) >= 2L, length(ev_ref_scen) >= 2L)

run_power_bracket <- run_fossil_side |>
  inner_join(
    power_scen_index |> filter(scen_id %in% power_ref_scen) |> dplyr::select(scen_id, region, scen_index = fossil_index),
    by = "region",
    relationship = "many-to-many"
  ) |>
  group_by(run_id, side, ssp, side_share, region, fossil_index) |>
  summarise(
    scen_lo = if (any(scen_index <= fossil_index)) {
      scen_id[scen_index <= fossil_index][which.max(scen_index[scen_index <= fossil_index])]
    } else {
      scen_id[which.min(scen_index)]
    },
    scen_hi = if (any(scen_index >= fossil_index)) {
      scen_id[scen_index >= fossil_index][which.min(scen_index[scen_index >= fossil_index])]
    } else {
      scen_id[which.max(scen_index)]
    },
    idx_lo = scen_index[scen_id == scen_lo],
    idx_hi = scen_index[scen_id == scen_hi],
    .groups = "drop"
  ) |>
  mutate(w_hi = if_else(idx_hi > idx_lo, (fossil_index - idx_lo) / (idx_hi - idx_lo), 0))

# Per run x region: weight on each scenario's capacity path (sums to 1)
run_power_weights <- bind_rows(
  run_power_bracket |> transmute(run_id, region, scen_id = scen_lo, w = side_share * (1 - w_hi)),
  run_power_bracket |> transmute(run_id, region, scen_id = scen_hi, w = side_share * w_hi)
) |>
  group_by(run_id, region, scen_id) |>
  summarise(w = sum(w), .groups = "drop") |>
  filter(w > 0)
stopifnot(all(
  abs(tapply(run_power_weights$w, paste(run_power_weights$run_id, run_power_weights$region), sum) - 1) < 1e-9
))
power_w_by_run <- split(run_power_weights, run_power_weights$run_id)

# EV stocks: same bracket rule on the oil index, among the EV reference model's scenarios
run_ev_bracket <- run_fossil_side |>
  inner_join(
    power_scen_index |> filter(scen_id %in% ev_ref_scen) |> dplyr::select(scen_id, region, scen_index = oil_index),
    by = "region",
    relationship = "many-to-many"
  ) |>
  group_by(run_id, side, ssp, side_share, region, oil_index) |>
  summarise(
    scen_lo = if (any(scen_index <= oil_index)) {
      scen_id[scen_index <= oil_index][which.max(scen_index[scen_index <= oil_index])]
    } else {
      scen_id[which.min(scen_index)]
    },
    scen_hi = if (any(scen_index >= oil_index)) {
      scen_id[scen_index >= oil_index][which.min(scen_index[scen_index >= oil_index])]
    } else {
      scen_id[which.max(scen_index)]
    },
    idx_lo = scen_index[scen_id == scen_lo],
    idx_hi = scen_index[scen_id == scen_hi],
    .groups = "drop"
  ) |>
  mutate(w_hi = if_else(idx_hi > idx_lo, (oil_index - idx_lo) / (idx_hi - idx_lo), 0))
run_ev_weights <- bind_rows(
  run_ev_bracket |> transmute(run_id, region, scen_id = scen_lo, w = side_share * (1 - w_hi)),
  run_ev_bracket |> transmute(run_id, region, scen_id = scen_hi, w = side_share * w_hi)
) |>
  group_by(run_id, region, scen_id) |>
  summarise(w = sum(w), .groups = "drop") |>
  filter(w > 0)
stopifnot(all(abs(tapply(run_ev_weights$w, paste(run_ev_weights$run_id, run_ev_weights$region), sum) - 1) < 1e-9))
ev_w_by_run <- split(run_ev_weights, run_ev_weights$run_id)

# World fossil index per run: regional index weighted to the world, blended over
# the run's two SSPs (warming is not computed here: Figure 5 - Climate - PrepareData.R)
run_power_link <- run_fossil_side |>
  group_by(run_id, side, ssp, side_share) |>
  summarise(fossil_index = sum(world_weight * fossil_index), .groups = "drop") |>
  group_by(run_id) |>
  summarise(fossil_index_world = sum(side_share * fossil_index), .groups = "drop")
stopifnot(nrow(run_power_link) == N_RUNS)

cat(
  "  Power bracket (", POWER_REFERENCE_MODEL, ", fossil index): share of run x region x SSP cells below / above the model's range:",
  round(mean(run_power_bracket$fossil_index < run_power_bracket$idx_lo), 3), "/",
  round(mean(run_power_bracket$fossil_index > run_power_bracket$idx_hi), 3),
  "\n"
)
cat(
  "  EV bracket (", EV_REFERENCE_MODEL, ", oil index): share below / above:",
  round(mean(run_ev_bracket$oil_index < run_ev_bracket$idx_lo), 3), "/",
  round(mean(run_ev_bracket$oil_index > run_ev_bracket$idx_hi), 3),
  "\n"
)
cat("  Scenario weights across runs (mean weight per run x region, %):\n")
print(
  bind_rows(run_power_weights |> mutate(sector = "power"), run_ev_weights |> mutate(sector = "EV")) |>
    group_by(sector, scen_id) |>
    summarise(weight_pct = round(100 * sum(w) / (N_RUNS * length(regions_vec)), 1), .groups = "drop") |>
    as.data.frame()
)

# -- Global scalar parameters (semi-uniform around the central value) ---------
# value = min + 2u (central - min)            if u < 0.5
#       = central + 2(u - 0.5) (max - central) otherwise
# -> half of the draws on each side of central; min = central = max -> fixed.
# One column per MC_PARAMS row (lowercase name), one row per run.
param_draws <- mc_input_matrix |>
  dplyr::select(run_id, all_of(MC_PARAMS$col)) |>
  tidyr::pivot_longer(-run_id, names_to = "col", values_to = "u") |>
  left_join(MC_PARAMS, by = "col") |>
  mutate(value = if_else(u < 0.5, min + 2 * u * (central - min), central + 2 * (u - 0.5) * (max - central))) |>
  dplyr::select(run_id, col, value) |>
  tidyr::pivot_wider(names_from = col, values_from = value) |>
  arrange(run_id)

# -- Recycling endpoints + trajectories (constant annual rate to the convergence year) --
recyc_conv_yr <- param_draws |> transmute(run_id, recyc_convergence_yr = as.integer(round(recyc_convergence_yr)))

# Endpoint rate: region-specific, never below the region's 2024 rate. With the
# run's draw u (recycling_rate_fe / _cu / _al / _othernonfe, downcycling; shared
# by all regions, SSP-independent) and the workbook central and max:
#   lo_r = rate_now_r, mid_r = max(central, rate_now_r), hi_r = max(max, rate_now_r)
#   endpoint_r = lo_r + 2u (mid_r - lo_r)            if u < 0.5
#              = mid_r + 2(u - 0.5) (hi_r - mid_r)   otherwise
# (the workbook min is not used for these five parameters).
# Each region moves from its own 2024 rate to that endpoint at a constant annual
# rate until recyc_convergence_yr, holds after (path_constant_rate()).
#
# 2024 anchor is the Excel end-of-life recycling rate itself (rate_now, from
# the "Recycling_EOL" sheet -- fraction of end-of-life waste recovered). This
# is applied to waste_Mt downstream (run_dsm_metal), not to production, so it
# stays a physical recovery-from-scrap rate throughout. (Previously anchored
# to Parameters/Intermediate/nonprimary_share_2024.csv, an empirical share of
# PRODUCTION that bundles domestic recycling with embodied net imports of
# already-processed metal -- a different, trade-based quantity that does not
# belong in a waste-based recycling rate; this model makes no trade
# assumptions, so that anchor has been dropped.)
make_recycling_traj <- function(recycling_now, G_col) {
  u_df <- mc_input_matrix |> dplyr::select(run_id, u = all_of(G_col))
  G_central <- MC_PARAMS$central[MC_PARAMS$col == G_col]
  G_max <- MC_PARAMS$max[MC_PARAMS$col == G_col]
  recycling_now <- recycling_now |> mutate(anchor_2024 = rate_now)
  ep <- recycling_now |>
    tidyr::crossing(run_id = seq_len(N_RUNS)) |>
    left_join(u_df, by = "run_id") |>
    left_join(recyc_conv_yr, by = "run_id") |>
    mutate(recycling_endpoint = recycling_endpoint(rate_now, u, G_central, G_max)) # Scripts/00-Functions/recycling_functions.R
  # Runs of 03c-RunRecoverySimulations.R: the endpoint is the forced rate, in every region
  if ("recovery_rate_forced" %in% names(mc_input_matrix)) {
    ep <- ep |>
      left_join(mc_input_matrix |> dplyr::select(run_id, recovery_rate_forced), by = "run_id") |>
      mutate(recycling_endpoint = recovery_rate_forced)
  }
  ep |>
    tidyr::crossing(year = YEARS_DSM) |>
    mutate(recycling_rate = path_constant_rate(anchor_2024, recycling_endpoint, year, recyc_convergence_yr)) |>
    dplyr::select(run_id, region, year, recycling_rate)
}

# One trajectory per stock metal -> list[metal_group][run_id]
recycling_by_run_metal <- lapply(names(recycling_now_metal), function(mg) {
  traj <- make_recycling_traj(recycling_now_metal[[mg]], paste0("recycling_rate_", METAL_PARAM_SUFFIX[[mg]]))
  split(traj, traj$run_id)
}) |>
  setNames(names(recycling_now_metal))

# -- Downcycling trajectory (same ramp; one shared endpoint for all 4 sectors) --
downcycling_traj <- make_recycling_traj(downcycling_now, "downcycling") |>
  dplyr::select(run_id, region, year, downcycling_rate = recycling_rate)
downcycling_by_run <- split(downcycling_traj, downcycling_traj$run_id)

# -- Lifetime params (one draw per sub_use: 8 mean lifetimes, 8 Weibull shapes) --
lifetime_cols_missing <- setdiff(
  c(paste0("lifetime_mean_", LIFETIME_SAMPLE_PARAMS$sub_use), paste0("lifetime_k_", LIFETIME_SAMPLE_PARAMS$sub_use)),
  names(mc_input_matrix)
)
if (length(lifetime_cols_missing) > 0) {
  stop("Input matrix has no per-sub_use lifetime columns (rerun 01-Sampling.R): ", paste(lifetime_cols_missing, collapse = ", "))
}
lifetime_dr <- mc_input_matrix |>
  dplyr::select(run_id, matches("^lifetime_(mean|k)_")) |>
  tidyr::pivot_longer(-run_id, names_to = c("param", "sub_use"), names_pattern = "^lifetime_(mean|k)_(.+)") |>
  tidyr::pivot_wider(names_from = param, values_from = value) |>
  rename(u_mean = mean, u_k = k) |>
  left_join(LIFETIME_SAMPLE_PARAMS, by = "sub_use") |>
  mutate(
    mean_life_hist = mean_life, # central value from Lifetimes sheet (used by CEM)
    k_hist = weibull_k,
    mean_life = pmax(LIFETIME_MIN, mean_life_min + u_mean * (mean_life_max - mean_life_min)),
    weibull_k = pmax(0.1, k_min + u_k * (k_max - k_min))
  ) |>
  dplyr::select(run_id, sub_use, mean_life, weibull_k, mean_life_hist, k_hist)
lifetime_by_run <- split(lifetime_dr, lifetime_dr$run_id)

# -- Ore grade (metal -> ore conversion for primary AND avoided-ore secondary) -
# grade_ore_<metal> here is the per-run sampled TARGET (endpoint); each run
# moves from the 2024 baseline (GRADE_ORE_*_NOW) to this target by TARGET_YEAR,
# as the intensities.
GRADE_ORE_NOW <- c(
  metal_fe = GRADE_ORE_FE_2024, # Scripts/00-CommonParameters.R
  metal_cu = GRADE_ORE_CU_2024,
  metal_al = GRADE_ORE_AL_2024,
  metal_othernonfe = GRADE_ORE_OTHERNONFE_2024
)

grade_params <- param_draws |> dplyr::select(run_id, all_of(paste0("grade_ore_", METAL_PARAM_SUFFIX)))
grade_by_run <- split(grade_params, grade_params$run_id)

# -- Secondary room parameters (non-metallic minerals) ---------------------------
scalar_params <- param_draws |>
  dplyr::select(
    run_id,
    share_recovered_to_agg,
    max_secondary_build_civil,
    max_secondary_roads,
    share_concrete_buildings,
    share_concrete_civil,
    share_agg_concrete,
    share_granular_road
  )
# Runs of 03c-RunRecoverySimulations.R: all recovered construction waste goes to the
# pool, so the forced rate is the recovered share itself (Extended Data Figure 9)
if ("recovery_rate_forced" %in% names(mc_input_matrix)) {
  scalar_params <- scalar_params |> mutate(share_recovered_to_agg = 1)
}
scalar_by_run <- split(scalar_params, scalar_params$run_id)

# -- Per-capita ceiling on construction stock (t per person; NA = no ceiling) ----
# Applied in run_one to non-metallic minerals in buildings + civil (the four
# construction sub_uses), per region, and with the same factor to the metals there
stock_cap_vec <- param_draws$stock_pc_cap_construction
CAP_MATKEYS <- c("buildings", "civil")

cat("  Trajectories rebuilt.\n")


# =============================================================================
# STEP 4b: Historical flows on the model basis (1970-2024) and UNEP 2024 anchor
# =============================================================================
# UNEP DMC (territorial) is not what the DSM projects: the DSM inflow is
# MISO-scope (incl. scrap and embodied trade, calibrated). For a seamless
# history -> projection, historical primary = DSM inflow - secondary, with the
# same end-of-life allocation as the projection (allocate_eol, per region x
# material x year): recovery rate = each region's 2024 anchor (Recycling_EOL
# per metal, Downcycling for the 4 mineral sectors), held constant; mineral room
# from the central parameter values. Metals converted to ore-equivalent with
# the historical grade (same basis as primary_consumption_Mt).
cat("\nSTEP 4b: Historical flows on the model basis and UNEP 2024 anchor\n")

hist_rates <- dplyr::bind_rows(
  dplyr::bind_rows(recycling_now_metal, .id = "material_group") |>
    dplyr::mutate(material = names(METAL_KEYS)[match(material_group, METAL_KEYS)]),
  downcycling_now |> dplyr::mutate(material = "Non-metallic minerals")
) |>
  dplyr::select(region, material, rate_now)

hist_flows <- readr::read_csv("Parameters/Intermediate/flow_trajectory_subenduse.csv", show_col_types = FALSE) |>
  dplyr::rename(region = Region) |>
  dplyr::left_join(hist_rates, by = c("region", "material")) |>
  dplyr::arrange(region, material, sub_use, year) |>
  dplyr::group_by(region, material, sub_use) |>
  dplyr::mutate(outflow_Mt = dplyr::coalesce(outflow_Mt, dplyr::lead(outflow_Mt))) |> # first year has no outflow
  dplyr::ungroup() |>
  dplyr::mutate(
    outflow_Mt = tidyr::replace_na(outflow_Mt, 0),
    demand = pmax(0, inflow_Mt),
    waste = pmax(0, outflow_Mt),
    is_metal = material %in% names(METAL_KEYS),
    is_eol_sector = sub_use %in% c("residential", "non_residential", "civil_engineering", "roads"),
    # minerals: pool = downcycling rate x SHARE_RECOVERED_TO_AGG x waste (central value in history)
    rate = ifelse(is_metal | is_eol_sector, tidyr::replace_na(rate_now, 0), 0) * ifelse(is_metal, 1, SHARE_RECOVERED_TO_AGG_CENTRAL),
    room = demand *
      dplyr::case_when(
        is_metal ~ 1,
        sub_use %in% c("residential", "non_residential") ~ MAX_SECONDARY_BUILD_CIVIL_CENTRAL *
          SHARE_CONCRETE_BUILDINGS_CENTRAL *
          SHARE_AGG_CONCRETE_CENTRAL,
        sub_use == "civil_engineering" ~ MAX_SECONDARY_BUILD_CIVIL_CENTRAL *
          SHARE_CONCRETE_CIVIL_CENTRAL *
          SHARE_AGG_CONCRETE_CENTRAL,
        sub_use == "roads" ~ MAX_SECONDARY_ROADS_CENTRAL * SHARE_GRANULAR_ROAD_CENTRAL,
        TRUE ~ 0
      )
  )

eol_hist <- allocate_eol(
  paste(hist_flows$region, hist_flows$material, hist_flows$year),
  hist_flows$demand,
  hist_flows$waste,
  hist_flows$rate,
  hist_flows$room
)

hist_flows_model_basis <- hist_flows |>
  dplyr::mutate(
    secondary_Mt = eol_hist$secondary,
    primary_Mt = eol_hist$primary,
    surplus_Mt = eol_hist$surplus,
    not_recovered_Mt = eol_hist$not_recovered,
    dplyr::across(c(inflow_Mt, outflow_Mt, secondary_Mt, primary_Mt, surplus_Mt, not_recovered_Mt), \(x) x / grade) # ore-equivalent for metals
  ) |>
  dplyr::select(
    region,
    material,
    super_category,
    sub_use,
    year,
    inflow_Mt,
    outflow_Mt,
    secondary_Mt,
    primary_Mt,
    surplus_Mt,
    not_recovered_Mt
  )

readr::write_csv(hist_flows_model_basis, file.path(MC_OUT_DIR, "hist_flows_model_basis.csv"))
cat("  Saved:", file.path(MC_OUT_DIR, "hist_flows_model_basis.csv"), "(", nrow(hist_flows_model_basis), "rows )\n")

# UNEP 2024 anchor: one constant factor per stock material, world level for the
# four metals (region = "World"), by region for non-metallic minerals
#   k = UNEP 2024 DMC / 2024 primary on the model basis
# applied to primary_consumption_Mt of every region and year in STEP 5 (the
# unscaled value is kept in primary_consumption_Mt_raw). Flows start from UNEP
# 2024 themselves and have no factor. UNEP item of each material: its DMC
# category, material group, or non-ferrous sub-group (nonfe_split_region.csv)
ANCHOR_UNEP_ITEM <- c(
  metal_fe = "Ferrous ores",
  metal_cu = "Copper",
  metal_al = "Bauxite",
  metal_othernonfe = "Other non-ferrous",
  nonmetallic_minerals = "Non-metallic minerals"
)
base_year_anchor <- bind_rows(
  unep_dmc |> filter(year == anchor_year) |> transmute(unep_item = material_category, region = "World", DMC_Mt),
  unep_dmc |> filter(year == anchor_year) |> transmute(unep_item = Material_group, region = Region, DMC_Mt),
  nonfe_split |> filter(year == anchor_year) |> transmute(unep_item = nonfe_sub, region = "World", DMC_Mt)
) |>
  group_by(unep_item, region) |>
  summarise(unep_2024_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop") |>
  inner_join(tibble::enframe(ANCHOR_UNEP_ITEM, "material_group", "unep_item"), by = "unep_item") |>
  inner_join(
    hist_flows_model_basis |>
      filter(year == anchor_year) |>
      mutate(
        material_group = dplyr::coalesce(unname(METAL_KEYS[material]), "nonmetallic_minerals"),
        region = if_else(material_group == "nonmetallic_minerals", region, "World")
      ) |>
      group_by(material_group, region) |>
      summarise(model_2024_Mt = sum(primary_Mt, na.rm = TRUE), .groups = "drop"),
    by = c("material_group", "region")
  ) |>
  mutate(k = unep_2024_Mt / model_2024_Mt)
stopifnot(nrow(base_year_anchor) == length(ANCHOR_UNEP_ITEM) - 1L + length(regions_vec))
cat("  UNEP 2024 anchor (Mt; k outside 0.8-1.25 marked):\n")
print(as.data.frame(base_year_anchor |> mutate(outside = k < 0.8 | k > 1.25)))
readr::write_csv(base_year_anchor, "Parameters/Simulation/base_year_anchor.csv")
# Factor per material group x region (metals: the world factor in every region)
anchor_k <- base_year_anchor |>
  dplyr::select(material_group, anchor_region = region, k) |>
  tidyr::crossing(region = regions_vec) |>
  filter(anchor_region == "World" | anchor_region == region)
anchor_k <- setNames(anchor_k$k, paste(anchor_k$material_group, anchor_k$region))

# 2024 state, the same in every run -> <output folder>/mc_state_2024.csv
# Base year of every change, growth rate and decoupling window (05-Decoupling.R,
# figures, Manuscript_Numbers.R). Keys and columns as in mc_results.parquet,
# without run_id. Flows and gold: UNEP 2024. Stock materials: 2024 history on
# the model basis (primary x the UNEP 2024 factor, as in STEP 5) and the
# historical 2024 stock. Power sector: its 2024 stock is in its own "Power: ..."
# rows (the stock the DSM starts from, as in 02-PowerSector.R Step 7; EV
# batteries stay in vehicles); its 2024 build is inside civil engineering.
state_2024 <- bind_rows(
  bind_rows(
    power_anchor |> filter(!tech %in% VEHICLE_TECHS$tech) |> transmute(region, unit_key = tech, units = cap_2025_gw),
    power_anchor |>
      filter(tech %in% BATTERY_SOURCE_TECHS) |>
      group_by(region) |>
      summarise(units = BATTERY_GWH_PER_GW * sum(cap_2025_gw), .groups = "drop") |>
      mutate(unit_key = "battery")
  ) |>
    inner_join(power_mi, by = "unit_key", relationship = "many-to-many") |>
    group_by(region, material_group, material_key = unname(SUB_USE_LABELS[POWER_UNIT_CLASS[unit_key]])) |>
    summarise(in_use_stock_Mt = sum(units * t_per_unit) / 1e6, .groups = "drop") |> # GW (GWh) x t/GW (t/GWh) / 1e6 = Mt
    mutate(
      total_inflow_Mt = 0, primary_consumption_Mt = 0, primary_consumption_Mt_raw = 0, secondary_supply_Mt = 0,
      primary_consumption_Mt_pure = 0, secondary_supply_Mt_pure = 0, secondary_spilled_Mt = 0, waste_Mt = 0, waste_Mt_pure = 0
    ),
  bind_rows(
    flow_anchor |> dplyr::select(region, material_group, material_key, M_2024_Mt),
    m_2024_gold |> transmute(region, material_group = "metal_gold", material_key = "Gold", M_2024_Mt)
  ) |>
    transmute(
      region,
      material_group,
      material_key,
      total_inflow_Mt = M_2024_Mt,
      primary_consumption_Mt = M_2024_Mt,
      primary_consumption_Mt_raw = M_2024_Mt,
      secondary_supply_Mt = 0,
      primary_consumption_Mt_pure = M_2024_Mt,
      secondary_supply_Mt_pure = 0,
      secondary_spilled_Mt = 0
    ),
  hist_flows |>
    mutate(secondary = eol_hist$secondary, primary = eol_hist$primary, surplus = eol_hist$surplus, not_recovered = eol_hist$not_recovered) |>
    filter(year == anchor_year) |>
    left_join(
      stock_2024_raw |>
        left_join(power_carveout |> dplyr::select(material, region, sub_use, carve_Mt), by = c("material", "region", "sub_use")) |>
        transmute(material, region, sub_use, in_use_stock_Mt = stock_Mt + if_else(sub_use == EV_CARVEOUT_SUB_USE, dplyr::coalesce(carve_Mt, 0), 0)) |> # EV batteries back in vehicles
        dplyr::distinct(),
      by = c("material", "region", "sub_use")
    ) |>
    transmute(
      region,
      material_group = dplyr::coalesce(unname(METAL_KEYS[material]), "nonmetallic_minerals"),
      material_key = unname(SUB_USE_LABELS[sub_use]),
      total_inflow_Mt = demand,
      in_use_stock_Mt,
      primary_consumption_Mt = primary / grade * unname(anchor_k[paste(material_group, region)]),
      primary_consumption_Mt_raw = primary / grade,
      secondary_supply_Mt = secondary / grade,
      primary_consumption_Mt_pure = primary,
      secondary_supply_Mt_pure = secondary,
      secondary_spilled_Mt = surplus / grade,
      not_recovered_Mt = not_recovered / grade,
      not_recovered_Mt_pureMetal = not_recovered,
      waste_Mt = waste / grade,
      waste_Mt_pure = waste
    )
) |>
  mutate(year = anchor_year, .after = material_key)
stopifnot(!anyNA(state_2024$primary_consumption_Mt), !anyNA(state_2024$material_key))
readr::write_csv(state_2024, file.path(MC_OUT_DIR, "mc_state_2024.csv"))
cat("  Saved:", file.path(MC_OUT_DIR, "mc_state_2024.csv"), "(", nrow(state_2024), "rows )\n")


# =============================================================================
# STEP 5: Single-run worker
# =============================================================================
run_one <- function(i) {
  ie_i <- intensity_by_run[[i]]
  lp_i <- lifetime_by_run[[i]]
  dow_i <- downcycling_by_run[[i]]
  sc_i <- scalar_by_run[[i]]
  gr_i <- grade_by_run[[i]]

  # Continuous SSP blend: convex combination of the two bracketing SSPs'
  # region x year matrices -- same bracket and share for population and GDP
  # per capita (and for the fossil-fuel intensity bounds, STEP 4).
  pop_i <- ssp_share_lo_vec[i] * pop_mat[[ssp_lo_vec[i]]] + (1 - ssp_share_lo_vec[i]) * pop_mat[[ssp_hi_vec[i]]]
  gdppc_i <- ssp_share_lo_vec[i] * gdppc_mat[[ssp_lo_vec[i]]] + (1 - ssp_share_lo_vec[i]) * gdppc_mat[[ssp_hi_vec[i]]]
  driver <- pop_i * gdppc_i # GDP index, region x year, 2024 = 1

  yr_vec <- YEARS_DSM

  # Ore grade: 2024 baseline to the sampled target at a constant annual rate
  grade_traj_metal <- lapply(names(GRADE_ORE_NOW), function(mg) {
    target <- gr_i[[paste0("grade_ore_", METAL_PARAM_SUFFIX[[mg]])]]
    setNames(path_constant_rate(GRADE_ORE_NOW[[mg]], target, yr_vec, TARGET_YEAR), as.character(yr_vec))
  }) |>
    setNames(names(GRADE_ORE_NOW))

  # -- Power sector: capacity (GW) and storage (GWh) DSM per technology --------
  # Target units = bracket/SSP-weighted scenario capacity factor x pop index x
  # GDP/cap index. One DSM per technology (no netting of a retiring technology
  # against a growing one), then material = units x fixed t/unit, summed per
  # lifetime class (= power end use).
  pw_w_i <- power_w_by_run[[i]]
  ev_w_i <- ev_w_by_run[[i]]
  cap_rows <- list()
  pw_rows <- list()
  for (rg in regions_vec) {
    w_rg <- pw_w_i[pw_w_i$region == rg, ]
    f_rg <- matrix(0, length(POWER_TECH_KEYS), N_YR, dimnames = list(POWER_TECH_KEYS, NULL))
    for (k in seq_len(nrow(w_rg))) {
      f_rg <- f_rg + w_rg$w[k] * power_factor_arr[w_rg$scen_id[k], rg, , ]
    }
    # EV stocks follow their own bracket (EV reference model, oil index)
    ev_w_rg <- ev_w_i[ev_w_i$region == rg, ]
    f_rg[VEHICLE_TECHS$tech, ] <- 0
    for (k in seq_len(nrow(ev_w_rg))) {
      f_rg[VEHICLE_TECHS$tech, ] <- f_rg[VEHICLE_TECHS$tech, ] + ev_w_rg$w[k] * power_factor_arr[ev_w_rg$scen_id[k], rg, VEHICLE_TECHS$tech, ]
    }
    target_units <- sweep(f_rg, 2, pop_i[rg, ] * gdppc_i[rg, ], "*")
    # Storage: battery GWh = BATTERY_GWH_PER_GW x (PV + onshore + offshore GW);
    # EV batteries: one unit per class, GWh = pack kWh x million vehicles; the
    # vehicle rows are then dropped (no DSM of their own)
    ev_target <- target_units[VEHICLE_TECHS$tech, , drop = FALSE] * EV_PACK_KWH[VEHICLE_TECHS$tech]
    rownames(ev_target) <- VEHICLE_TECHS$unit_key
    target_units <- rbind(
      target_units[!rownames(target_units) %in% VEHICLE_TECHS$tech, , drop = FALSE],
      battery = BATTERY_GWH_PER_GW * colSums(target_units[BATTERY_SOURCE_TECHS, , drop = FALSE]),
      ev_target
    )
    anchor_units <- c(
      power_anchor_mat[rg, !colnames(power_anchor_mat) %in% VEHICLE_TECHS$tech],
      battery = BATTERY_GWH_PER_GW * sum(power_anchor_mat[rg, BATTERY_SOURCE_TECHS]),
      setNames(power_anchor_mat[rg, VEHICLE_TECHS$tech] * EV_PACK_KWH[VEHICLE_TECHS$tech], VEHICLE_TECHS$unit_key)
    )

    for (uk in rownames(target_units)) {
      lc <- POWER_LIFE_CLASSES[POWER_LIFE_CLASSES$sub_use == POWER_UNIT_CLASS[[uk]], ]
      donor <- lifetime_params[lifetime_params$sub_use == lc$donor_sub_use, ]
      # EV batteries: cohorts from IEA sales, aged with their own lifetime (no CEM splice)
      is_ev <- uk %in% VEHICLE_TECHS$unit_key
      age <- if (is_ev) ev_age_lookup[[rg]][[uk]] else power_age_lookup[[rg]][[lc$donor_sub_use]]
      if (is.null(age)) {
        age <- list(cohort_years = integer(0), shares = numeric(0))
      }
      res <- run_forward_dsm_fast(
        cohort_years = age$cohort_years,
        cohort_stocks_2024 = anchor_units[[uk]] * age$shares,
        target_stock = target_units[uk, ],
        mean_life = lc$mean_life,
        k = lc$weibull_k,
        mean_life_hist = if (is_ev) lc$mean_life else donor$mean_life[1],
        k_hist = if (is_ev) lc$weibull_k else donor$weibull_k[1],
        start_year = 2024L,
        end_year = FORECAST_END
      )
      cap_rows[[length(cap_rows) + 1L]] <- data.frame(
        run_id = i,
        region = rg,
        tech = uk,
        year = res$year,
        stock_units = res$total_stock, # GW (battery: GWh)
        inflow_units = res$production,
        outflow_units = res$waste,
        target_units = target_units[uk, ]
      )
      for (mg in colnames(power_mi_mat)) {
        mi <- power_mi_mat[uk, mg] / 1e6 # t/unit -> Mt/unit
        if (mi <= 0) {
          next
        }
        # EV batteries are reported under vehicles (machinery), not power
        pw_rows[[length(pw_rows) + 1L]] <- data.frame(
          region = rg,
          sub_use = if (is_ev) EV_CARVEOUT_SUB_USE else lc$sub_use,
          super_key = if (is_ev) "machinery" else "power",
          material_group = mg,
          year = res$year,
          total_stock_Mt = res$total_stock * mi,
          new_additions_Mt = res$new_additions * mi,
          replacement_Mt = res$replacement * mi,
          production_Mt = res$production * mi,
          waste_Mt = res$waste * mi,
          target_stock_Mt = target_units[uk, ] * mi
        )
      }
    }
  }
  cap_i <- do.call(rbind, cap_rows)
  pw_i <- do.call(rbind, pw_rows) |>
    group_by(region, sub_use, super_key, material_group, year) |>
    summarise(across(ends_with("_Mt"), sum), .groups = "drop") |>
    as.data.frame()

  out_list <- list()

  # Helper to emit a Kaya flow row. For non-metals carrier == reported mass, so
  # the *_Mt_pure columns mirror the headline columns and spill is 0.
  emit_flow <- function(rg, mg, key, M_Mt) {
    data.frame(
      run_id = i,
      region = rg,
      material_group = mg,
      material_key = key,
      year = yr_vec,
      total_inflow_Mt = M_Mt,
      in_use_stock_Mt = NA_real_,
      primary_consumption_Mt = M_Mt,
      secondary_supply_Mt = 0,
      primary_consumption_Mt_pure = M_Mt,
      secondary_supply_Mt_pure = 0,
      secondary_spilled_Mt = 0,
      not_recovered_Mt = NA_real_,
      not_recovered_Mt_pureMetal = NA_real_,
      new_additions_Mt = NA_real_,
      replacement_Mt = NA_real_,
      waste_Mt = NA_real_,
      new_additions_Mt_pure = NA_real_,
      replacement_Mt_pure = NA_real_,
      waste_Mt_pure = NA_real_,
      target_stock_Mt = NA_real_
    )
  }

  # -- Flows (biomass, fossil fuels): one equation ------------------------------
  # M(t) = M_2024 x population index x GDP-per-capita index x intensity index;
  # the intensity index moves from 1 (2024) to the run's ratio at a constant annual rate
  flow_ratio <- ie_i$ratio[match(flow_anchor$ie_key, ie_i$ie_key)]
  for (j in seq_len(nrow(flow_anchor))) {
    rg <- flow_anchor$region[j]
    M_Mt <- flow_anchor$M_2024_Mt[j] * driver[rg, ] * path_constant_rate(1, flow_ratio[j], yr_vec, TARGET_YEAR)
    out_list[[length(out_list) + 1L]] <- emit_flow(rg, flow_anchor$material_group[j], flow_anchor$material_key[j], M_Mt)
  }

  # -- Gold ore (flow, fixed 2024 WORLD intensity per world GDP) -----------------
  # Gold ore DMC is mostly mine extraction for a global market: each region keeps
  # its 2024 share of world gold ore, scaled by the WORLD GDP index (2024 = 1),
  # so faster-growing mining regions do not raise world gold ore per GDP
  world_gdp_idx_i <- colSums(pop0_vec * gdppc0_vec * pop_i[regions_vec, , drop = FALSE] * gdppc_i[regions_vec, , drop = FALSE]) /
    sum(pop0_vec * gdppc0_vec)
  for (j in seq_len(nrow(m_2024_gold))) {
    rg <- m_2024_gold$region[j]
    M_Mt <- m_2024_gold$M_2024_Mt[j] * world_gdp_idx_i
    out_list[[length(out_list) + 1L]] <- emit_flow(rg, "metal_gold", "Gold", M_Mt)
  }

  # -- Target stocks: one row per material x region x sub_use (stock_rows) --------
  # target = 2024 stock x population index x GDP-per-capita index x intensity index
  stock_ratio <- ie_i$ratio[match(stock_rows$ie_key, ie_i$ie_key)]
  target <- stock_rows$s2024 * driver[stock_rows$region, ] * outer(stock_ratio, yr_vec, \(r, y) path_constant_rate(1, r, y, TARGET_YEAR))

  # Growth transition (STOCK_GROWTH_BLEND_YRS): log stock growth = w x model + (1 - w) x
  # last observed rate (2023-2024), for the rows that have a historical rate
  g_model <- t(apply(log(cbind(stock_rows$s2024, target)), 1, diff))
  g_blend <- sweep(g_model, 2, w_growth_model, "*") + outer(stock_rows$g_hist, 1 - w_growth_model)
  has_hist <- !is.na(stock_rows$g_hist)
  target[has_hist, ] <- (stock_rows$s2024 * exp(t(apply(g_blend, 1, cumsum))))[has_hist, ]

  # Per-capita ceiling on construction stock (saturation), after the transition. Per region and year:
  # non-metallic minerals in buildings + civil, per person (t), without ceiling
  # (pc_free). Ceiling = max(the run's draw, the region's 2024 value). Above the
  # region's 2024 value the stock per person approaches the ceiling and flattens
  # (saturate_to_ceiling()). The yearly factor pc / pc_free multiplies the target
  # stock of buildings and civil, for minerals and for all metals.
  in_cap <- stock_rows$mat_key %in% CAP_MATKEYS
  in_cap_min <- in_cap & !stock_rows$is_metal
  cap_region <- stock_rows$region[in_cap_min]
  # Mt x 1e6 t/Mt / persons = t per person
  pc_2024 <- rowsum(stock_rows$s2024[in_cap_min], cap_region)[regions_vec, 1] * 1e6 / pop0_vec[regions_vec]
  pc_free <- rowsum(target[in_cap_min, ], cap_region)[regions_vec, ] * 1e6 / (pop0_vec[regions_vec] * pop_i[regions_vec, ])
  ceiling_pc <- pmax(stock_cap_vec[i], pc_2024)
  cap_f <- saturate_to_ceiling(pc_free, ceiling_pc, pc_2024) / pc_free
  cap_f[is.na(ceiling_pc), ] <- 1 # input matrix without a ceiling column
  target[in_cap, ] <- target[in_cap, ] * cap_f[stock_rows$region[in_cap], ]

  # -- DSM per stock row ------------------------------------------------------------
  sr_rows <- vector("list", nrow(stock_rows))
  for (j in seq_len(nrow(stock_rows))) {
    lp_row <- lp_i[lp_i$sub_use == stock_rows$sub_use[j], ]
    res <- run_forward_dsm_fast(
      cohort_years = stock_rows$cohort_years[[j]],
      cohort_stocks_2024 = stock_rows$cohort_stocks[[j]],
      target_stock = target[j, ],
      mean_life = lp_row$mean_life[1],
      k = lp_row$weibull_k[1],
      mean_life_hist = lp_row$mean_life_hist[1],
      k_hist = lp_row$k_hist[1],
      start_year = 2024L,
      end_year = FORECAST_END
    )
    sr_rows[[j]] <- data.frame(
      material_group = stock_rows$material_group[j],
      region = stock_rows$region[j],
      sub_use = stock_rows$sub_use[j],
      year = res$year,
      total_stock_Mt = res$total_stock,
      new_additions_Mt = res$new_additions,
      replacement_Mt = res$replacement,
      production_Mt = res$production,
      waste_Mt = res$waste,
      target_stock_Mt = target[j, ]
    )
  }
  # Power-sector end uses (built above) join the same end-of-life pools; EV battery
  # rows add to the vehicles rows (one row per material x region x end use x year)
  sr_all <- do.call(rbind, sr_rows)
  sr_all <- rbind(sr_all, pw_i[, names(sr_all)]) |>
    group_by(material_group, region, sub_use, year) |>
    summarise(across(ends_with("_Mt"), sum), .groups = "drop") |>
    as.data.frame()

  # -- Metals (Fe, Cu, Al, other non-Fe): end of life -----------------------------
  # Recycling only, no quality loss. Secondary cannot exceed demand; unabsorbed
  # scrap is recorded as spill (not silently dropped). Primary >= 0 by construction.
  # Reported base *_Mt columns are ore-equivalent (metal / grade);
  # matching *_Mt_pure columns keep metal mass.
  for (mg in unname(METAL_KEYS)) {
    sr <- merge(sr_all[sr_all$material_group == mg, ], recycling_by_run_metal[[mg]][[i]], by = c("region", "year"), all.x = TRUE)
    grade_traj <- grade_traj_metal[[mg]]
    recycling_rate <- sr$recycling_rate
    recycling_rate[is.na(recycling_rate)] <- 0

    prod_metal <- pmax(0, sr$production_Mt) # guard against DSM negatives
    waste_metal <- pmax(0, sr$waste_Mt)
    # End-of-life (allocate_eol): pool = rate x waste over the 8 end-uses per
    # region x year; secondary = min(pool, total demand), split by demand share;
    # surplus = pool - secondary (no trade). Room = demand for metals.
    eol <- allocate_eol(paste(sr$region, sr$year), prod_metal, waste_metal, recycling_rate, prod_metal)
    recovered <- eol$secondary
    spilled <- eol$surplus
    primary_metal <- eol$primary

    grade_safe <- pmax(grade_traj[as.character(sr$year)], 1e-6)

    out_list[[length(out_list) + 1L]] <- data.frame(
      run_id = i,
      region = sr$region,
      material_group = mg,
      material_key = SUB_USE_LABELS[sr$sub_use],
      year = sr$year,
      total_inflow_Mt = sr$replacement_Mt + sr$new_additions_Mt,
      in_use_stock_Mt = sr$total_stock_Mt,
      primary_consumption_Mt = primary_metal / grade_safe, # ore extracted
      secondary_supply_Mt = recovered / grade_safe, # ore avoided; recycled from end-of-life waste
      primary_consumption_Mt_pure = primary_metal,
      secondary_supply_Mt_pure = recovered,
      secondary_spilled_Mt = spilled / grade_safe, # recovered scrap beyond what current demand could absorb
      not_recovered_Mt = eol$not_recovered / grade_safe,
      not_recovered_Mt_pureMetal = eol$not_recovered,
      new_additions_Mt = sr$new_additions_Mt / grade_safe, # ore
      replacement_Mt = sr$replacement_Mt / grade_safe,
      waste_Mt = sr$waste_Mt / grade_safe,
      new_additions_Mt_pure = sr$new_additions_Mt, # metal
      replacement_Mt_pure = sr$replacement_Mt,
      waste_Mt_pure = sr$waste_Mt,
      target_stock_Mt = sr$target_stock_Mt
    )
  }

  # -- Non-metallic minerals: downcycling cascade ----------------------------------
  nm_sr <- merge(sr_all[sr_all$material_group == "nonmetallic_minerals", ], dow_i, by = c("region", "year"), all.x = TRUE)

  # End-of-life (allocate_eol): only residential, non-residential, civil
  # engineering and roads give and receive. Pool = sum of downcycling rate x
  # share_recovered_to_agg x waste over these sectors per region x year (the rest
  # of the waste is final waste: not_recovered); each sector's room caps the
  # secondary it can absorb; secondary = min(pool, total room), split by room
  # share; surplus = pool - secondary (no trade).
  is_bldg <- nm_sr$sub_use %in% c("residential", "non_residential")
  # Power-sector minerals (plants, foundations) give and receive like civil engineering
  is_civil <- nm_sr$sub_use %in% c("civil_engineering", POWER_LIFE_CLASSES$sub_use)
  is_roads <- nm_sr$sub_use == "roads"
  demand_nm <- pmax(0, nm_sr$production_Mt)
  waste_nm <- pmax(0, nm_sr$waste_Mt)
  rate_nm <- ifelse(is_bldg | is_civil | is_roads, tidyr::replace_na(nm_sr$downcycling_rate, 0) * sc_i$share_recovered_to_agg, 0)
  room_share <- ifelse(
    is_bldg,
    sc_i$max_secondary_build_civil * sc_i$share_concrete_buildings * sc_i$share_agg_concrete,
    ifelse(
      is_civil,
      sc_i$max_secondary_build_civil * sc_i$share_concrete_civil * sc_i$share_agg_concrete,
      ifelse(is_roads, sc_i$max_secondary_roads * sc_i$share_granular_road, 0)
    )
  )
  eol <- allocate_eol(paste(nm_sr$region, nm_sr$year), demand_nm, waste_nm, rate_nm, room_share * demand_nm)
  recovered <- eol$secondary
  spilled <- eol$surplus
  nm_sr$production_Mt <- eol$primary

  out_list[[length(out_list) + 1L]] <- data.frame(
    run_id = i,
    region = nm_sr$region,
    material_group = "nonmetallic_minerals",
    material_key = SUB_USE_LABELS[nm_sr$sub_use],
    year = nm_sr$year,
    total_inflow_Mt = nm_sr$replacement_Mt + nm_sr$new_additions_Mt,
    in_use_stock_Mt = nm_sr$total_stock_Mt,
    primary_consumption_Mt = nm_sr$production_Mt,
    secondary_supply_Mt = recovered,
    primary_consumption_Mt_pure = nm_sr$production_Mt, # carrier == mass (no ore conv.)
    secondary_supply_Mt_pure = recovered,
    secondary_spilled_Mt = spilled,
    not_recovered_Mt = eol$not_recovered,
    not_recovered_Mt_pureMetal = eol$not_recovered, # carrier == mass (no ore conv.)
    new_additions_Mt = nm_sr$new_additions_Mt,
    replacement_Mt = nm_sr$replacement_Mt,
    waste_Mt = nm_sr$waste_Mt,
    new_additions_Mt_pure = nm_sr$new_additions_Mt, # carrier == mass (no ore conv.)
    replacement_Mt_pure = nm_sr$replacement_Mt,
    waste_Mt_pure = nm_sr$waste_Mt,
    target_stock_Mt = nm_sr$target_stock_Mt
  )

  out <- bind_rows(out_list)

  # UNEP 2024 anchor (STEP 4b): constant factor per stock material; 1 for the flows
  out$primary_consumption_Mt_raw <- out$primary_consumption_Mt
  out$primary_consumption_Mt <- out$primary_consumption_Mt * dplyr::coalesce(unname(anchor_k[paste(out$material_group, out$region)]), 1)

  # SSP blend used by this run -- exact reconstruction of pop_i/gdppc_i
  # requires only the first three values; ssp_label = closest SSP (STEP 4)
  out$ssp_lo <- ssp_lo_vec[i]
  out$ssp_hi <- ssp_hi_vec[i]
  out$ssp_share_lo <- ssp_share_lo_vec[i]
  out$ssp_label <- ssp_label_vec[i]

  # Per-run physical-sanity flags (kept, not filtered) -> screen pathological
  # runs downstream before SHAP/Sobol rather than letting them contaminate.
  out$run_neg_primary <- any(out$primary_consumption_Mt < -1e-9, na.rm = TRUE)
  out$run_total_spill_Mt <- sum(out$secondary_spilled_Mt, na.rm = TRUE)

  # Per-capita ceiling on construction stock: one row per region (t per person)
  ceiling_i <- data.frame(
    run_id = i,
    region = regions_vec,
    cap_draw = stock_cap_vec[i],
    pc_2024 = unname(pc_2024),
    pc_2060_uncapped = unname(pc_free[, N_YR]),
    pc_2060_capped = unname(rowsum(target[in_cap_min, N_YR], cap_region)[regions_vec, 1] * 1e6 / (pop0_vec[regions_vec] * pop_i[regions_vec, N_YR])),
    f = unname(cap_f[, N_YR]) # factor in the last year (< 1: the ceiling slows the stock)
  )
  list(main = out, cap = cap_i, ceiling = ceiling_i)
}


# =============================================================================
# STEP 6: Parallel execution
# =============================================================================
cat("\nSTEP 6: Run", N_RUNS, "simulations\n")

options(future.globals.maxSize = 2 * 1024^3) # 2 GiB; default is 500 MiB
if (.Platform$OS.type == "windows") {
  future::plan(multisession, workers = max(1, parallel::detectCores() - 1))
} else {
  future::plan(multicore, workers = max(1, parallel::detectCores() - 1))
}
cat("  Workers:", future::nbrOfWorkers(), "\n")

POWER_LABELS <- POWER_LIFE_CLASSES$label

# Runs are processed in chunks of CHUNK_SIZE so the full result table (~3.7 GB
# per 1,000 runs in memory) is never held at once: each chunk is appended to
# mc_results.parquet / mc_power_capacity.csv, and only the small per-run
# summaries needed by the STEP 7/7b checks are kept.
CHUNK_SIZE <- 1000L
run_chunks <- split(seq_len(N_RUNS), ceiling(seq_len(N_RUNS) / CHUNK_SIZE))
unlink(file.path(MC_OUT_DIR, "mc_power_capacity.csv"))
pq_sink <- arrow::FileOutputStream$create(file.path(MC_OUT_DIR, "mc_results.parquet"))
pq_writer <- NULL
n_rows_written <- 0
spill_runs <- list()
power_materials <- list()
power_capacity_2025 <- list()
power_stock_share <- list()
stock_ceiling <- list()
n_neg_stock <- 0
n_neg_cap <- 0

t0 <- proc.time()
for (k in seq_along(run_chunks)) {
  cat(sprintf("  Chunk %d/%d (runs %d-%d)  %s\n", k, length(run_chunks), min(run_chunks[[k]]), max(run_chunks[[k]]), format(Sys.time(), "%H:%M:%S")))
  results_list <- furrr::future_map(run_chunks[[k]], run_one, .options = furrr_options(seed = TRUE), .progress = TRUE)
  results <- bind_rows(lapply(results_list, `[[`, "main"))
  power_capacity <- bind_rows(lapply(results_list, `[[`, "cap"))
  stock_ceiling[[k]] <- bind_rows(lapply(results_list, `[[`, "ceiling"))
  rm(results_list)

  # Append chunk to the parquet file (schema fixed by the first chunk)
  tbl <- arrow::arrow_table(results)
  if (is.null(pq_writer)) {
    pq_schema <- tbl$schema
    pq_writer <- arrow::ParquetFileWriter$create(pq_schema, pq_sink, properties = arrow::ParquetWriterProperties$create(names(pq_schema)))
  }
  pq_writer$WriteTable(tbl$cast(pq_schema), chunk_size = 1024^2)
  n_rows_written <- n_rows_written + nrow(results)
  rm(tbl)
  readr::write_csv(power_capacity, file.path(MC_OUT_DIR, "mc_power_capacity.csv"), append = k > 1)

  # Per-chunk pieces for STEP 7 / 7b
  spill_runs[[k]] <- results |> dplyr::distinct(run_id, run_total_spill_Mt)
  # Stocks / inflows / waste in metal mass for metals; primary / secondary ore-equivalent
  power_materials[[k]] <- results |>
    filter(material_key %in% POWER_LABELS) |>
    group_by(run_id, region, material_group, year) |>
    summarise(
      in_use_stock_Mt = sum(in_use_stock_Mt),
      total_inflow_Mt = sum(total_inflow_Mt),
      waste_Mt_pure = sum(waste_Mt_pure),
      primary_consumption_Mt = sum(primary_consumption_Mt),
      secondary_supply_Mt = sum(secondary_supply_Mt),
      .groups = "drop"
    )
  power_capacity_2025[[k]] <- power_capacity |> filter(year == DSM_START)
  power_stock_share[[k]] <- results |>
    filter(
      year %in% c(DSM_START, FORECAST_END),
      material_group %in% STOCK_GROUPS
    ) |>
    group_by(run_id, year, material_group) |>
    summarise(share = sum(in_use_stock_Mt[material_key %in% POWER_LABELS]) / sum(in_use_stock_Mt, na.rm = TRUE), .groups = "drop")
  n_neg_stock <- n_neg_stock + sum(results$in_use_stock_Mt < -1e-9, na.rm = TRUE)
  n_neg_cap <- n_neg_cap + sum(power_capacity$stock_units < -1e-9)
  rm(results, power_capacity)
  gc()
}
pq_writer$Close()
pq_sink$close()
elapsed <- (proc.time() - t0)["elapsed"]
cat(sprintf("  Done in %.0f s (%.3f s/run)\n", elapsed, elapsed / N_RUNS))

power_materials <- bind_rows(power_materials)
power_capacity_2025 <- bind_rows(power_capacity_2025)
power_stock_share <- bind_rows(power_stock_share)


# =============================================================================
# STEP 7: Save
# =============================================================================
cat("\nSTEP 7: Save\n")
cat("  Saved:", n_rows_written, "rows to", file.path(MC_OUT_DIR, "mc_results.parquet"), "\n")

# Quick spill audit -> if non-trivial, recycling/downcycling params are
# saturating demand and their sensitivity contribution is suspect.
spill_summary <- bind_rows(spill_runs) |>
  dplyr::summarise(
    runs_with_spill = sum(run_total_spill_Mt > 1e-6),
    median_spill_Mt = median(run_total_spill_Mt),
    max_spill_Mt = max(run_total_spill_Mt)
  )
cat(sprintf(
  "  Spill: %d/%d runs >0 | median %.3f Mt | max %.3f Mt\n",
  spill_summary$runs_with_spill,
  N_RUNS,
  spill_summary$median_spill_Mt,
  spill_summary$max_spill_Mt
))

# Per-capita ceiling on construction stock (non-metallic minerals, t per person):
# one row per run x region; f < 1 where the ceiling binds
stock_ceiling <- bind_rows(stock_ceiling)
readr::write_csv(stock_ceiling, file.path(MC_OUT_DIR, "cap_binding.csv"))
cat("  Saved:", file.path(MC_OUT_DIR, "cap_binding.csv"), "\n")
cat("  Construction-stock ceiling: share of runs where it binds, by region\n")
print(as.data.frame(stock_ceiling |> group_by(region) |> summarise(share_binding = mean(f < 1), median_f = median(f), min_f = min(f), .groups = "drop")))


# =============================================================================
# STEP 7b: Power-sector outputs and checks
# =============================================================================
cat("\nSTEP 7b: Power-sector outputs and checks\n")

readr::write_csv(power_materials, file.path(MC_OUT_DIR, "mc_power_materials.csv"))
readr::write_csv(run_power_link, file.path(MC_OUT_DIR, "mc_power_run_link.csv"))
readr::write_csv(run_power_bracket, file.path(MC_OUT_DIR, "mc_power_run_brackets.csv"))
readr::write_csv(run_ev_bracket, file.path(MC_OUT_DIR, "mc_ev_run_brackets.csv"))
cat("  Saved: mc_power_capacity.csv, mc_power_materials.csv, mc_power_run_link.csv, mc_power_run_brackets.csv\n")

# Check 1: 2025 world capacity vs the input file
cat("\n  [Check 1] 2025 world capacity (GW; battery GWh): input file vs model\n")
print(
  readr::read_csv("Parameters/Simulation/power_capacity_check_2025.csv", show_col_types = FALSE) |>
    full_join(
      power_capacity_2025 |>
        group_by(run_id, tech) |>
        summarise(units = sum(stock_units), .groups = "drop") |>
        group_by(tech) |>
        summarise(model_2025_median = median(units), .groups = "drop"),
      by = "tech"
    ) |>
    mutate(across(-tech, ~ round(.x, 1))) |>
    as.data.frame()
)
cat(sprintf(
  "  2025 battery anchor (GWh, world): stationary %.0f | %s\n",
  BATTERY_GWH_PER_GW * sum(power_anchor_mat[, BATTERY_SOURCE_TECHS]),
  paste(VEHICLE_TECHS$unit_key, round(colSums(power_anchor_mat[, VEHICLE_TECHS$tech, drop = FALSE]) * EV_PACK_KWH[VEHICLE_TECHS$tech]), collapse = " | ")
))

# Check 2: power-sector share of total in-use stock, by material group
cat("\n  [Check 2] Power-sector share of world in-use stock (p05 / median / p95 across runs)\n")
print(
  power_stock_share |>
    group_by(year, material_group) |>
    summarise(
      p05 = scales::percent(quantile(share, 0.05), 0.1),
      median = scales::percent(median(share), 0.1),
      p95 = scales::percent(quantile(share, 0.95), 0.1),
      .groups = "drop"
    ) |>
    as.data.frame()
)

# Check 3: correlation across runs, world fossil index vs cumulative power-sector inflows
cum_power_inflow <- power_materials |>
  group_by(run_id, material_group) |>
  summarise(cum_inflow_Mt = sum(total_inflow_Mt), .groups = "drop") |>
  bind_rows(
    power_materials |>
      group_by(run_id) |>
      summarise(cum_inflow_Mt = sum(total_inflow_Mt), .groups = "drop") |>
      mutate(material_group = "all")
  ) |>
  inner_join(run_power_link, by = "run_id")
cat(
  "\n  [Check 3] Correlation across runs: world fossil index vs cumulative",
  DSM_START,
  "-",
  FORECAST_END,
  "power-sector inflow (expected < 0)\n"
)
print(
  cum_power_inflow |>
    group_by(material_group) |>
    summarise(
      pearson = round(cor(fossil_index_world, cum_inflow_Mt), 3),
      spearman = round(cor(fossil_index_world, cum_inflow_Mt, method = "spearman"), 3),
      .groups = "drop"
    ) |>
    as.data.frame()
)
# Check 4: no negative stocks (counted per chunk in STEP 6)
cat("\n  [Check 4] Negative in-use stock rows:", n_neg_stock, "| negative capacity rows:", n_neg_cap, "\n")
if (n_neg_stock + n_neg_cap > 0) {
  warning("Negative stocks found -- see Check 4")
}
cat("\n=== MC run complete ===\n")

# EoF
