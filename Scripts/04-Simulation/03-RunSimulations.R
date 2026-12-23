## =============================================================================
## 03-RunSimulations.R
## Monte Carlo runner. Reads LHS draws, 2024 intensities and bounds from 01 + static
## data, rebuilds all trajectories upfront, runs N_RUNS simulations in parallel.
##
## Arguments (Rscript Scripts/04-Simulation/03-RunSimulations.R <matrix> <folder>):
##   1. input matrix of draws (default Parameters/Simulation/mc_input_matrix.csv)
##   2. output folder (default Results/MC)
## Every other runner (03b-RunGroupSimulations.R) builds its own draws and calls
## this script with these two arguments, so there is one copy of the model.
##
## Flow model:         fossil fuels (Kaya: population x GDP per capita x intensity
##                     per GDP); biomass (population x consumption per capita,
##                     no GDP term; "Other biomass" fixed per capita); gold ore
##                     (metal_gold, fixed 2024 intensity per GDP)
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
##
## Intensity endpoints (biomass: per-capita endpoints) are region-specific: endpoint = int_2024 * ratio, with
## ratio = min + u * (max - min) from each region's own bounds (01-Sampling.R),
## u shared by all regions; reached at target_year (smoothstep, log-linear).
## Sampled flow intensities (crops, grazed biomass, wood, coal, gas, oil) leave
## 2024 with the slope that continues the region's 2014-2024 growth of the flow,
## lm(log(DMC_Mt) ~ year), net of the run's 2025 driver growth (Hermite start,
## as stocks); the endpoint is unchanged. "Other biomass" (per capita) and
## "Other fossil fuels" (per GDP) keep their 2024 value, also where the region's
## 2024 DMC is negative (net exporter).
## Target-stock growth blends from the historical 2024 rate into the Kaya rate
## over STOCK_GROWTH_BLEND_YRS (00-Parameters.R) to avoid a seam jump in flows.
## Per-capita ceiling on construction stock (STOCK_PC_CAP_CONSTRUCTION, sampled,
## t per person): per run x region, if the 2060 target stock of non-metallic
## minerals in the four construction sub_uses per person exceeds
## max(ceiling, the region's 2024 value), the 2060 stock-intensity ratio of
## buildings and civil (minerals and metals) is scaled down by the same factor f.
## Output: <output folder>/cap_binding.csv (run_id, region, cap_draw, pc_2024,
##   pc_2060_uncapped, pc_2060_capped, f)
##
## Power sector (inputs from 02-PowerSector.R; no new sampled parameters):
##   the run's coal/gas/oil draws -> fossil index -> bracketing scenarios of one
##   reference model (POWER_REFERENCE_MODEL, any SSP) -> capacity path (GW) per
##   region x tech and 2060 warming;
##   batteries = BATTERY_GWH_PER_GW x (PV + wind) GW + EV pack kWh x BEV stock
##   (million vehicles; oil index among EV_REFERENCE_MODEL scenarios). One DSM per technology
##   (fixed lifetimes), materials = units x fixed t/unit, reported as 4 extra
##   end uses ("Power: ...") of the metal groups and nonmetallic_minerals,
##   pooled with the other end uses for recycling / downcycling. EV battery
##   material is added to the "Vehicles" end use instead (not power). The 2025
##   power-sector stock is carved out of the civil-engineering base stock
##   (EV battery part: vehicles).
##   Extra outputs (<output folder>): mc_power_capacity.csv, mc_power_materials.csv,
##   mc_power_run_link.csv (run fossil index + 2060 warming), mc_power_run_brackets.csv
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
BIOMASS_LABEL <- c(
  "crops" = "Crops",
  "grazed_biomass" = "Grazed biomass and fodder crops",
  "other_biomass" = "Other biomass",
  "wood" = "Wood"
)
FOSSIL_LABEL <- c("coal" = "Coal", "gas" = "Natural Gas", "oil" = "Petroleum", "other_fossil" = "Other fossil fuels")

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

# mat_key (Excel super_category) -> sub_uses belonging to it
SUB_USE_BY_MATKEY <- list(
  "buildings" = c("residential", "non_residential"),
  "civil" = c("roads", "civil_engineering"),
  "sl_products" = c("durables", "packaging"),
  "machinery" = c("machinery_group", "vehicles_group")
)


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

# Region x material 2024 intensity (kg/$ PPP; biomass: kg per person; 01-Sampling.R Step 0)
intensity_2024 <- readr::read_csv("Parameters/Simulation/intensity_2024.csv", show_col_types = FALSE)
biomass_bounds <- intensity_2024 |> filter(material_group == "biomass") |> dplyr::select(region, mat_key, int_2024 = int_2024_pc)
fossil_bounds <- intensity_2024 |> filter(material_group == "fossil_fuels") |> dplyr::select(region, mat_key, int_2024)
metal_bounds <- intensity_2024 |> filter(material_group == "metal_ores") |> dplyr::select(region, mat_key, int_2024)
nonmet_bounds <- intensity_2024 |> filter(material_group == "nonmetallic_minerals") |> dplyr::select(region, mat_key, int_2024)

# Recycling rates (collection/EOL fraction) per stock metal: Fe and other non-Fe
# Fe from Recycling_rate_Fe; Cu, Al and other non-Fe from their EOL-RR columns
recycling_raw <- readxl::read_excel(RECYCLING_FILE, sheet = "Recycling_EOL") |>
  dplyr::filter(!stringr::str_detect(Region, "—"))
if (!"OtherNonFE EOL-RR" %in% names(recycling_raw)) {
  stop("Recycling_Assumptions.xlsx (sheet Recycling_EOL) is missing column OtherNonFE EOL-RR")
}
recycling_now_metal <- list(
  metal_fe = recycling_raw |> dplyr::select(region = Region, rate_now = Recycling_rate_Fe),
  metal_cu = recycling_raw |> dplyr::select(region = Region, rate_now = `Copper EOL-RR`),
  metal_al = recycling_raw |> dplyr::select(region = Region, rate_now = `Aluminum EOL-RR`),
  metal_othernonfe = recycling_raw |> dplyr::select(region = Region, rate_now = `OtherNonFE EOL-RR`)
)

# Downcycling (non-metallic minerals): one 2024 anchor per region, shared by the
# four giving/receiving sectors (residential, non-residential, civil engineering, roads)
downcycling_now <- readxl::read_excel(RECYCLING_FILE, sheet = "Downcycling") |>
  dplyr::select(region = Region, rate_now = `Downcycling rate`) |>
  dplyr::filter(!stringr::str_detect(region, "—"))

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
      Material_group == "Biomass" &
        !(material_category %in% c(unname(BIOMASS_LABEL), "Crop Residues")) ~ "Other biomass",
      Material_group == "Fossil fuels" & !(material_category %in% unname(FOSSIL_LABEL)) ~ "Other fossil fuels",
      T ~ material_category
    )
  ) %>%
  group_by(Region, year, Material_group, material_category) %>%
  summarise(DMC_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop")

# 2024 mass anchors for the Kaya flow materials
anchor_year <- max(unep_dmc$year[unep_dmc$year <= 2024L])
m_2024_biomass <- unep_dmc |>
  filter(year == anchor_year, material_category %in% c(unname(BIOMASS_LABEL), "Crop Residues")) |>
  dplyr::select(region = Region, unep_label = material_category, M_2024_Mt = DMC_Mt)
m_2024_fossil <- unep_dmc |>
  filter(year == anchor_year, material_category %in% unname(FOSSIL_LABEL)) |>
  mutate(mat_key = names(FOSSIL_LABEL)[match(material_category, FOSSIL_LABEL)]) |>
  dplyr::select(region = Region, mat_key, M_2024_Mt = DMC_Mt)

# Historical growth of each sampled flow, per region: slope of
# lm(log(DMC_Mt) ~ year) over 2014-2024. In STEP 5 the flow-intensity path
# leaves 2024 with the slope that continues this growth (Hermite start, as
# stocks): g_flow = historical log-growth of the flow - the run's 2025
# log-growth of its driver (population for biomass, GDP for fossil).
# Not for "Other biomass" / "Other fossil fuels" (fixed index); crop residues
# follow the crops index.
flow_growth_hist <- unep_dmc |>
  filter(year %in% 2014:2024, material_category %in% c(unname(BIOMASS_LABEL), unname(FOSSIL_LABEL))) |>
  mutate(
    mat_key = if_else(
      Material_group == "Biomass",
      names(BIOMASS_LABEL)[match(material_category, BIOMASS_LABEL)],
      names(FOSSIL_LABEL)[match(material_category, FOSSIL_LABEL)]
    )
  ) |>
  filter(!mat_key %in% c("other_biomass", "other_fossil")) |>
  group_by(region = Region, mat_key) |>
  summarise(
    n_pos = sum(DMC_Mt > 0, na.rm = TRUE),
    g_hist = if (n_pos[1] == 11L) unname(coef(lm(log(DMC_Mt) ~ year))[2]) else NA_real_,
    .groups = "drop"
  )
cat("  Flow growth 2014-2024 (log per year), region x material:\n")
print(flow_growth_hist |> mutate(g_hist = round(g_hist, 4)) |> dplyr::select(-n_pos) |> tidyr::pivot_wider(names_from = mat_key, values_from = g_hist) |> as.data.frame())
if (anyNA(flow_growth_hist$g_hist)) {
  cat("  Note: no historical growth (a year of 2014-2024 without positive consumption), start slope set to 0 for:",
    paste(paste(flow_growth_hist$region, flow_growth_hist$mat_key)[is.na(flow_growth_hist$g_hist)], collapse = ", "), "\n")
}
flow_growth_vec <- setNames(flow_growth_hist$g_hist, paste(flow_growth_hist$region, flow_growth_hist$mat_key))

# Gold ore: a flow with fixed 2024 world intensity per world GDP, regional 2024
# shares held (no stock, recycling or grade); 2024 gold ore DMC from the non-Fe split (01-PrepareData/07)
m_2024_gold <- readr::read_csv("Parameters/MaterialFlows/nonfe_split_region.csv", show_col_types = FALSE) |>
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

stock_2024_sub <- stock_2024_raw |>
  dplyr::select(material, region, sub_use, stock_Mt) |>
  split(~material) |>
  lapply(function(md) split(md, ~region) |> lapply(function(rd) setNames(rd$stock_Mt, rd$sub_use)))

# Historical 2024 stock log-growth, log(S_2024 / S_2023), from the historical DSM
# -> nested lookup [material][region][sub_use]; anchors the seam blend (STEP 5)
stock_growth_hist <- readr::read_csv(
  "Parameters/Intermediate/stock_trajectory_subenduse.csv",
  show_col_types = FALSE
) |>
  filter(year %in% c(2023L, 2024L)) |>
  dplyr::select(material, region = Region, sub_use, year, stock_Mt) |>
  tidyr::pivot_wider(names_from = year, values_from = stock_Mt, names_prefix = "S_") |>
  mutate(g_hist = log(S_2024 / S_2023)) |>
  filter(is.finite(g_hist))
stock_growth_hist_sub <- stock_growth_hist |>
  split(~material) |>
  lapply(function(md) split(md, ~region) |> lapply(function(rd) setNames(rd$g_hist, rd$sub_use)))

# Weight on model (Kaya) stock growth per YEARS_DSM: linear over STOCK_GROWTH_BLEND_YRS
w_growth_model <- pmin(1, (YEARS_DSM - 2024L) / (STOCK_GROWTH_BLEND_YRS + 1L))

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

# Lookup: list[region][sub_use] = list(cohort_years, cohort_stocks)
build_age_lookup <- function(material_label) {
  df <- age_profile_raw |> filter(material == material_label)
  out <- list()
  for (rg in unique(df$region)) {
    out[[rg]] <- list()
    for (su in unique(df$sub_use[df$region == rg])) {
      sub <- df |> filter(region == rg, sub_use == su) |> arrange(cohort_year)
      out[[rg]][[su]] <- list(
        cohort_years = as.integer(sub$cohort_year),
        cohort_stocks = as.numeric(sub$surviving_stock_Mt)
      )
    }
  }
  out
}
# Metals: one lookup per material_group (metal_fe, metal_cu, metal_al, metal_othernonfe)
age_lookup_metal <- lapply(setNames(names(METAL_KEYS), METAL_KEYS), build_age_lookup)
age_lookup_nonmet <- build_age_lookup("Non-metallic minerals")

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

# Collect the single global [0,1] draw per material into long format
collect_u <- function(mc, prefix, suffix, mat_keys) {
  cols <- paste0(prefix, mat_keys, suffix)
  mc |>
    dplyr::select(run_id, all_of(cols)) |>
    tidyr::pivot_longer(-run_id, names_to = "col", values_to = "u_global") |>
    mutate(mat_key = stringr::str_remove(stringr::str_remove(col, paste0("^", prefix)), paste0(suffix, "$"))) |>
    dplyr::select(run_id, mat_key, u_global)
}

# Endpoint intensity:  endpoint = int_2024 * ratio, ratio = min + u * (max - min)
#   u         = one draw per material, shared by all regions for the run
#   [min,max] = the region's OWN ratio bounds (endpoint / 2024)
#   flows (ratio_bounds has an `ssp` column): ratio computed with the same u
#   under both bracketing SSPs' bounds, blended linearly by ssp_share_lo
build_endpoints <- function(bounds, ratio_bounds, mc, prefix, suffix, fixed_keys = character(0)) {
  mat_keys <- setdiff(sort(unique(bounds$mat_key)), fixed_keys)
  if (length(mat_keys) == 0) {
    return(NULL)
  }

  u_global <- collect_u(mc, prefix, suffix, mat_keys)

  if ("ssp" %in% names(ratio_bounds)) {
    ratio_df <- u_global |>
      left_join(ssp_bracket, by = "run_id") |>
      left_join(
        ratio_bounds |> dplyr::select(region, mat_key, ssp_lo = ssp, min_lo = ratio_min, max_lo = ratio_max),
        by = c("mat_key", "ssp_lo"),
        relationship = "many-to-many"
      ) |>
      left_join(
        ratio_bounds |> dplyr::select(region, mat_key, ssp_hi = ssp, min_hi = ratio_min, max_hi = ratio_max),
        by = c("region", "mat_key", "ssp_hi")
      ) |>
      mutate(
        ratio = ssp_share_lo *
          (min_lo + u_global * (max_lo - min_lo)) +
          (1 - ssp_share_lo) * (min_hi + u_global * (max_hi - min_hi))
      )
  } else {
    ratio_df <- u_global |>
      left_join(
        ratio_bounds |> dplyr::select(region, mat_key, ratio_min, ratio_max),
        by = "mat_key",
        relationship = "many-to-many"
      ) |>
      mutate(ratio = ratio_min + u_global * (ratio_max - ratio_min))
  }

  sampled <- bounds |>
    filter(mat_key %in% mat_keys) |>
    left_join(ratio_df |> dplyr::select(run_id, region, mat_key, ratio), by = c("region", "mat_key")) |>
    mutate(endpoint = int_2024 * ratio) |>
    dplyr::select(run_id, region, mat_key, int_2024, endpoint)
  if (anyNA(sampled$endpoint)) {
    stop(
      "Missing ratio bounds for: ",
      paste(unique(paste(sampled$region, sampled$mat_key)[is.na(sampled$endpoint)]), collapse = ", ")
    )
  }

  # Fixed materials: endpoint frozen at 2024 value for every run
  if (length(fixed_keys) > 0) {
    fixed <- bounds |>
      filter(mat_key %in% fixed_keys) |>
      tidyr::crossing(run_id = seq_len(nrow(mc))) |>
      mutate(endpoint = int_2024) |>
      dplyr::select(run_id, region, mat_key, int_2024, endpoint)
    sampled <- bind_rows(sampled, fixed)
  }
  sampled
}

ep_biomass <- build_endpoints(
  biomass_bounds,
  flow_ratio_bounds |> filter(material_group == "biomass"),
  mc_input_matrix,
  "intensity_",
  "_global",
  fixed_keys = "other_biomass"
) |>
  mutate(material_group = "biomass")

ep_fossil <- build_endpoints(
  fossil_bounds,
  flow_ratio_bounds |> filter(material_group == "fossil_fuels"),
  mc_input_matrix,
  "intensity_",
  "_global",
  fixed_keys = "other_fossil"
) |>
  mutate(material_group = "fossil_fuels")

ep_metal <- build_endpoints(
  metal_bounds,
  stock_ratio_bounds |> filter(material_group == "metal_ores"),
  mc_input_matrix,
  "intensity_",
  "_metalOres_global"
) |>
  mutate(material_group = "metal_ores")

ep_nonmet <- build_endpoints(
  nonmet_bounds,
  stock_ratio_bounds |> filter(material_group == "nonmetallic_minerals"),
  mc_input_matrix,
  "intensity_",
  "_nonMetallic_global",
  fixed_keys = c("sl_products", "machinery")
) |>
  mutate(material_group = "nonmetallic_minerals")

intensity_ep <- bind_rows(ep_biomass, ep_fossil, ep_metal, ep_nonmet)
intensity_by_run <- split(intensity_ep, intensity_ep$run_id)

# -- Power sector: fossil draws -> bracketing emissions scenarios -------------
# No new draws. Under EACH of the run's two SSPs, its 2060 coal/gas/oil ratios
# (same u as the flows, that SSP's own bounds) are averaged with the region's
# 2024 fossil energy shares -> fossil index. The two scenarios of the power
# reference model (POWER_REFERENCE_MODEL, any SSP) whose index brackets it are
# interpolated linearly (clamped at the ends); the two SSP results are blended
# with the run's SSP weights. Regional index -> capacity path; world index (2024
# energy weights) -> 2060 warming. EV stocks: same rule with the run's oil ratio
# (oil index) among the scenarios of EV_REFERENCE_MODEL.
power_shares <- readr::read_csv("Parameters/Simulation/power_fossil_shares.csv", show_col_types = FALSE)
power_scen_index <- readr::read_csv("Parameters/Simulation/power_scenario_index.csv", show_col_types = FALSE)
power_scenarios <- readr::read_csv("Parameters/Simulation/power_scenarios.csv", show_col_types = FALSE)

run_fossil_side <- collect_u(mc_input_matrix, "intensity_", "_global", c("coal", "gas", "oil")) |>
  left_join(ssp_bracket, by = "run_id") |>
  tidyr::pivot_longer(c(ssp_lo, ssp_hi), names_to = "side", values_to = "ssp") |>
  mutate(side_share = if_else(side == "ssp_lo", ssp_share_lo, 1 - ssp_share_lo)) |>
  inner_join(
    flow_ratio_bounds |>
      filter(material_group == "fossil_fuels") |>
      dplyr::select(region, mat_key, ssp, ratio_min, ratio_max),
    by = c("mat_key", "ssp"),
    relationship = "many-to-many"
  ) |>
  inner_join(power_shares |> dplyr::select(region, mat_key = fuel, share, world_weight), by = c("region", "mat_key")) |>
  group_by(run_id, side, ssp, side_share, region, world_weight) |>
  summarise(
    fossil_index = sum(share * (ratio_min + u_global * (ratio_max - ratio_min))),
    # the run's oil ratio alone -> brackets the EV stocks
    oil_index = sum((mat_key == "oil") * (ratio_min + u_global * (ratio_max - ratio_min))),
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

# World bracket -> 2060 median warming (power reference model's scenarios)
run_power_world <- run_fossil_side |>
  group_by(run_id, side, ssp, side_share) |>
  summarise(fossil_index = sum(world_weight * fossil_index), .groups = "drop") |>
  cross_join(
    power_scenarios |>
      filter(!is.na(t_2060), scen_id %in% power_ref_scen) |>
      dplyr::select(scen_id, scen_index = fossil_index_world, t_2060)
  ) |>
  group_by(run_id, side, ssp, side_share, fossil_index) |>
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
    t_lo = t_2060[scen_id == scen_lo],
    t_hi = t_2060[scen_id == scen_hi],
    .groups = "drop"
  ) |>
  mutate(
    w_hi = if_else(idx_hi > idx_lo, (fossil_index - idx_lo) / (idx_hi - idx_lo), 0),
    t_side = t_lo + w_hi * (t_hi - t_lo)
  )

run_power_link <- run_power_world |>
  group_by(run_id) |>
  summarise(fossil_index_world = sum(side_share * fossil_index), t_2060 = sum(side_share * t_side), .groups = "drop")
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

# -- Recycling endpoints + trajectories (convergence with smoothstep ramp) -----
recyc_conv_yr <- param_draws |> transmute(run_id, recyc_convergence_yr = as.integer(round(recyc_convergence_yr)))

# Endpoint rate: region-specific, never below the region's 2024 rate. With the
# run's draw u (recycling_rate_fe / _cu / _al / _othernonfe, downcycling; shared
# by all regions, SSP-independent) and the workbook central and max:
#   lo_r = rate_now_r, mid_r = max(central, rate_now_r), hi_r = max(max, rate_now_r)
#   endpoint_r = lo_r + 2u (mid_r - lo_r)            if u < 0.5
#              = mid_r + 2(u - 0.5) (hi_r - mid_r)   otherwise
# (the workbook min is not used for these five parameters).
# Each region ramps from its own 2024 rate to that endpoint by
# recyc_convergence_yr, holds after.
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
    mutate(
      mid_r = pmax(G_central, rate_now),
      hi_r = pmax(G_max, rate_now),
      recycling_endpoint = if_else(u < 0.5, rate_now + 2 * u * (mid_r - rate_now), mid_r + 2 * (u - 0.5) * (hi_r - mid_r))
    )
  ep |>
    tidyr::crossing(year = YEARS_DSM) |>
    mutate(
      # Smoothstep ease (zero slope at both 2024 and recyc_convergence_yr)
      # instead of a linear-ramp-then-flat step -- a slope kink at the
      # convergence year would otherwise show up as a jump in primary
      # consumption, since production ~ d(target_stock)/dt.
      w_lin = pmin(1, pmax(0, (year - 2024L) / pmax(1L, recyc_convergence_yr - 2024L))),
      w_smooth = w_lin^2 * (3 - 2 * w_lin),
      recycling_rate = anchor_2024 + (recycling_endpoint - anchor_2024) * w_smooth
    ) |>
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
# ramps from the 2024 baseline (GRADE_ORE_*_NOW) to this target, over the same
# convergence year drawn for intensity (target_year_vec, built below).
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
    max_secondary_build_civil,
    max_secondary_roads,
    share_concrete_buildings,
    share_concrete_civil,
    share_agg_concrete,
    share_granular_road
  )
scalar_by_run <- split(scalar_params, scalar_params$run_id)

# -- Per-capita ceiling on construction stock (t per person; NA = no ceiling) ----
# Applied in run_one to non-metallic minerals in buildings + civil (the four
# construction sub_uses), per region, and with the same factor to the metals there
stock_cap_vec <- param_draws$stock_pc_cap_construction
CAP_MATKEYS <- c("buildings", "civil")

target_year_vec <- rep(as.integer(TARGET_YEAR), nrow(param_draws)) # deterministic (00-Parameters.R)

cat("  Trajectories rebuilt.\n")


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
  # per capita (and for the flow-intensity bounds, see build_endpoints).
  pop_i <- ssp_share_lo_vec[i] * pop_mat[[ssp_lo_vec[i]]] + (1 - ssp_share_lo_vec[i]) * pop_mat[[ssp_hi_vec[i]]]
  gdppc_i <- ssp_share_lo_vec[i] * gdppc_mat[[ssp_lo_vec[i]]] + (1 - ssp_share_lo_vec[i]) * gdppc_mat[[ssp_hi_vec[i]]]

  yr_vec <- YEARS_DSM
  # alpha: 0->1 time weight, smoothstep-eased (zero slope at both 2024 and
  # target_year) rather than a linear ramp -- a slope kink at target_year
  # would otherwise show up as a jump in production, since production ~
  # d(target_stock)/dt. Intensities ramp log-linearly (geometrically) from
  # 2024 value to endpoint as int_2024 * (endpoint / int_2024)^alpha
  alpha_lin <- pmin(1, pmax(0, (yr_vec - 2024L) / (target_year_vec[i] - 2024L)))
  alpha <- alpha_lin^2 * (3 - 2 * alpha_lin)
  # Hermite slope basis (0 at both ends, unit initial slope in alpha_lin): stock
  # log-intensity += h10 * g_int * span gives an initial slope of g_int per year
  h10 <- alpha_lin^3 - 2 * alpha_lin^2 + alpha_lin
  span_yrs <- target_year_vec[i] - 2024L

  # Ore grade: same smoothstep-eased ramp from the 2024 baseline to the
  # sampled target, using the same convergence year (alpha) as intensity.
  grade_traj_metal <- lapply(names(GRADE_ORE_NOW), function(mg) {
    target <- gr_i[[paste0("grade_ore_", METAL_PARAM_SUFFIX[[mg]])]]
    setNames(GRADE_ORE_NOW[[mg]] + (target - GRADE_ORE_NOW[[mg]]) * alpha, as.character(yr_vec))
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

  # -- Biomass (per capita): M(t) = M_2024 * pop_idx * percap_idx ----------------
  # percap_idx = per-capita consumption index (2024 = 1); no GDP-per-capita term.
  # Other biomass: fixed per capita (percap_idx = 1)
  bio <- ie_i |>
    filter(material_group == "biomass") |>
    mutate(unep_label = BIOMASS_LABEL[mat_key]) |>
    left_join(m_2024_biomass, by = c("region", "unep_label"))

  for (j in seq_len(nrow(bio))) {
    rg <- bio$region[j]
    # log-linear ramp: geometric interpolation from 2024 intensity to endpoint.
    # Start slope continues the region's 2014-2024 growth of the flow (Hermite term):
    # g_flow = historical log-growth - this run's 2025 population log-growth (0 for other biomass)
    int_2024_j <- max(bio$int_2024[j], 1e-12)
    endpoint_j <- max(bio$endpoint[j], 1e-12)
    g_h <- unname(flow_growth_vec[paste(rg, bio$mat_key[j])])
    g_flow <- if (!is.na(g_h)) g_h - log(pop_i[rg, 1]) else 0
    mg_ratio <- int_2024_j * (endpoint_j / int_2024_j)^alpha * exp(h10 * g_flow * span_yrs)
    # Other biomass: index 1 also where the region's 2024 DMC is negative (net exporter), so it stays negative
    mg_index <- if (bio$mat_key[j] == "other_biomass") rep(1.0, N_YR) else mg_ratio / max(abs(bio$int_2024[j]), 1e-12)
    M_Mt <- bio$M_2024_Mt[j] * pop_i[rg, ] * mg_index
    if (any(is.na(M_Mt))) {
      next
    }
    out_list[[length(out_list) + 1L]] <- emit_flow(rg, "biomass", bio$unep_label[j], M_Mt)
  }

  # Crop residues: share crops' per-capita index, own 2024 anchor
  crops_rows <- bio[bio$mat_key == "crops", ]
  cr_m2024 <- m_2024_biomass |> filter(unep_label == "Crop Residues")
  for (j in seq_len(nrow(crops_rows))) {
    rg <- crops_rows$region[j]
    cr <- cr_m2024$M_2024_Mt[cr_m2024$region == rg]
    if (length(cr) == 0) {
      next
    }
    int_2024_j <- max(crops_rows$int_2024[j], 1e-12)
    endpoint_j <- max(crops_rows$endpoint[j], 1e-12)
    g_h <- unname(flow_growth_vec[paste(rg, "crops")])
    g_flow <- if (!is.na(g_h)) g_h - log(pop_i[rg, 1]) else 0
    mg_ratio <- int_2024_j * (endpoint_j / int_2024_j)^alpha * exp(h10 * g_flow * span_yrs)
    mg_index <- mg_ratio / max(abs(crops_rows$int_2024[j]), 1e-12)
    M_Mt <- cr * pop_i[rg, ] * mg_index
    out_list[[length(out_list) + 1L]] <- emit_flow(rg, "biomass", "Crop Residues", M_Mt)
  }

  # -- Fossil (Kaya) -----------------------------------------------------------
  fos <- ie_i |> filter(material_group == "fossil_fuels") |> left_join(m_2024_fossil, by = c("region", "mat_key"))
  for (j in seq_len(nrow(fos))) {
    rg <- fos$region[j]
    if (is.na(fos$M_2024_Mt[j])) {
      next
    }
    int_base <- fos$int_2024[j]
    int_base_j <- max(int_base, 1e-12)
    endpoint_j <- max(fos$endpoint[j], 1e-12)
    # Start slope continues the region's 2014-2024 growth of the flow (Hermite term):
    # g_flow = historical log-growth - this run's 2025 GDP log-growth (0 for other fossil fuels)
    g_h <- unname(flow_growth_vec[paste(rg, fos$mat_key[j])])
    g_flow <- if (!is.na(g_h)) g_h - log(pop_i[rg, 1] * gdppc_i[rg, 1]) else 0
    mg_ratio <- int_base_j * (endpoint_j / int_base_j)^alpha * exp(h10 * g_flow * span_yrs)
    # Other fossil fuels: index 1 also where the region's 2024 DMC is negative (net exporter), so it stays negative
    mg_index <- if (abs(int_base) < 1e-12 || fos$mat_key[j] == "other_fossil") rep(1.0, N_YR) else mg_ratio / int_base
    M_Mt <- fos$M_2024_Mt[j] * pop_i[rg, ] * gdppc_i[rg, ] * mg_index
    out_list[[length(out_list) + 1L]] <- emit_flow(rg, "fossil_fuels", FOSSIL_LABEL[fos$mat_key[j]], M_Mt)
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

  # -- Per-capita ceiling on construction stock -----------------------------------
  # Per region: uncapped 2060 target stock of non-metallic minerals in the four
  # construction sub_uses (same path as the DSM loop below), per person, against
  # cap_eff = max(sampled ceiling, the region's own 2024 value). If above,
  # f = cap_eff / uncapped (< 1) multiplies the sampled 2060 stock-intensity
  # ratio of buildings and civil, for minerals and for all metals. The paths are
  # then built as usual: the ceiling acts on the 2060 endpoint only (no clipping
  # year by year) and the 2025-2027 growth blend is unchanged.
  ie_cap <- ie_i[ie_i$material_group == "nonmetallic_minerals" & ie_i$mat_key %in% CAP_MATKEYS, ]
  cap_f <- setNames(rep(1, length(regions_vec)), regions_vec)
  pc_2024_cap <- setNames(rep(NA_real_, length(regions_vec)), regions_vec)
  pc_2060_uncapped <- setNames(rep(NA_real_, length(regions_vec)), regions_vec)
  s2060_capped <- setNames(rep(0, length(regions_vec)), regions_vec) # filled in the minerals DSM loop
  for (rg in regions_vec) {
    s2024_sum <- 0
    s2060_sum <- 0
    for (j in which(ie_cap$region == rg)) {
      int_2024_j <- max(ie_cap$int_2024[j], 1e-12)
      endpoint_j <- max(ie_cap$endpoint[j], 1e-12)
      stock_intensity_index <- (int_2024_j * (endpoint_j / int_2024_j)^alpha) / max(abs(ie_cap$int_2024[j]), 1e-12)
      for (su in SUB_USE_BY_MATKEY[[ie_cap$mat_key[j]]]) {
        if (is.null(age_lookup_nonmet[[rg]][[su]])) {
          next
        }
        s2024 <- stock_2024_sub[["Non-metallic minerals"]][[rg]][[su]]
        if (is.null(s2024) || s2024 <= 0) {
          next
        }
        g_s <- stock_growth_hist_sub[["Non-metallic minerals"]][[rg]][su]
        g_int <- if (length(g_s) == 1 && !is.na(g_s)) g_s - log(pop_i[rg, 1] * gdppc_i[rg, 1]) else 0
        target_stock <- s2024 * pop_i[rg, ] * gdppc_i[rg, ] * stock_intensity_index * exp(h10 * g_int * span_yrs)
        g_hist <- stock_growth_hist_sub[["Non-metallic minerals"]][[rg]][su]
        if (length(g_hist) == 1 && !is.na(g_hist)) {
          g_model <- diff(log(c(s2024, target_stock)))
          target_stock <- s2024 * exp(cumsum(w_growth_model * g_model + (1 - w_growth_model) * g_hist))
        }
        s2024_sum <- s2024_sum + s2024
        s2060_sum <- s2060_sum + target_stock[N_YR]
      }
    }
    # Mt x 1e6 t/Mt / persons = t per person
    pc_2024_cap[[rg]] <- s2024_sum * 1e6 / pop0_vec[[rg]]
    pc_2060_uncapped[[rg]] <- s2060_sum * 1e6 / (pop0_vec[[rg]] * pop_i[rg, N_YR])
    cap_eff <- max(stock_cap_vec[i], pc_2024_cap[[rg]]) # never below the region's 2024 level
    if (!is.na(cap_eff) && pc_2060_uncapped[[rg]] > cap_eff) {
      cap_f[[rg]] <- cap_eff / pc_2060_uncapped[[rg]]
    }
  }

  # -- DSM for one stock metal (Fe, Cu, Al or other non-Fe) ---------------------
  # Recycling only, no quality loss. Secondary cannot exceed demand; unabsorbed
  # scrap is recorded as spill (not silently dropped). Primary >= 0 by construction.
  # Reported base *_Mt columns are ore-equivalent (metal / grade);
  # matching *_Mt_pure columns keep metal mass.
  run_dsm_metal <- function(mat_label, age_lookup, rec_i, grade_traj) {
    ie_g <- ie_i |> filter(material_group == "metal_ores") |> mutate(mat_key_super = mat_key)

    sr_rows <- list()
    for (j in seq_len(nrow(ie_g))) {
      rg <- ie_g$region[j]
      mk <- ie_g$mat_key_super[j]
      su_list <- SUB_USE_BY_MATKEY[[mk]]
      if (is.null(su_list)) {
        next
      }

      int_2024_j <- max(ie_g$int_2024[j], 1e-12)
      endpoint_j <- max(ie_g$endpoint[j], 1e-12)
      # Per-capita ceiling: metals in buildings and civil take the minerals' factor
      if (mk %in% CAP_MATKEYS) {
        endpoint_j <- endpoint_j * cap_f[[rg]]
      }
      stock_intensity_index <- (int_2024_j * (endpoint_j / int_2024_j)^alpha) / max(abs(ie_g$int_2024[j]), 1e-12)

      for (su in su_list) {
        age <- age_lookup[[rg]][[su]]
        if (is.null(age)) {
          next
        }
        s2024 <- stock_2024_sub[[mat_label]][[rg]][[su]]
        if (is.null(s2024) || s2024 <= 0) {
          next
        }
        # Intensity ramp starts at the slope that continues 2024 stock growth:
        # g_int = historical stock log-growth - this run's 2025 GDP log-growth (Hermite slope term)
        g_s <- stock_growth_hist_sub[[mat_label]][[rg]][su]
        g_int <- if (length(g_s) == 1 && !is.na(g_s)) g_s - log(pop_i[rg, 1] * gdppc_i[rg, 1]) else 0
        target_stock <- s2024 * pop_i[rg, ] * gdppc_i[rg, ] * stock_intensity_index * exp(h10 * g_int * span_yrs)
        # Seam blend: log stock growth = w * model + (1 - w) * historical 2024 rate
        g_hist <- stock_growth_hist_sub[[mat_label]][[rg]][su]
        if (length(g_hist) == 1 && !is.na(g_hist)) {
          g_model <- diff(log(c(s2024, target_stock)))
          target_stock <- s2024 * exp(cumsum(w_growth_model * g_model + (1 - w_growth_model) * g_hist))
        }
        lp_row <- lp_i[lp_i$sub_use == su, ]
        if (nrow(lp_row) == 0) {
          next
        }
        res <- run_forward_dsm_fast(
          cohort_years = age$cohort_years,
          cohort_stocks_2024 = age$cohort_stocks,
          target_stock = target_stock,
          mean_life = lp_row$mean_life[1],
          k = lp_row$weibull_k[1],
          mean_life_hist = lp_row$mean_life_hist[1],
          k_hist = lp_row$k_hist[1],
          start_year = 2024L,
          end_year = FORECAST_END
        )
        sr_rows[[length(sr_rows) + 1L]] <- data.frame(
          region = rg,
          sub_use = su,
          year = res$year,
          total_stock_Mt = res$total_stock,
          new_additions_Mt = res$new_additions,
          replacement_Mt = res$replacement,
          production_Mt = res$production,
          waste_Mt = res$waste,
          target_stock_Mt = target_stock
        )
      }
    }
    # Power-sector end uses (built above) join the same end-of-life pool
    pw_g <- pw_i[pw_i$material_group == METAL_KEYS[[mat_label]], ]
    if (nrow(pw_g) > 0) {
      sr_rows[[length(sr_rows) + 1L]] <- pw_g[, c(
        "region",
        "sub_use",
        "year",
        "total_stock_Mt",
        "new_additions_Mt",
        "replacement_Mt",
        "production_Mt",
        "waste_Mt",
        "target_stock_Mt"
      )]
    }
    if (length(sr_rows) == 0) {
      return(NULL)
    }
    # EV battery rows add to the vehicles DSM rows (one row per region x end use x year)
    sr <- do.call(rbind, sr_rows) |>
      group_by(region, sub_use, year) |>
      summarise(across(ends_with("_Mt"), sum), .groups = "drop") |>
      as.data.frame()

    sr <- merge(sr, rec_i, by = c("region", "year"), all.x = TRUE)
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

    data.frame(
      run_id = i,
      region = sr$region,
      material_group = METAL_KEYS[[mat_label]],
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

  # All metals share each end use's stock-intensity draw; each has its own
  # 2024 stock and cohorts, recycling path and grade path
  for (mat_label in names(METAL_KEYS)) {
    mg <- METAL_KEYS[[mat_label]]
    metal_out <- run_dsm_metal(mat_label, age_lookup_metal[[mg]], recycling_by_run_metal[[mg]][[i]], grade_traj_metal[[mg]])
    if (!is.null(metal_out)) {
      out_list[[length(out_list) + 1L]] <- metal_out
    }
  }

  # -- Non-metallic minerals: DSM + downcycling cascade (8 sub_uses) -----------
  ie_g_nm <- ie_i |> filter(material_group == "nonmetallic_minerals") |> mutate(mat_key_super = mat_key)

  nm_rows <- list()
  for (j in seq_len(nrow(ie_g_nm))) {
    rg <- ie_g_nm$region[j]
    mk <- ie_g_nm$mat_key_super[j]
    su_list <- SUB_USE_BY_MATKEY[[mk]]
    if (is.null(su_list)) {
      next
    }
    int_2024_j <- max(ie_g_nm$int_2024[j], 1e-12)
    endpoint_j <- max(ie_g_nm$endpoint[j], 1e-12)
    # Per-capita ceiling on construction stock (f = 1 when it does not bind)
    if (mk %in% CAP_MATKEYS) {
      endpoint_j <- endpoint_j * cap_f[[rg]]
    }
    stock_intensity_index <- (int_2024_j * (endpoint_j / int_2024_j)^alpha) / max(abs(ie_g_nm$int_2024[j]), 1e-12)

    for (su in su_list) {
      age <- age_lookup_nonmet[[rg]][[su]]
      if (is.null(age)) {
        next
      }
      s2024 <- stock_2024_sub[["Non-metallic minerals"]][[rg]][[su]]
      if (is.null(s2024) || s2024 <= 0) {
        next
      }
      # Intensity ramp starts at the slope that continues 2024 stock growth:
      # g_int = historical stock log-growth - this run's 2025 GDP log-growth (Hermite slope term)
      g_s <- stock_growth_hist_sub[["Non-metallic minerals"]][[rg]][su]
      g_int <- if (length(g_s) == 1 && !is.na(g_s)) g_s - log(pop_i[rg, 1] * gdppc_i[rg, 1]) else 0
      target_stock <- s2024 * pop_i[rg, ] * gdppc_i[rg, ] * stock_intensity_index * exp(h10 * g_int * span_yrs)
      # Seam blend: log stock growth = w * model + (1 - w) * historical 2024 rate
      g_hist <- stock_growth_hist_sub[["Non-metallic minerals"]][[rg]][su]
      if (length(g_hist) == 1 && !is.na(g_hist)) {
        g_model <- diff(log(c(s2024, target_stock)))
        target_stock <- s2024 * exp(cumsum(w_growth_model * g_model + (1 - w_growth_model) * g_hist))
      }
      lp_row <- lp_i[lp_i$sub_use == su, ]
      if (nrow(lp_row) == 0) {
        next
      }
      if (mk %in% CAP_MATKEYS) {
        s2060_capped[[rg]] <- s2060_capped[[rg]] + target_stock[N_YR]
      }
      res <- run_forward_dsm_fast(
        cohort_years = age$cohort_years,
        cohort_stocks_2024 = age$cohort_stocks,
        target_stock = target_stock,
        mean_life = lp_row$mean_life[1],
        k = lp_row$weibull_k[1],
        mean_life_hist = lp_row$mean_life_hist[1],
        k_hist = lp_row$k_hist[1],
        start_year = 2024L,
        end_year = FORECAST_END
      )
      nm_rows[[length(nm_rows) + 1L]] <- data.frame(
        region = rg,
        sub_use = su,
        super_key = mk,
        year = res$year,
        total_stock_Mt = res$total_stock,
        new_additions_Mt = res$new_additions,
        replacement_Mt = res$replacement,
        production_Mt = pmax(0, res$production),
        waste_Mt = res$waste,
        target_stock_Mt = target_stock
      )
    }
  }

  # Power-sector minerals join the same downcycling cascade
  pw_nm <- pw_i[pw_i$material_group == "nonmetallic_minerals", ]
  if (nrow(pw_nm) > 0) {
    nm_rows[[length(nm_rows) + 1L]] <- pw_nm[, c(
      "region",
      "sub_use",
      "super_key",
      "year",
      "total_stock_Mt",
      "new_additions_Mt",
      "replacement_Mt",
      "production_Mt",
      "waste_Mt",
      "target_stock_Mt"
    )]
  }

  if (length(nm_rows) > 0) {
    # EV battery rows add to the vehicles DSM rows (one row per region x end use x year)
    nm_sr <- do.call(rbind, nm_rows) |>
      group_by(region, sub_use, super_key, year) |>
      summarise(across(ends_with("_Mt"), sum), .groups = "drop") |>
      as.data.frame()
    nm_sr <- merge(nm_sr, dow_i, by = c("region", "year"), all.x = TRUE)

    # End-of-life (allocate_eol): only residential, non-residential, civil
    # engineering and roads give and receive. Pool = sum of downcycling rate x
    # waste over these sectors per region x year; each sector's room caps the
    # secondary it can absorb; secondary = min(pool, total room), split by room
    # share; surplus = pool - secondary (no trade).
    is_bldg <- nm_sr$sub_use %in% c("residential", "non_residential")
    # Power-sector minerals (plants, foundations) give and receive like civil engineering
    is_civil <- nm_sr$sub_use %in% c("civil_engineering", POWER_LIFE_CLASSES$sub_use)
    is_roads <- nm_sr$sub_use == "roads"
    demand_nm <- pmax(0, nm_sr$production_Mt)
    waste_nm <- pmax(0, nm_sr$waste_Mt)
    rate_nm <- ifelse(is_bldg | is_civil | is_roads, tidyr::replace_na(nm_sr$downcycling_rate, 0), 0)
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
  }

  out <- bind_rows(out_list)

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
    pc_2024 = unname(pc_2024_cap[regions_vec]),
    pc_2060_uncapped = unname(pc_2060_uncapped[regions_vec]),
    pc_2060_capped = unname(s2060_capped[regions_vec] * 1e6 / (pop0_vec[regions_vec] * pop_i[regions_vec, N_YR])),
    f = unname(cap_f[regions_vec])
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
cat(
  "  Run",
  FORECAST_END,
  "warming (bracket + SSP blend):",
  round(min(run_power_link$t_2060), 2),
  "-",
  round(max(run_power_link$t_2060), 2),
  "°C | cor(fossil index, warming):",
  round(cor(run_power_link$fossil_index_world, run_power_link$t_2060), 3),
  "\n"
)

# Check 4: no negative stocks (counted per chunk in STEP 6)
cat("\n  [Check 4] Negative in-use stock rows:", n_neg_stock, "| negative capacity rows:", n_neg_cap, "\n")
if (n_neg_stock + n_neg_cap > 0) {
  warning("Negative stocks found -- see Check 4")
}


# =============================================================================
# STEP 8: Historical flows on the model basis (1970-2024)
# =============================================================================
# UNEP DMC (territorial) is not what the DSM projects: the DSM inflow is
# MISO-scope (incl. scrap and embodied trade, calibrated). For a seamless
# history -> projection, historical primary = DSM inflow - secondary, with the
# same end-of-life allocation as the projection (allocate_eol, per region x
# material x year): recovery rate = each region's 2024 anchor (Recycling_EOL
# per metal, Downcycling for the 4 mineral sectors), held constant; mineral room
# from the central parameter values. Metals converted to ore-equivalent with
# the historical grade (same basis as primary_consumption_Mt).
cat("\nSTEP 8: Historical flows on the model basis\n")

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
    rate = ifelse(is_metal | is_eol_sector, tidyr::replace_na(rate_now, 0), 0),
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

cat("\n=== MC run complete ===\n")

# EoF
