## =============================================================================
## 00-Parameters.R
## Model configuration: base (deterministic) settings -- temporal bounds, input
## file paths, end-use classification, DSM thresholds, lifetime anchors -- plus MC-specific run control and sampling settings.
## Sourced by every 04-Simulation script and by the figure scripts that need
## model constants.
##
## HARD RULE: no magic numbers live anywhere else in model logic code.
## =============================================================================

# -- Temporal ------------------------------------------------------------------
# FORECAST_END (the projection horizon) is defined in Scripts/00-CommonParameters.R
# -- sourced before this file in every entry point -- so it's a single global
# knob shared by every simulation and figure, not redefined here.
BASE_YEAR <- 2024L
TARGET_YEAR <- FORECAST_END # intensity and ore-grade convergence (deterministic, every run): BASE_YEAR→horizon
SNAPSHOT_YEARS <- seq(2030L, FORECAST_END, by = 10L)

# -- Input file paths ----------------------------------------------------------
RECYCLING_FILE <- "Inputs/Recycling_Assumptions.xlsx"

# -- End-use labels ------------------------------------------------------------
ENDUSE_LABELS <- c(
  "buildings" = "Buildings",
  "civil_infrastructure" = "Civil infrastructure",
  "machinery" = "Machinery",
  "short_lived" = "Short-lived products"
)

# -- Lifetime parameters (central values) --------------------------------------------
lifetime_params <- read_excel("Inputs/MC_Assumptions.xlsx", sheet = "Lifetimes") |>
  dplyr::select(sub_use, super_category, mean_life, weibull_k)

# -- MC run control ------------------------------------------------------------
N_RUNS <- 10000L
GLOBAL_SEED <- 12062026L
# Max relative departure of any SSP's share of runs (by ssp_label) from an
# equal split before 03-RunSimulations.R warns (0.5 = +/-50%)
SSP_SHARE_TOL <- 0.5

# -- MC: global scalar parameters (min, central, max) ---------------------------
# Read by parameter_name from the Parameters sheet; each becomes NAME_MIN,
# NAME_CENTRAL, NAME_MAX. LHS column = tolower(NAME) (01-Sampling.R). Sampled
# semi-uniformly: u < 0.5 -> min..central, u >= 0.5 -> central..max.
MC_PARAM_NAMES <- c(
  "RECYC_CONVERGENCE_YR",
  "RECYCLING_RATE_FE",
  "RECYCLING_RATE_CU",
  "RECYCLING_RATE_AL",
  "RECYCLING_RATE_OTHERNONFE",
  "DOWNCYCLING",
  "MAX_SECONDARY_BUILD_CIVIL",
  "MAX_SECONDARY_ROADS",
  "SHARE_CONCRETE_BUILDINGS",
  "SHARE_CONCRETE_CIVIL",
  "SHARE_AGG_CONCRETE",
  "SHARE_GRANULAR_ROAD",
  "GRADE_ORE_FE",
  "GRADE_ORE_CU",
  "GRADE_ORE_AL",
  "GRADE_ORE_OTHERNONFE",
  "STOCK_PC_CAP_CONSTRUCTION" # ceiling on construction mineral stock per person (t/person), 03-RunSimulations.R
)
MC_PARAMS <- read_excel("Inputs/MC_Assumptions.xlsx", sheet = "Parameters") |>
  dplyr::filter(parameter_name %in% MC_PARAM_NAMES) |>
  dplyr::transmute(parameter_name, col = tolower(parameter_name), min, central = central_value, max)
if (!setequal(MC_PARAMS$parameter_name, MC_PARAM_NAMES)) {
  stop(
    "MC_Assumptions.xlsx (sheet Parameters) is missing rows: ",
    paste(setdiff(MC_PARAM_NAMES, MC_PARAMS$parameter_name), collapse = ", ")
  )
}

# Metal material groups and their sampled-parameter suffix (recycling rate,
# ore grade). Gold (metal_gold) is a flow and has neither.
METAL_PARAM_SUFFIX <- c(metal_fe = "fe", metal_cu = "cu", metal_al = "al", metal_othernonfe = "othernonfe")
for (i in seq_len(nrow(MC_PARAMS))) {
  assign(paste0(MC_PARAMS$parameter_name[i], "_MIN"), MC_PARAMS$min[i])
  assign(paste0(MC_PARAMS$parameter_name[i], "_CENTRAL"), MC_PARAMS$central[i])
  assign(paste0(MC_PARAMS$parameter_name[i], "_MAX"), MC_PARAMS$max[i])
}

# -- Stock-growth seam blend ----------------------------------------------------
# Years over which target-stock growth blends linearly from the historical 2024
# rate (per region x material x sub_use) into the Kaya-driven rate:
# weight on model growth = (year - 2024) / (N + 1) -> 0.25, 0.5, 0.75, then 1.
STOCK_GROWTH_BLEND_YRS <- 3L

# -- Per-capita ceiling on construction stock ------------------------------------
# Share of the ceiling (STOCK_PC_CAP_CONSTRUCTION, sampled) up to which stock per
# person is untouched; above it the stock approaches the ceiling and flattens
# (saturate_to_ceiling(), Scripts/00-Functions/path_functions.R)
STOCK_PC_CAP_BEND_START <- 0.8

# -- MC: lifetime sampling ranges (±20% around deterministic anchor) ----------
# One row per sub_use (8): mean lifetime and Weibull shape are each drawn
# independently per sub_use (lifetime_mean_<sub_use>, lifetime_k_<sub_use>)
LIFETIME_MIN <- 0.3 # MC: minimum sampled lifetime (years)
LIFETIME_SAMPLE_PARAMS <- read_excel("Inputs/MC_Assumptions.xlsx", sheet = "Lifetimes")

# -- Power sector (explicit generation + storage stock) ------------------------
# Fixed coefficients only: nothing here is sampled, so the LHS design and the
# sensitivity parameter list are unchanged. Capacity follows the run's own
# fossil draws (02-PowerSector.R builds the inputs, 03-RunSimulations.R runs it).
WANG_FILE <- "Inputs/Wang2023_material_intensity_technology.xlsx"
WANG_SHEET <- "Master - all intensity values"
BATTERY_FILE <- "Inputs/Battery_intensity.xlsx"
BATTERY_SHEET <- "Battery_Intensity"
CLIMATE_FILE <- "Inputs/IIASA_SSP/2026-MIP-CMIP7/climate_iamc_data-0e7dfab0-46ee-486b-b50d-4faf3de27da4.csv"
TEMP_MEDIAN_VAR <- "Climate Assessment|Surface Temperature (GSAT)|Median [MAGICC v7.6.0a3]"

CAPACITY_ANCHOR_YEAR <- 2025L # ScenarioMIP "today" = the model's anchor stock (DSM start)

# Fossil-fuel energy densities (MJ/kg) -> 2024 energy shares of coal/gas/oil.
ENERGY_DENSITY_MJ_PER_KG <- c(coal = 25.8, gas = 48.0, oil = 42.3)


# Lifetime classes (fixed lifetimes; k = 2.5 as for every long-lived sub_use).
# donor_sub_use: existing sub_use with the closest central lifetime -- its 2024
# cohort shape is the power class's 2025 age profile (CEM splice from the
# donor's lifetime, as for every other stock). Hydro/nuclear: no retirement
# before FORECAST_END, modelled as a very long mean lifetime.
POWER_LIFE_CLASSES <- tibble::tribble(
  ~sub_use              , ~label                   , ~mean_life , ~weibull_k , ~donor_sub_use      ,
  "power_thermal"       , "Power: thermal"         ,         40 , 2.5        , "roads"             ,
  "power_solar_wind"    , "Power: solar & wind"    ,         27 , 2.5        , "machinery_group"   ,
  "power_hydro_nuclear" , "Power: hydro & nuclear" ,        1e4 , 2.5        , "civil_engineering" ,
  "power_battery"       , "Power: batteries"       ,         15 , 2.5        , "vehicles_group"
)

# IAMC capacity variable -> tech key, Wang (2023) technology (no CCS), class.
# Capacity|Electricity|Fossil is NOT used (= Coal + Gas + Oil).
# eia_tech: EIA technology group whose installed capacity gives the growth of
# the stock in the last historical year (02-PowerSector.R, Step 7)
POWER_TECHS <- tibble::tribble(
  ~variable                            , ~tech           , ~wang_tech        , ~sub_use              , ~eia_tech    ,
  "Capacity|Electricity|Coal"          , "coal"          , "Coal"            , "power_thermal"       , "fossil"     ,
  "Capacity|Electricity|Gas"           , "gas"           , "Gas"             , "power_thermal"       , "fossil"     ,
  "Capacity|Electricity|Oil"           , "oil"           , "Gas"             , "power_thermal"       , "fossil"     ,
  "Capacity|Electricity|Hydrogen"      , "hydrogen"      , "Gas"             , "power_thermal"       , "fossil"     ,
  "Capacity|Electricity|Other"         , "other"         , "Gas"             , "power_thermal"       , "fossil"     ,
  "Capacity|Electricity|Biomass"       , "biomass"       , "Biomass"         , "power_thermal"       , "biomass"    ,
  "Capacity|Electricity|Geothermal"    , "geothermal"    , "Geothermal"      , "power_thermal"       , "geothermal" ,
  "Capacity|Electricity|Solar|PV"      , "solar_pv"      , "CSI_PV"          , "power_solar_wind"    , "solar"      ,
  "Capacity|Electricity|Solar|CSP"     , "solar_csp"     , "CSP"             , "power_solar_wind"    , "solar"      ,
  "Capacity|Electricity|Wind|Onshore"  , "wind_onshore"  , "Onshore_AG"      , "power_solar_wind"    , "wind"       ,
  "Capacity|Electricity|Wind|Offshore" , "wind_offshore" , "Offshore_DD_PMG" , "power_solar_wind"    , "wind"       ,
  "Capacity|Electricity|Hydro"         , "hydro"         , "Hydro"           , "power_hydro_nuclear" , "hydro"      ,
  "Capacity|Electricity|Nuclear"       , "nuclear"       , "Nuclear"         , "power_hydro_nuclear" , "nuclear"
)

# Stationary storage: GWh = hours x coverage x (PV + onshore + offshore GW)
BATTERY_HOURS <- 4
BATTERY_COVERAGE <- 0.1 # was 0.2; IEA 2025 stock ~110 GW x 3 h = 330 GWh (utility + behind-the-meter)
BATTERY_GWH_PER_GW <- BATTERY_HOURS * BATTERY_COVERAGE # 0.4
BATTERY_SOURCE_TECHS <- c("solar_pv", "wind_onshore", "wind_offshore")
BATTERY_CHEMISTRIES <- c("LFP", "NMC 811") # simple average, kg/kWh

# EV batteries: ScenarioMIP battery-electric vehicle stocks (million vehicles)
# -> one battery unit per vehicle class (unit_key), GWh = pack kWh x million
# vehicles, own chemistry (mean kg/kWh of the listed chemistries) and 2024 age
# profile (IEA BEV sales by year). Pack sizes (fixed, central_value) from
# MC_Assumptions.xlsx sheet Parameters; observed BEV stock and sales from the
# IEA Global EV Outlook data.
VEHICLE_FILE <- "Inputs/IIASA_SSP/2026-MIP-CMIP7/stock_vehicles_iamc_data-42b343b7-dada-44ac-822c-94ad1b9f6a24.csv"
VEHICLE_TECHS <- tibble::tribble(
  ~variable                                                   , ~tech      , ~vehicle_class , ~pack_param         , ~unit_key          ,
  "Stocks|Transportation|Light-Duty Vehicle|Battery-Electric" , "ev_ldv"   , "ldv"          , "EV_PACK_KWH_LDV"   , "battery_ev_ldv"   ,
  "Stocks|Transportation|Truck|Battery-Electric"              , "ev_truck" , "truck"        , "EV_PACK_KWH_TRUCK" , "battery_ev_truck"
)
EV_BATTERY_CHEMISTRIES <- list(
  battery_ev_ldv = c("LFP", "NMC 811"), # 50/50
  battery_ev_truck = c("LFP", "NMC 811") # 50/50
)
# Near-term bridge: EV stock = observed 2024 stock + 2024 sales per year, blended
# (smoothstep weight 0 -> 1) into the scenario's own path by this model year
EV_BLEND_END_YEAR <- 2035L
ev_pack_rows <- read_excel("Inputs/MC_Assumptions.xlsx", sheet = "Parameters") |>
  dplyr::filter(parameter_name %in% VEHICLE_TECHS$pack_param, !is.na(central_value))
if (!setequal(ev_pack_rows$parameter_name, VEHICLE_TECHS$pack_param)) {
  stop(
    "MC_Assumptions.xlsx (sheet Parameters) is missing central_value for: ",
    paste(setdiff(VEHICLE_TECHS$pack_param, ev_pack_rows$parameter_name), collapse = ", ")
  )
}
# kWh per vehicle, named by tech (million vehicles x kWh = GWh)
EV_PACK_KWH <- setNames(
  as.numeric(ev_pack_rows$central_value[match(VEHICLE_TECHS$pack_param, ev_pack_rows$parameter_name)]),
  VEHICLE_TECHS$tech
)
EV_CARVEOUT_SUB_USE <- "vehicles_group"
# IEA (GEVO layout: region_country, category, parameter, mode, powertrain, year, unit, value)
IEA_EV_FILE <- "Inputs/IEA/EV data by country 2026.xlsx"
IEA_EV_SHEET <- "GEVO_EV_2026"
EV_STOCK_YEAR <- BASE_YEAR # end-of-year stock = model anchor stock (scenario 2025)
IEA_MODE_CLASS <- c("Cars" = "ldv", "Trucks" = "truck") # ScenarioMIP reports only light-duty vehicles and trucks
EV_RESIDUAL_MAX <- 0.1 # stop if World minus matched countries exceeds this share of world stock

# Reference models (pattern in the ScenarioMIP model name). Each run brackets
# its index among ALL scenarios of one model (any SSP), clamped at the ends:
# power capacity + 2060 warming by the fossil index, EV stocks by the oil index.
# Mixing models in the bracket predicts worse than no index (98-Exploratory/25-BracketQuality.R)
# Power model chosen from Parameters/Simulation/power_reference_model_table.csv (02-PowerSector.R),
# fossil index = primary energy per GDP: REMIND has the widest world index range (0.02-0.86;
# GCAM 0.05-0.68) and the index ranks its scenarios' 2060 warming almost perfectly
# (rank correlation 0.99; linear R2 0.80, vs 0.82-0.87 for the other models)
POWER_REFERENCE_MODEL <- "REMIND"
EV_REFERENCE_MODEL <- "REMIND" # 2025 stock and 2035 path closest to IEA; reports cars and trucks

# Material -> model material group (metals in metal mass; ore via sampled grades)
WANG_MATERIAL_GROUP <- c(
  "Steel" = "metal_fe",
  "Al" = "metal_al",
  "Cu" = "metal_cu",
  "Si" = "nonmetallic_minerals", # ore is quartz
  "Glass" = "nonmetallic_minerals",
  "Cement" = "nonmetallic_minerals",
  "Aggregates" = "nonmetallic_minerals" # = AGGREGATE_PER_CEMENT x cement
)
AGGREGATE_PER_CEMENT <- 7.2 # t aggregates per t cement (Kane 2026; no water)
BATTERY_MATERIAL_GROUP <- c(
  "Steel" = "metal_fe",
  "Stainless steel" = "metal_fe",
  "Aluminum" = "metal_al",
  "Cobalt" = "metal_othernonfe",
  "Copper" = "metal_cu",
  "Lithium" = "metal_othernonfe",
  "Manganese" = "metal_othernonfe",
  "Nickel" = "metal_othernonfe",
  "Graphite" = "nonmetallic_minerals"
)

# Carve-out: 2025 power-sector stock is removed from this 2024 base stock
POWER_CARVEOUT_SUB_USE <- "civil_engineering"
# Ratio form (anchor x scenario GW/GDP ratio) = scenario path x calibration
# factor (anchor / scenario's own 2025 GW). Tiny scenario bases blow this up
# (e.g. 0.07 GW anchor / 3e-7 GW base), so outside [1/X, X] the scenario's own
# level is used instead -- same threshold (5) as 08-summary_ratio.R's tiny-base fix.
POWER_CALIB_MAX <- 5
# Report (not drop) 2025->2030 world capacity jumps above this ratio
POWER_JUMP_REPORT <- 1.5

# SEE DISTRIBUTION
# {lifetime <- 120
# k <- 2.5
# scale <- lifetime / gamma(1 + 1 / k)
# x <- seq(0, 3 * lifetime, length.out = 1000)
# ggplot2::ggplot(data.frame(x = x, pdf = dweibull(x, shape = k, scale = scale)), aes(x, pdf)) +
#   geom_line(linewidth = 1) +
#   labs(
#     x = "Lifetime",
#     y = "Density",
#     title = "Weibull Distribution",
#     subtitle = paste("Mean =", lifetime, ", Shape =", k)
#   ) +
#   theme_minimal()}
