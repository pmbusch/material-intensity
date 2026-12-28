## =============================================================================
## 01-Sampling.R
## Latin Hypercube Sampling for Monte Carlo simulation.
##
## Builds region-specific intensity bounds (ratios endpoint / 2024), draws
## N_RUNS LHS samples in [0,1] for every sampled parameter, saves the raw draw
## matrix and the bounds tables.
##
## Outputs:
##   Parameters/Simulation/intensity_2024.csv      (region, material_group, mat_key, int_2024; kg/$ PPP;
##     int_2024_pc: kg per person, biomass rows only -- the biomass bounds are per person)
##   Parameters/Simulation/mc_input_matrix.csv
##     columns: run_id, ssp_u, <one column per sampled parameter, all in [0,1]>;
##     lifetimes: lifetime_mean_<sub_use> and lifetime_k_<sub_use>, one draw per sub_use (8 each)
##   Parameters/Simulation/flow_ratio_bounds.csv   (region, material_group, mat_key, ssp, ratio_min, ratio_central,
##     ratio_max, ratio_p05, ratio_p95; fossil fuels: intensity ratio by SSP; biomass: change in use per person,
##     pooled over SSPs, ssp = NA; ratio_central = median of the scenarios)
##   Parameters/Simulation/stock_ratio_bounds.csv  (region, material_group, mat_key, ratio_min, ratio_central, ratio_max;
##     ratio_central = midpoint)
##   Parameters/Simulation/r10_region_weights.csv  (region, r10, weight = share of region's 2024 GDP in r10, gdp,
##     weight_pop = share of the region's 2024 population in r10)
##   Parameters/Simulation/intensity_world_bounds.csv (param, bound_min, bound_central, bound_max, int_2024, unit; world kg/$,
##     2024-GDP-weighted; biomass: world kg per person, 2024-population-weighted -- display only,
##     for figures that express a draw u in real units)
##
## 03-RunSimulations.R reads this matrix + the bounds tables + intensity_2024.csv
## to reconstruct trajectories on the fly. Each [0,1] draw is shared by
## all regions and mapped into each region's own [ratio_min, ratio_central, ratio_max]
## (semi-uniform: u < 0.5 between min and central, else between central and max).
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

# Step 0: 2024 intensities (kg per $ GDP, PPP) per region x material -------------
# Flows: UNEP DMC / GDP, minor UNEP categories grouped into "other_biomass" /
# "other_fossil" as in 03-RunSimulations.R (Crop Residues follow crops there);
# stocks: MISO 2024 in-use stock (metals: metal mass) / GDP, by end-use group.
# Starting level of every intensity trajectory (the simulation uses ratios to it).

cat("Step 0: 2024 intensities from UNEP DMC, MISO stock and World Bank GDP\n")

FLOW_KEY_2024 <- c(
  "Crops" = "crops",
  "Grazed biomass and fodder crops" = "grazed_biomass",
  "Wood" = "wood",
  "Coal" = "coal",
  "Natural Gas" = "gas",
  "Petroleum" = "oil"
)
STOCK_KEY_2024 <- c("buildings" = "buildings", "civil_infrastructure" = "civil", "machinery" = "machinery", "short_lived" = "sl_products")

gdp_2024 <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == BASE_YEAR) |>
  dplyr::select(region = Region, gdp = GDP_PPP2021USD)

mass_2024_flow <- readr::read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE) |>
  dplyr::filter(year == BASE_YEAR) |>
  dplyr::left_join(
    readxl::read_excel("Inputs/Dict_Materials.xlsx", sheet = "Categories") |>
      dplyr::distinct(material_category = Material_22, Material_group),
    by = "material_category"
  ) |>
  dplyr::filter(Material_group %in% c("Biomass", "Fossil fuels"), material_category != "Crop Residues") |>
  dplyr::mutate(
    material_group = dplyr::if_else(Material_group == "Biomass", "biomass", "fossil_fuels"),
    mat_key = dplyr::coalesce(
      unname(FLOW_KEY_2024[material_category]),
      dplyr::if_else(material_group == "biomass", "other_biomass", "other_fossil")
    )
  ) |>
  dplyr::group_by(region = Region, material_group, mat_key) |>
  dplyr::summarise(mass_Mt = sum(DMC_Mt, na.rm = TRUE), .groups = "drop")

mass_2024_stock <- readr::read_csv("Parameters/MISO-Stock/stock_2024_total.csv", show_col_types = FALSE) |>
  dplyr::distinct() |>
  dplyr::mutate(
    material_group = dplyr::if_else(stringr::str_starts(material, "Metal"), "metal_ores", "nonmetallic_minerals"),
    mat_key = unname(STOCK_KEY_2024[super_category])
  ) |>
  dplyr::group_by(region = Region, material_group, mat_key) |>
  dplyr::summarise(mass_Mt = sum(stock_Mt, na.rm = TRUE), .groups = "drop")

pop_2024 <- readr::read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
  dplyr::filter(year == BASE_YEAR) |>
  dplyr::select(region = Region, population)

# Mt x 1e9 kg/Mt / $ = kg/$; biomass also per capita (kg per person): the
# biomass bounds are the change in use per person (FLOW_VAR_MAP, Step 1)
intensity_2024 <- dplyr::bind_rows(mass_2024_flow, mass_2024_stock) |>
  dplyr::inner_join(gdp_2024, by = "region") |>
  dplyr::inner_join(pop_2024, by = "region") |>
  dplyr::transmute(
    region,
    material_group,
    mat_key,
    int_2024 = mass_Mt * 1e9 / gdp,
    int_2024_pc = dplyr::if_else(material_group == "biomass", mass_Mt * 1e9 / population, NA_real_)
  )
stopifnot(!anyNA(intensity_2024$mat_key), !anyNA(intensity_2024$int_2024))
stopifnot(!anyNA(intensity_2024$int_2024_pc[intensity_2024$material_group == "biomass"]))
stopifnot(nrow(dplyr::count(intensity_2024, region)) == nrow(gdp_2024))

cat("  2024 intensities (kg/$), region x material:\n")
print(
  intensity_2024 |>
    dplyr::select(-int_2024_pc) |>
    dplyr::mutate(int_2024 = signif(int_2024, 3)) |>
    tidyr::pivot_wider(names_from = region, values_from = int_2024) |>
    as.data.frame()
)
write_csv(intensity_2024, "Parameters/Simulation/intensity_2024.csv")


# Step 1: Flow-intensity ratio bounds (ScenarioMIP R10 -> model regions) ----------

cat("Step 1: flow-intensity ratio bounds from ScenarioMIP summary\n")

# ScenarioMIP variable -> model flow material key (in 03-RunSimulations.R Crop
# Residues follow crops, Other fossil fuels follow oil, Other biomass stays
# constant per person).
# Fossil fuels: primary energy per GDP, bounds by SSP (Resource|Extraction fails
# the guard in 03-SSP Trajectories/03-compute_metrics.R and is not used).
# Biomass: change in use per person (crops, livestock, roundwood), bounds pooled
# over SSPs (ssp = NA) -- per person it barely responds to income, so it is
# sampled independently of GDP; 03-RunSimulations.R divides the sampled change
# by the run's GDP-per-capita index to get the intensity ratio.
FLOW_VAR_MAP <- c(
  "pe_coal_gdp" = "coal",
  "pe_oil_gdp" = "oil",
  "pe_gas_gdp" = "gas",
  "forestry_production_pc" = "wood",
  "agri_crops_pc" = "crops",
  "agri_livestock_pc" = "grazed_biomass"
)
FLOW_GROUP <- c(
  "coal" = "fossil_fuels",
  "oil" = "fossil_fuels",
  "gas" = "fossil_fuels",
  "wood" = "biomass",
  "crops" = "biomass",
  "grazed_biomass" = "biomass"
)

# Fixed (post-fix) Min/Max of the 2060/2025 ratio per R10 region (08-summary_ratio.R).
# Fossil fuels: per SSP, only sampled SSPs (SSP_SAMPLED, 00-CommonParameters.R;
# SSP4 excluded -- if re-added, its rows already carry SSP2 bounds).
# Biomass: pooled over SSPs. 5th/95th percentiles kept for the report below.
ratio_r10 <- dplyr::bind_rows(
  readr::read_csv("Parameters/IIASA-Trajectories/summary_ratio_2060_2025.csv", show_col_types = FALSE) |>
    dplyr::filter(SSP %in% SSP_SAMPLED) |>
    dplyr::rename(ssp = SSP, P05 = CI90_Lo, P95 = CI90_Hi),
  readr::read_csv("Parameters/IIASA-Trajectories/summary_ratio_pc_pooled_2060_2025.csv", show_col_types = FALSE)
) |>
  dplyr::mutate(mat_key = unname(FLOW_VAR_MAP[Variable]), material_group = unname(FLOW_GROUP[mat_key])) |>
  dplyr::filter(!is.na(mat_key), Region != "World", (material_group == "biomass") == is.na(ssp)) |>
  dplyr::select(material_group, mat_key, r10 = Region, ssp, ratio_min = Min, ratio_central = Median, ratio_max = Max, ratio_p05 = P05, ratio_p95 = P95)

# Country 2024 GDP (World Bank PPP, constant 2021 intl $ -- same source as gdp_region.csv;
# weights are shares, so the price base does not matter);
# latest available year <= 2024 when 2024 is missing
gdp_wb <- suppressWarnings(readxl::read_excel(
  "Inputs/WorldBank/API_NY.GDP.MKTP.PP.KD_DS2_en_excel_v2_2811.xls",
  sheet = "Data",
  skip = 3
))
gdp_country_2024 <- gdp_wb |>
  dplyr::select(ISO3 = `Country Code`, dplyr::any_of(as.character(2015:2024))) |>
  tidyr::pivot_longer(-ISO3, names_to = "year", values_to = "gdp") |>
  dplyr::mutate(year = as.integer(year), gdp = suppressWarnings(as.numeric(gdp))) |>
  dplyr::filter(!is.na(gdp)) |>
  dplyr::group_by(ISO3) |>
  dplyr::slice_max(year, n = 1) |>
  dplyr::ungroup()

# Country -> (model region, R10 region), via UNEP name -> ISO3
country_r10 <- readxl::read_excel("Inputs/Dict_Countries.xlsx", sheet = "R10_Agg") |>
  dplyr::left_join(
    readxl::read_excel("Inputs/Dict_Countries.xlsx", sheet = "UNEP_Agg") |> dplyr::select(UNEP_Name = UNEP_name, ISO3),
    by = "UNEP_Name"
  ) |>
  dplyr::left_join(gdp_country_2024 |> dplyr::select(ISO3, gdp, gdp_year = year), by = "ISO3") |>
  dplyr::left_join(
    readr::read_csv("Parameters/UN-Population/population_country_historical.csv", show_col_types = FALSE) |>
      dplyr::filter(year == BASE_YEAR) |>
      dplyr::select(ISO3, population),
    by = "ISO3"
  )

country_dropped <- country_r10 |>
  dplyr::filter(is.na(Region) | Region == "NA" | is.na(IIASA_R10) | IIASA_R10 == "NA" | is.na(gdp))
cat(
  "  Countries dropped from weights (no R10/region or no GDP):",
  nrow(country_dropped),
  "| their GDP (bn USD):",
  round(sum(country_dropped$gdp, na.rm = TRUE) / 1e9),
  "\n"
)
cat("  Countries using GDP of a year < 2024:", sum(country_r10$gdp_year < 2024L, na.rm = TRUE), "\n")

cat("  Countries in the weights without 2024 population:", sum(is.na(country_r10$population) & !country_r10$UNEP_Name %in% country_dropped$UNEP_Name), "\n")

# Weight = share of each model region's 2024 GDP falling in each R10 region;
# weight_pop = the same with population (biomass bounds are per person)
r10_weights <- country_r10 |>
  dplyr::anti_join(country_dropped |> dplyr::select(UNEP_Name), by = "UNEP_Name") |>
  dplyr::group_by(region = Region, r10 = IIASA_R10) |>
  dplyr::summarise(gdp = sum(gdp), population = sum(population, na.rm = TRUE), .groups = "drop") |>
  dplyr::group_by(region) |>
  dplyr::mutate(weight = gdp / sum(gdp), weight_pop = population / sum(population)) |>
  dplyr::ungroup() |>
  dplyr::select(region, r10, weight, gdp, weight_pop) # gdp kept: 02-PowerSector.R splits R10 absolute capacity by GDP share

cat("\n  R10 -> model region weight matrix (rows sum to 1):\n")
print(
  r10_weights |>
    dplyr::select(-gdp, -weight_pop) |>
    dplyr::mutate(weight = round(weight, 3), r10 = stringr::str_remove(r10, " \\(R10\\)")) |>
    tidyr::pivot_wider(names_from = r10, values_from = weight, values_fill = 0) |>
    as.data.frame()
)

# Weighted average of the R10 bounds, per material (x SSP for fossil fuels):
# weights = GDP shares for fossil fuels, population shares for biomass,
# renormalised over the R10 cells present for that variable
flow_ratio_bounds <- r10_weights |>
  dplyr::left_join(ratio_r10, by = "r10", relationship = "many-to-many") |>
  dplyr::filter(!is.na(ratio_min), !is.na(ratio_max)) |>
  dplyr::mutate(weight = dplyr::if_else(material_group == "biomass", weight_pop, weight)) |>
  dplyr::group_by(region, material_group, mat_key, ssp) |>
  dplyr::summarise(
    dplyr::across(c(ratio_min, ratio_central, ratio_max, ratio_p05, ratio_p95), \(x) sum(weight * x) / sum(weight)),
    weight_covered = sum(weight),
    .groups = "drop"
  )

cat("\n  Flow bound cells:", nrow(flow_ratio_bounds), "| min weight covered:", round(min(flow_ratio_bounds$weight_covered), 3), "\n")

cat("\n  Biomass bounds (2060/2025 change in use per person) with max/min > 4, and their 5th-95th percentile alternative (not used):\n")
print(
  flow_ratio_bounds |>
    dplyr::filter(material_group == "biomass", ratio_max / ratio_min > 4) |>
    dplyr::select(region, mat_key, ratio_min, ratio_max, ratio_p05, ratio_p95) |>
    dplyr::mutate(dplyr::across(-c(region, mat_key), \(x) round(x, 2))) |>
    as.data.frame()
)


# Step 2: Stock-intensity ratio bounds (MC_Assumptions.xlsx Stock_Bounds) ---------

cat("\nStep 2: stock-intensity ratio bounds from Stock_Bounds sheet\n")

stock_ratio_bounds <- readxl::read_excel("Inputs/MC_Assumptions.xlsx", sheet = "Stock_Bounds") |>
  dplyr::transmute(
    region = Region,
    material_group = dplyr::if_else(stringr::str_detect(tolower(Material), "metal ore"), "metal_ores", "nonmetallic_minerals"),
    mat_key = dplyr::case_when(
      stringr::str_detect(tolower(End_use), "build") ~ "buildings",
      stringr::str_detect(tolower(End_use), "civil") ~ "civil",
      stringr::str_detect(tolower(End_use), "short") ~ "sl_products",
      stringr::str_detect(tolower(End_use), "machin") ~ "machinery",
      TRUE ~ NA_character_
    ),
    ratio_min = min,
    ratio_central = (min + max) / 2, # the sheet has no central value: midpoint = uniform between min and max
    ratio_max = max
  ) |>
  dplyr::filter(!is.na(mat_key))

# Step 2b: World display bounds (kg/$) for downstream figures -------------------
# World endpoint = sum_r w_r * int_2024_r * ratio_r(u) with w_r = region's 2024
# GDP share and ratio_r(u) the semi-uniform rule (u < 0.5: min..central, else
# central..max) -- linear in u on each half, so each LHS intensity column gets a
# single world [bound_min, bound_central, bound_max] in kg/$ (flows: mean across SSPs).
# Biomass: same rule in kg per person (int_2024_pc), w_r = 2024 population share.
# Display only: the simulation itself always uses the regional bounds.

gdp_w_2024 <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L) |>
  dplyr::transmute(region = Region, w = GDP_PPP2021USD / sum(GDP_PPP2021USD))
pop_w_2024 <- pop_2024 |> dplyr::transmute(region, w = population / sum(population))

int_2024_flow <- dplyr::bind_rows(
  intensity_2024 |>
    dplyr::filter(material_group == "fossil_fuels") |>
    dplyr::select(region, mat_key, int_2024) |>
    dplyr::inner_join(gdp_w_2024, by = "region"),
  intensity_2024 |>
    dplyr::filter(material_group == "biomass") |>
    dplyr::select(region, mat_key, int_2024 = int_2024_pc) |>
    dplyr::inner_join(pop_w_2024, by = "region")
)

int_2024_stock <- intensity_2024 |>
  dplyr::filter(material_group %in% c("metal_ores", "nonmetallic_minerals")) |>
  dplyr::select(region, material_group, mat_key, int_2024)

intensity_world_bounds <- dplyr::bind_rows(
  flow_ratio_bounds |>
    dplyr::inner_join(int_2024_flow, by = c("region", "mat_key")) |>
    dplyr::group_by(mat_key, ssp) |>
    dplyr::summarise(
      bound_min = sum(w * int_2024 * ratio_min),
      bound_central = sum(w * int_2024 * ratio_central),
      bound_max = sum(w * int_2024 * ratio_max),
      int_2024 = sum(w * int_2024),
      .groups = "drop"
    ) |>
    dplyr::group_by(mat_key) |>
    dplyr::summarise(dplyr::across(c(bound_min, bound_central, bound_max, int_2024), mean), .groups = "drop") |>
    dplyr::mutate(param = paste0("intensity_", mat_key, "_global")),
  stock_ratio_bounds |>
    dplyr::inner_join(int_2024_stock |> dplyr::select(region, material_group, mat_key, int_2024), by = c("region", "material_group", "mat_key")) |>
    dplyr::inner_join(gdp_w_2024, by = "region") |>
    dplyr::group_by(material_group, mat_key) |>
    dplyr::summarise(
      bound_min = sum(w * int_2024 * ratio_min),
      bound_central = sum(w * int_2024 * ratio_central),
      bound_max = sum(w * int_2024 * ratio_max),
      int_2024 = sum(w * int_2024),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      param = paste0("intensity_", mat_key, dplyr::if_else(material_group == "metal_ores", "_metalOres", "_nonMetallic"), "_global")
    )
) |>
  dplyr::mutate(
    unit = dplyr::if_else(
      param %in% paste0("intensity_", names(FLOW_GROUP)[FLOW_GROUP == "biomass"], "_global"),
      "kg per person",
      "kg/$"
    )
  ) |>
  dplyr::select(param, bound_min, bound_central, bound_max, int_2024, unit)

write_csv(intensity_world_bounds, "Parameters/Simulation/intensity_world_bounds.csv")

write_csv(flow_ratio_bounds, "Parameters/Simulation/flow_ratio_bounds.csv")
write_csv(stock_ratio_bounds, "Parameters/Simulation/stock_ratio_bounds.csv")
write_csv(r10_weights, "Parameters/Simulation/r10_region_weights.csv")

# other_biomass and other_fossil fixed at 2024; sl_products and machinery fixed for non-metallic minerals only
biomass_mats_sampled <- sort(unique(flow_ratio_bounds$mat_key[flow_ratio_bounds$material_group == "biomass"]))
fossil_mats_sampled <- sort(unique(flow_ratio_bounds$mat_key[flow_ratio_bounds$material_group == "fossil_fuels"]))

stock_combos <- sort(c(
  paste0(sort(unique(stock_ratio_bounds$mat_key[stock_ratio_bounds$material_group == "metal_ores"])), "_metalOres"),
  paste0(
    sort(setdiff(
      unique(stock_ratio_bounds$mat_key[stock_ratio_bounds$material_group == "nonmetallic_minerals"]),
      c("sl_products", "machinery")
    )),
    "_nonMetallic"
  )
))

cat("  Biomass sampled:", paste(biomass_mats_sampled, collapse = ", "), "\n")
cat("  Fossil sampled: ", paste(fossil_mats_sampled, collapse = ", "), "\n")
cat("  Stock combos:   ", paste(stock_combos, collapse = ", "), "\n")


# =============================================================================
# Step 3: Build LHS column names
# =============================================================================

cat("\nStep 3: build LHS column names\n")

lifetime_sub_uses <- LIFETIME_SAMPLE_PARAMS$sub_use # 8 sub-uses, order of the Lifetimes sheet

lhs_col_names <- c(
  # Continuous SSP position (single draw): 03-RunSimulations.R maps it onto the
  # SSP_SAMPLED SSPs ranked by world GDP/capita growth and blends the two bracketing SSPs
  # for population, GDP per capita AND flow-intensity bounds -- no discrete label.
  "ssp_u",
  # Intensity draws (one per material/group, shared by all regions, all in [0,1])
  paste0("intensity_", biomass_mats_sampled, "_global"),
  paste0("intensity_", fossil_mats_sampled, "_global"),
  paste0("intensity_", stock_combos, "_global"),
  # Global scalars (Parameters sheet, lowercase names): recovery endpoints and
  # convergence year, secondary room shares, ore grades (intensity target year is fixed, 00-Parameters.R).
  # Mapped semi-uniformly around the central value downstream (03-RunSimulations.R).
  MC_PARAMS$col,
  # Lifetime params: mean and Weibull shape k, one independent draw per sub_use
  # (8 + 8 columns), each mapped into that sub_use's own range (Lifetimes sheet)
  paste0("lifetime_mean_", lifetime_sub_uses),
  paste0("lifetime_k_", lifetime_sub_uses)
)

n_cols <- length(lhs_col_names)
cat("  LHS columns:", n_cols, "| N_RUNS:", N_RUNS, "\n")


# =============================================================================
# Step 4: LHS draw
# =============================================================================

cat("\nStep 4: LHS draw\n")

set.seed(GLOBAL_SEED)
lhs_mat <- lhs::randomLHS(n = N_RUNS, k = n_cols)
colnames(lhs_mat) <- lhs_col_names

mc_input_matrix <- tibble::as_tibble(lhs_mat) |>
  mutate(run_id = seq_len(N_RUNS)) |>
  dplyr::select(run_id, everything())

cat("  Matrix:", nrow(mc_input_matrix), "×", ncol(mc_input_matrix), "\n")
cat("  ssp_u: continuous [0,1], interpolated between SSPs downstream\n")


# =============================================================================
# Step 5: Save
# =============================================================================

write_csv(mc_input_matrix, "Parameters/Simulation/mc_input_matrix.csv")
cat("\nSaved: Parameters/Simulation/mc_input_matrix.csv, flow_ratio_bounds.csv, stock_ratio_bounds.csv, r10_region_weights.csv\n")
cat("Sampling complete.\n\n")

# EoF
