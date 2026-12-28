## =============================================================================
## Figure 5 - Region - PrepareData.R  (run for "Figure 5 - Region.R")
## Per run and region: the same LMDI growth decomposition as
## "Figure 5 - Alt1 - PrepareData.R" STEP 1 (16 terms + Total), applied to each
## region's own population, GDP per capita and primary consumption,
## 2024-FORECAST_END. Terms are rescaled per run and region to sum to the
## region's CAGR of total primary consumption.
## Regional population / GDP: 2024 regional anchors x the run's blended SSP
## indices (as world_by_run in "Figure 5 - Sensitivity - PrepareData.R", but
## kept by region instead of summed).
## Reads: Results/MC/mc_results.parquet, Results/MC/mc_state_2024.csv (2024, the
##   same in every run), Parameters/IIASA-Trajectories/ssp_drivers.csv,
##   Parameters/Worldbank-GDP/gdp_region.csv, Parameters/UN-Population/population_region_historical.csv
## Writes: Parameters/Intermediate/Figure5_Region_Decomposition.csv (run_id, region, term, pct_yr)
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(arrow)

cat("=== Figure 5 - Region - Prepare Data ===\n\n")

T_YRS <- FORECAST_END - 2024L


# STEP 1: Load 2024 and FORECAST_END results by region ----------------------------

cat("STEP 1: Load results by region\n")

results_reg <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year %in% c(2024L, FORECAST_END)) |>
  dplyr::select(
    run_id,
    region,
    material_group,
    year,
    primary_consumption_Mt,
    primary_consumption_Mt_pure,
    total_inflow_Mt,
    in_use_stock_Mt,
    waste_Mt_pure,
    secondary_supply_Mt_pure,
    secondary_spilled_Mt,
    ssp_lo,
    ssp_hi,
    ssp_share_lo
  ) |>
  dplyr::collect()
# 2024 (base year), the same in every run: mc_state_2024.csv (03-RunSimulations.R)
results_reg <- dplyr::bind_rows(
  tidyr::crossing(
    results_reg |> dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo),
    read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |> dplyr::select(-material_key)
  ),
  results_reg
)

cat("  Runs:", dplyr::n_distinct(results_reg$run_id), "| Regions:", dplyr::n_distinct(results_reg$region), "\n")


# STEP 2: Regional population and GDP per run (continuous SSP blend) --------------

cat("STEP 2: Regional population and GDP per run\n")

run_ssp <- results_reg |> dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo)

base_2024 <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L) |>
  dplyr::select(region = Region, gdp_2024 = GDP_PPP2021USD) |>
  dplyr::left_join(
    read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
      dplyr::filter(year == 2024L) |>
      dplyr::select(region = Region, pop_2024 = population),
    by = "region"
  )

ssp_idx <- read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE) |>
  dplyr::filter(variable %in% c("Population", "GDP|PPP [per capita]"), year %in% c(2024L, FORECAST_END)) |>
  dplyr::select(scenario, region, year, variable, index)

region_by_run <- run_ssp |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_lo = scenario, idx_lo = index), by = "ssp_lo", relationship = "many-to-many") |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_hi = scenario, idx_hi = index), by = c("ssp_hi", "region", "year", "variable")) |>
  dplyr::mutate(idx = ssp_share_lo * idx_lo + (1 - ssp_share_lo) * idx_hi) |>
  dplyr::select(run_id, region, year, variable, idx) |>
  tidyr::pivot_wider(names_from = variable, values_from = idx) |>
  dplyr::left_join(base_2024, by = "region") |>
  dplyr::transmute(run_id, region, year, reg_pop = pop_2024 * Population, reg_gdp = gdp_2024 * Population * `GDP|PPP [per capita]`)


# STEP 3: LMDI growth decomposition per run and region ----------------------------
# Same identities and term definitions as "Figure 5 - Alt1 - PrepareData.R" STEP 1,
# with world population / GDP replaced by the region's own.

cat("STEP 3: growth decomposition by region\n")

dec_raw <- results_reg |>
  dplyr::mutate(
    grp = dplyr::case_when(
      material_group == "biomass" ~ "bio",
      material_group == "fossil_fuels" ~ "fos",
      material_group == "metal_fe" ~ "fe",
      material_group == "metal_cu" ~ "cu",
      material_group == "metal_al" ~ "al",
      material_group == "metal_othernonfe" ~ "oth",
      material_group == "metal_gold" ~ "au",
      material_group == "nonmetallic_minerals" ~ "min"
    )
  ) |>
  dplyr::group_by(run_id, region, grp, year) |>
  dplyr::summarise(
    M = sum(primary_consumption_Mt, na.rm = TRUE), # metals: ore
    Prim = sum(primary_consumption_Mt_pure, na.rm = TRUE), # metals: metal mass
    In = sum(total_inflow_Mt, na.rm = TRUE),
    S = sum(in_use_stock_Mt, na.rm = TRUE),
    Out = sum(waste_Mt_pure, na.rm = TRUE),
    Pool = sum(secondary_supply_Mt_pure + secondary_spilled_Mt, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::left_join(region_by_run, by = c("run_id", "region", "year")) |>
  dplyr::mutate(yr = dplyr::if_else(year == 2024L, "a", "b")) |>
  dplyr::select(-year) |>
  tidyr::pivot_wider(names_from = yr, values_from = c(M, Prim, In, S, Out, Pool, reg_pop, reg_gdp))

# Material groups absent from a region in both years contribute nothing; groups
# with zero consumption in only one of the two years get the small-value floor below
cat(sprintf(
  "  (run, region, group) rows with zero consumption in both years (dropped): %d | in one year only (floored): %d\n",
  sum(dec_raw$M_a <= 0 & dec_raw$M_b <= 0), sum(xor(dec_raw$M_a <= 0, dec_raw$M_b <= 0))
))
dec_raw <- dec_raw |> dplyr::filter(!(M_a <= 0 & M_b <= 0))

# Small-value strategy (Ang & Liu 2007): zeros replaced by 1e-10 Mt so the log
# terms stay finite; totals stay exact. Mainly Sub-Saharan Africa Fe primary = 0
# in one of the two years: its whole Fe change then falls in "Ferrous recycling".
ZERO_FLOOR <- 1e-10
dec_raw <- dec_raw |>
  dplyr::mutate(dplyr::across(c(M_a, M_b, Prim_a, Prim_b, In_a, In_b, S_a, S_b, Out_a, Out_b), \(v) pmax(v, ZERO_FLOOR)))

dec <- dec_raw |>
  dplyr::group_by(run_id, region) |>
  dplyr::mutate(Mtot_a = sum(M_a), Mtot_b = sum(M_b)) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    I_a = M_a / reg_gdp_a,
    I_b = M_b / reg_gdp_b,
    Itot_a = Mtot_a / reg_gdp_a,
    Itot_b = Mtot_b / reg_gdp_b,
    L_g = dplyr::if_else(abs(log(I_b / I_a)) < 1e-10, I_a, (I_b - I_a) / log(I_b / I_a)),
    L_tot = dplyr::if_else(abs(log(Itot_b / Itot_a)) < 1e-10, Itot_a, (Itot_b - Itot_a) / log(Itot_b / Itot_a)),
    k = L_g / L_tot * 100 / T_YRS, # w_g -> %/yr
    d_pop = log(reg_pop_b / reg_pop_a),
    d_gpc = log((reg_gdp_b / reg_pop_b) / (reg_gdp_a / reg_pop_a)),
    d_int = log((M_b / reg_gdp_b) / (M_a / reg_gdp_a)), # flows: M/G
    d_sg = log((S_b / reg_gdp_b) / (S_a / reg_gdp_a)), # stocks: S/G
    d_ret = log((Out_b / S_b) / (Out_a / S_a)), # stocks: lifetime retirement rate
    d_sgr = log((In_b / Out_b) / (In_a / Out_a)), # stocks: stock growth
    d_sec = log((Prim_b / In_b) / (Prim_a / In_a)), # stocks: primary share of inflow
    d_ore = log((M_b / Prim_b) / (M_a / Prim_a)), # metals: ore per t metal (1 / grade)
    PrimU_a = In_a - Pool_a,
    PrimU_b = In_b - Pool_b,
    cap_ok = grp == "min" & PrimU_a > 0 & PrimU_b > 0,
    d_drate = dplyr::if_else(cap_ok, log((PrimU_b / In_b) / (PrimU_a / In_a)), d_sec),
    d_cap = d_sec - d_drate
  )
cat(sprintf(
  "  Minerals (run, region) rows without a downcycling rate / caps split (uncapped primary <= 0): %d\n",
  sum(dec$grp == "min" & !dec$cap_ok)
))

met <- c("fe", "cu", "al", "oth") # stock metals
nfe <- c("cu", "al", "oth")
reg_dec <- dec |>
  dplyr::group_by(run_id, region) |>
  dplyr::summarise(
    `Population` = 100 / T_YRS * dplyr::first(d_pop),
    `GDP per capita` = 100 / T_YRS * dplyr::first(d_gpc),
    `Biomass per GDP` = sum((k * d_int)[grp == "bio"]),
    `Fossil fuels per GDP` = sum((k * d_int)[grp == "fos"]),
    `Metal stock per GDP` = sum((k * d_sg)[grp %in% met]) + sum((k * d_int)[grp == "au"]),
    `Mineral stock per GDP` = sum((k * d_sg)[grp == "min"]),
    `Metal lifetime retirement rate` = sum((k * d_ret)[grp %in% met]),
    `Metal stock growth` = sum((k * d_sgr)[grp %in% met]),
    `Mineral lifetime retirement rate` = sum((k * d_ret)[grp == "min"]),
    `Mineral stock growth` = sum((k * d_sgr)[grp == "min"]),
    `Ferrous recycling` = sum((k * d_sec)[grp == "fe"]),
    `Non-ferrous recycling` = sum((k * d_sec)[grp %in% nfe]),
    `Mineral downcycling rate` = sum((k * d_drate)[grp == "min"]),
    `Mineral absorption caps` = sum((k * d_cap)[grp == "min"]),
    `Fe ore grade` = sum((k * d_ore)[grp == "fe"]),
    `Non-Fe ore grade` = sum((k * d_ore)[grp %in% nfe]),
    Total = 100 / T_YRS * log(dplyr::first(Mtot_b) / dplyr::first(Mtot_a)),
    .groups = "drop"
  )

# Log growth -> CAGR: every term of a run and region scaled by CAGR / log rate
reg_dec <- reg_dec |>
  dplyr::mutate(
    cagr_scale = dplyr::if_else(abs(Total) < 1e-12, 1, (exp(Total / 100) - 1) / (Total / 100)),
    dplyr::across(-c(run_id, region, cagr_scale), \(v) v * cagr_scale)
  ) |>
  dplyr::select(-cagr_scale)

# Identity check per region; non-finite terms flag zero stocks / flows in a region
term_cols <- setdiff(names(reg_dec), c("run_id", "region", "Total"))
reg_dec$resid <- reg_dec$Total - rowSums(reg_dec[, term_cols])
cat("  Identity check and non-finite rows by region:\n")
print(
  reg_dec |>
    dplyr::group_by(region) |>
    dplyr::summarise(
      max_abs_resid = max(abs(resid), na.rm = TRUE),
      n_nonfinite_rows = sum(!is.finite(resid)),
      median_total_pct_yr = round(stats::median(Total, na.rm = TRUE), 2),
      .groups = "drop"
    ) |>
    as.data.frame()
)
reg_dec <- reg_dec |> dplyr::filter(is.finite(resid)) |> dplyr::select(-resid)

reg_long <- reg_dec |> tidyr::pivot_longer(-c(run_id, region), names_to = "term", values_to = "pct_yr")


# STEP 4: Save ---------------------------------------------------------------------

readr::write_csv(reg_long, "Parameters/Intermediate/Figure5_Region_Decomposition.csv")
cat("  Saved: Parameters/Intermediate/Figure5_Region_Decomposition.csv\n")

cat("=== Figure 5 - Region - Prepare Data done ===\n")

# EoF
