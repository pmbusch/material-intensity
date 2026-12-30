## =============================================================================
## Figure 3 - Sensitivity - PrepareData.R
## Runs the expensive modelling once and caches the results for
## "Figure 3 - Sensitivity.R" (ExtFig05 panel a), "Figure 3 - Alt1.R" (ExtFig05),
## "Figure 3 - Decomposition.R" (main Figure 3) and "Figure 5 - Climate.R" (panel a).
##
## Growth outcome: TOTAL (population-inclusive) material consumption CAGR,
## 2024-FORECAST_END, from mc_decoupling.parquet (variant_id == FIG_VARIANT_ID,
## material_group == "Total") -- mf_total_cagr (mat_cagr) and gdp_total_cagr
## (gdp_cagr). "Absolute decoupling" here is simply mat_cagr < 0.
##
## Variable importance: LightGBM + TreeSHAP surrogate of mat_cagr ~ every MC
##   lever (u-space), mean |SHAP| aggregated within 4 growth-rate bins (<0%,
##   0-1%, 1-2%, >2%); top levers plus "Other", family-shaded colours.
## Run-level growth: growth_df (mat_cagr, gdp_cagr, abs_decouple), plus a
##   "selected" subset: runs below the lm(mat_cagr ~ gdp_cagr) line by more
##   than SE_MULT x its residual standard error.
## Densities: per run, FORECAST_END world primary consumption per capita by
##   material category, split into Low / High groups by a 2060 world metric
##   (DENSITY_GROUPS: biomass t/cap, fossil energy intensity MJ/$, metal and
##   mineral stock intensity kg/$), plus 0% / +2.5%/yr growth reference lines
##   from the 2024 level.
##
## Output (Parameters/Intermediate/):
##   Figure5_GrowthImportance.csv - variable importance, stacked-bar data
##   Figure5_Scatter.csv          - run-level growth/decoupling/selected
##   Figure5_Densities.csv        - per-run 2060 per-capita consumption + group
##   Figure5_DensityLines.csv     - 0% / +2.5%/yr reference lines + group thresholds
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

library(arrow)
library(lightgbm)

cat("=== Figure 3 - Sensitivity - Prepare Data ===\n\n")

GROWTH_WINDOW_START <- 2024L # base year; matches FIG_VARIANT_ID below
FIG_VARIANT_ID <- "window_2024_2060"
N_TOP_OTHER <- 8L # panel a: population + GDP-per-capita growth + top-N other levers by global mean |SHAP|, rest collapsed to "Other"

GROWTH_BIN_BREAKS <- c(-Inf, 0, 0.01, 0.02, Inf)
GROWTH_BIN_LEVELS <- c("<0%", "0-1%", "1-2%", ">2%")

SE_MULT <- 1 # panel b "selected" subset: residual below the growth regression line by more than SE_MULT x sigma
ENERGY_DENSITY_MJ_PER_KG <- c("Coal" = 25.8, "Petroleum" = 42.3, "Natural Gas" = 48.0) # IPCC (2006) default NCVs, same as Figure 4

# Panel d: 2060 world metric per material that splits runs into a Low / High
# group; metals/minerals also require the run's recovery rate (world rate
# achieved at FORECAST_END: mean of Fe and pooled non-Fe recycling, or downcycling):
#   Low  = metric < lo AND rate > low_rate_min;  High = metric > hi AND rate < high_rate_max
# Thresholds are read from the run results (STEP 8b): lo / hi = DENSITY_Q_LO /
# DENSITY_Q_HI quantiles of the 2060 metric, rate threshold = median sampled rate
DENSITY_GROUPS <- tibble::tribble(
  ~material               , ~metric_label              , ~unit   , ~rate_label   ,
  "Biomass"               , "biomass consumption"      , "t/cap" , NA_character_ ,
  "Fossil fuels"          , "primary energy intensity" , "MJ/$"  , NA_character_ ,
  "Metal ores"            , "metal stock intensity"    , "kg/$"  , "recycled"    ,
  "Non-metallic minerals" , "mineral stock intensity"  , "kg/$"  , "downcycled"
)
DENSITY_Q_LO <- 1 / 3 # metric terciles, as in S29
DENSITY_Q_HI <- 2 / 3
SSP_GROWTH_YEARS <- FORECAST_END - 2024L # ssp_u bound window (2024->FORECAST_END)

family_pal <- c(
  "Driver SSP" = "#1f78b4",
  "Regional divergence" = "#6a3d9a",
  "Intensity" = "#e31a1c",
  "Material recovery" = "#33a02c",
  "Mining" = "#8c510a",
  "Lifetime" = "#ff7f00",
  "Other" = "#999999"
)


# STEP 1: Load data ---------------------------------------------------------------

cat("STEP 1: Load data\n")

input_matrix <- read_csv("Parameters/Simulation/mc_input_matrix.csv", show_col_types = FALSE) |> arrange(run_id)
decoupling <- arrow::read_parquet("Results/MC/mc_decoupling.parquet")
ssp_drivers <- read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)

# Each run's SSP label (closest world GDP/cap growth, 03-RunSimulations.R STEP 4)
# and its achieved world population / GDP-per-capita annual growth 2024 ->
# FORECAST_END (panel a driver features)
ssp_assign <- read_csv("Results/MC/mc_ssp_assignment.csv", show_col_types = FALSE)
run_dom <- ssp_assign |> dplyr::select(run_id, ssp = ssp_label)

feature_cols <- input_matrix |> dplyr::select(-run_id) |> names()
n_feat <- length(feature_cols)

cat("  Runs:", n_distinct(input_matrix$run_id), " | Features:", n_feat, "\n\n")


# STEP 2: Growth outcome per run -- TOTAL material/GDP CAGR, 2024-FORECAST_END ----

cat("STEP 2: Growth outcome per run (Total, ", FIG_VARIANT_ID, ")\n", sep = "")

growth_df <- decoupling |>
  dplyr::filter(variant_id == FIG_VARIANT_ID, material_group == "Total") |>
  dplyr::transmute(run_id, mat_cagr = mf_total_cagr, gdp_cagr = gdp_total_cagr) |>
  tidyr::drop_na(mat_cagr, gdp_cagr) |>
  dplyr::left_join(run_dom, by = "run_id") |> # dominant SSP (panel b point colour)
  # World fossil index per run (03-RunSimulations.R)
  dplyr::left_join(
    readr::read_csv("Results/MC/mc_power_run_link.csv", show_col_types = FALSE) |> dplyr::select(run_id, fossil_index_world),
    by = "run_id"
  ) |>
  dplyr::mutate(
    abs_decouple = mat_cagr < 0,
    growth_bin = cut(mat_cagr, breaks = GROWTH_BIN_BREAKS, labels = GROWTH_BIN_LEVELS, right = FALSE)
  )

# "Selected" subset (panel b): runs clearly BELOW the material-vs-GDP growth
# regression line -- residual of lm(mat_cagr ~ gdp_cagr) below -SE_MULT x the
# regression's residual standard error (sigma), i.e. less material growth
# than their GDP growth would predict. Replaces the former top-10%
# composite-rank "high GDP / low material growth" subset.
fit_growth <- lm(mat_cagr ~ gdp_cagr, data = growth_df)
growth_df <- growth_df |>
  dplyr::mutate(
    fit_mat_cagr = unname(fitted(fit_growth)),
    resid_sigma = summary(fit_growth)$sigma,
    se_mult = SE_MULT,
    selected = (mat_cagr - fit_mat_cagr) < -SE_MULT * resid_sigma
  )

cat("  Runs with valid growth outcome:", nrow(growth_df), "| Absolute decoupling:", sum(growth_df$abs_decouple), "| Selected (below regression line by >", SE_MULT, "SE):", sum(growth_df$selected), "\n")
cat("  Growth bin counts:\n")
print(table(growth_df$growth_bin))
cat("\n")


# STEP 3: Real-value bounds & units per parameter (reused from "Figure 7 - PrepareData.R" STEP 3, verbatim) ----

cat("STEP 3: Real-value bounds & units per parameter\n")

# Intensity bounds (world kg/$ = 2024-GDP-weighted regional endpoint bounds,
# flows averaged across SSPs) -- written by 01-Sampling.R; display only.
bound_lkp_intensity <- readr::read_csv("Parameters/Simulation/intensity_world_bounds.csv", show_col_types = FALSE) |>
  dplyr::select(param, bound_min, bound_max, bound_central) |>
  dplyr::mutate(unit = "kg_usd")

# SSP position (population / GDP-per-capita) real-unit range: the [0,1] draw
# locates a point between the two bracketing SSPs' world growth ratios
# (2024 -> FORECAST_END), same ranking as 03-RunSimulations.R STEP 3.
world_agg_bounds <- ssp_drivers |>
  dplyr::filter(variable %in% c("Population", "GDP|PPP"), year %in% c(2024L, FORECAST_END), scenario %in% SSP_SAMPLED) |>
  dplyr::select(scenario, region, variable, year, value) |>
  tidyr::pivot_wider(names_from = variable, values_from = value) |>
  dplyr::group_by(scenario, year) |>
  dplyr::summarise(
    pop_world = sum(Population, na.rm = TRUE),
    gdp_world = sum(`GDP|PPP`, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(gdppc_world = gdp_world / pop_world)

world_2024_bounds <- world_agg_bounds |>
  dplyr::filter(year == 2024L) |>
  dplyr::select(scenario, pop_base = pop_world, gdppc_base = gdppc_world)
world_end_bounds <- world_agg_bounds |>
  dplyr::filter(year == FORECAST_END) |>
  dplyr::select(scenario, pop_end = pop_world, gdppc_end = gdppc_world)

ssp_ratio_pop <- world_end_bounds |>
  dplyr::left_join(world_2024_bounds, by = "scenario") |>
  dplyr::mutate(val = pop_end / pop_base)
ssp_ratio_gdp <- world_end_bounds |>
  dplyr::left_join(world_2024_bounds, by = "scenario") |>
  dplyr::mutate(val = gdppc_end / gdppc_base)
# Total (not per-capita) world GDP ratio -- ssp_u moves population and GDP/capita
# together, so its panel c effect is expressed per +1pp of TOTAL GDP growth
ssp_ratio_gdp_total <- world_end_bounds |>
  dplyr::left_join(world_2024_bounds, by = "scenario") |>
  dplyr::mutate(val = (pop_end * gdppc_end) / (pop_base * gdppc_base))

# Lifetimes: one draw per sub_use, each with its own range (Lifetimes sheet)
bound_lkp_lifetime <- dplyr::bind_rows(
  LIFETIME_SAMPLE_PARAMS |>
    dplyr::transmute(param = paste0("lifetime_mean_", sub_use), bound_min = mean_life_min, bound_max = mean_life_max, unit = "yrs"),
  LIFETIME_SAMPLE_PARAMS |>
    dplyr::transmute(param = paste0("lifetime_k_", sub_use), bound_min = k_min, bound_max = k_max, unit = "shape")
)

# Global scalars (MC_PARAMS, 00-Parameters.R): min/central/max, sampled
# semi-uniformly around the central value (STEP 4 applies the same mapping)
bound_lkp_scalar <- dplyr::bind_rows(
  MC_PARAMS |>
    dplyr::transmute(
      param = col,
      bound_min = min,
      bound_max = max,
      bound_central = central,
      unit = dplyr::case_when(
        col %in% c("target_year", "recyc_convergence_yr") ~ "year_abs",
        col == "stock_pc_cap_construction" ~ "t_per_person", # ceiling on construction mineral stock per person
        TRUE ~ "pct"
      )
    ),
  # Population/GDP-per-capita: real-unit bound is the ANNUALIZED equivalent
  # growth rate (ratio^(1/SSP_GROWTH_YEARS) - 1), not the raw cumulative
  # 2024->FORECAST_END ratio -- so a lever regression coefficient here is
  # directly "growth-outcome pp per +1pp of population/GDP-per-capita annual
  # growth", matching every other lever's fixed real-unit delta convention
  # used in panel c (STEP 7 below).
  tibble::tibble(
    param = "ssp_u",
    bound_min = min(ssp_ratio_gdp_total$val)^(1 / SSP_GROWTH_YEARS) - 1,
    bound_max = max(ssp_ratio_gdp_total$val)^(1 / SSP_GROWTH_YEARS) - 1,
    bound_central = NA_real_,
    unit = "pct_annual"
  )
)

bound_lkp <- dplyr::bind_rows(bound_lkp_scalar, bound_lkp_intensity, bound_lkp_lifetime)

missing_bounds <- setdiff(feature_cols, bound_lkp$param)
if (length(missing_bounds) > 0L) {
  cat("  WARNING: no real-unit bounds for:", paste(missing_bounds, collapse = ", "), "-- using raw [0,1] draw as its own unit.\n")
  bound_lkp <- dplyr::bind_rows(bound_lkp, tibble::tibble(param = missing_bounds, bound_min = 0, bound_max = 1, unit = "u_raw"))
}
stopifnot(all(feature_cols %in% bound_lkp$param))

cat("  Parameters with real-value bounds:", nrow(bound_lkp), "of", n_feat, "\n\n")


# STEP 4: Rescale draws to real units (feeds panel c's regression, STEP 7) --------

cat("STEP 4: Rescale draws to real units\n")

# Linear min..max, except global scalars with a central value: semi-uniform
# (u < 0.5 -> min..central, else central..max), as in 03-RunSimulations.R
real_matrix <- input_matrix
for (p in feature_cols) {
  bmin <- bound_lkp$bound_min[bound_lkp$param == p]
  bmax <- bound_lkp$bound_max[bound_lkp$param == p]
  bcen <- bound_lkp$bound_central[bound_lkp$param == p]
  u <- real_matrix[[p]]
  if (is.na(bcen)) {
    real_matrix[[p]] <- bmin + u * (bmax - bmin)
  } else {
    real_matrix[[p]] <- ifelse(u < 0.5, bmin + 2 * u * (bcen - bmin), bcen + 2 * (u - 0.5) * (bmax - bcen))
  }
}

# Recycling and downcycling: the sampled endpoint is region-specific (never
# below the region's 2024 rate), so the real value of each run is the world
# rate achieved at FORECAST_END (recovered / end-of-life waste over regions;
# Results/MC/mc_recovery_rate_world.csv from 04-Diagnostics.R)
recovery_world <- readr::read_csv("Results/MC/mc_recovery_rate_world.csv", show_col_types = FALSE) |>
  tidyr::pivot_wider(names_from = material_group, values_from = rate_world)
real_matrix <- real_matrix |>
  dplyr::select(-recycling_rate_fe, -recycling_rate_cu, -recycling_rate_al, -recycling_rate_othernonfe, -downcycling) |>
  dplyr::left_join(
    recovery_world |>
      dplyr::transmute(
        run_id,
        recycling_rate_fe = metal_fe, recycling_rate_cu = metal_cu, recycling_rate_al = metal_al,
        recycling_rate_othernonfe = metal_othernonfe, downcycling = nonmetallic_minerals
      ),
    by = "run_id"
  )

# Pooled non-Fe levers (real units) for the material-level panels: 2024 world
# ore-weighted mean of the Cu, Al and other non-Fe draws. Not regression
# features (feature_cols keeps the six per-metal levers).
nonfe_ore_w <- readr::read_csv("Parameters/MaterialFlows/nonfe_split_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L, nonfe_sub != "Gold") |>
  dplyr::group_by(nonfe_sub) |>
  dplyr::summarise(ore = sum(DMC_Mt), .groups = "drop") |>
  dplyr::mutate(w = ore / sum(ore))
w_cu <- nonfe_ore_w$w[nonfe_ore_w$nonfe_sub == "Copper"]
w_al <- nonfe_ore_w$w[nonfe_ore_w$nonfe_sub == "Bauxite"]
w_oth <- nonfe_ore_w$w[nonfe_ore_w$nonfe_sub == "Other non-ferrous"]
real_matrix <- real_matrix |>
  dplyr::mutate(
    grade_ore_nonfe = w_cu * grade_ore_cu + w_al * grade_ore_al + w_oth * grade_ore_othernonfe,
    recycling_rate_nonfe = w_cu * recycling_rate_cu + w_al * recycling_rate_al + w_oth * recycling_rate_othernonfe
  )


# STEP 5: Display labels & family classification (36 levers, reused from "Figure 7 - PrepareData.R" STEP 5, verbatim) ----

cat("STEP 5: Display labels & family classification\n")

label_map <- c(
  ssp_u = "SSP position",
  target_year = "Intensity target year",
  intensity_crops_global = "M/G: Crops",
  intensity_grazed_biomass_global = "M/G: Grazed biomass",
  intensity_wood_global = "M/G: Wood",
  intensity_coal_global = "M/G: Coal",
  intensity_gas_global = "M/G: Natural gas",
  intensity_oil_global = "M/G: Oil",
  intensity_buildings_metalOres_global = "S/G: Buildings metal",
  intensity_buildings_nonMetallic_global = "S/G: Buildings minerals",
  intensity_civil_metalOres_global = "S/G: Infrastructure metal",
  intensity_civil_nonMetallic_global = "S/G: Infrastructure minerals",
  intensity_machinery_metalOres_global = "S/G: Machinery metal",
  intensity_sl_products_metalOres_global = "S/G: Short-lived metal",
  recycling_rate_fe = "Recycling % - Fe",
  recycling_rate_cu = "Recycling % - Cu",
  recycling_rate_al = "Recycling % - Al",
  recycling_rate_othernonfe = "Recycling % - Other non-Fe",
  grade_ore_fe = "Ore grade - Fe",
  grade_ore_cu = "Ore grade - Cu",
  grade_ore_al = "Ore grade - Al",
  grade_ore_othernonfe = "Ore grade - Other non-Fe",
  recyc_convergence_yr = "Recycling target year",
  downcycling = "Downcycling %",
  share_recovered_to_agg = "Recovered waste to aggregate %",
  max_secondary_build_civil = "Max secondary: Buildings & civil",
  max_secondary_roads = "Max secondary: Roads",
  share_concrete_buildings = "Concrete share: Buildings",
  share_concrete_civil = "Concrete share: Civil",
  share_agg_concrete = "Coarse aggregate share of concrete",
  share_granular_road = "Granular share: Roads",
  stock_pc_cap_construction = "S/P ceiling: Construction",
  lifetime_mean_residential = "Lifetime Residential",
  lifetime_mean_non_residential = "Lifetime Non-residential",
  lifetime_mean_roads = "Lifetime Roads",
  lifetime_mean_civil_engineering = "Lifetime Civil engineering",
  lifetime_mean_machinery_group = "Lifetime Machinery",
  lifetime_mean_vehicles_group = "Lifetime Vehicles",
  lifetime_mean_durables = "Lifetime Durables",
  lifetime_mean_packaging = "Lifetime Packaging",
  lifetime_k_residential = "Lifetime shape: Residential",
  lifetime_k_non_residential = "Lifetime shape: Non-residential",
  lifetime_k_roads = "Lifetime shape: Roads",
  lifetime_k_civil_engineering = "Lifetime shape: Civil engineering",
  lifetime_k_machinery_group = "Lifetime shape: Machinery",
  lifetime_k_vehicles_group = "Lifetime shape: Vehicles",
  lifetime_k_durables = "Lifetime shape: Durables",
  lifetime_k_packaging = "Lifetime shape: Packaging"
)
col_labels <- label_map[feature_cols]
names(col_labels) <- feature_cols

family_by_param <- tibble::tibble(param = feature_cols) |>
  dplyr::mutate(
    family = dplyr::case_when(
      param %in% c("ssp_u") ~ "Driver SSP",
      stringr::str_detect(param, "grade_ore") ~ "Mining",
      stringr::str_detect(param, "intensity|target_year|stock_pc_cap") ~ "Intensity",
      stringr::str_detect(param, "recyc|downcycl|max_secondary|^share_") ~ "Material recovery",
      stringr::str_detect(param, "lifetime") ~ "Lifetime",
      TRUE ~ "Other"
    ),
    display_label = col_labels[param]
  ) |>
  dplyr::left_join(bound_lkp |> dplyr::select(param, unit), by = "param")

# Panel a only: the ssp_u draw is replaced by the run's achieved world
# population and GDP-per-capita annual growth, so each driver gets its own segment
ssp_feats <- c("pop_growth", "gdppc_growth")
col_labels[ssp_feats] <- c("Population", "GDP per capita")
family_by_param <- family_by_param |>
  dplyr::bind_rows(tibble::tibble(param = ssp_feats, family = "Driver SSP", display_label = col_labels[ssp_feats], unit = "pct_annual"))


# STEP 6: Panel a -- LightGBM + TreeSHAP on growth rate, binned by growth category ----

cat("STEP 6: Panel a -- LightGBM + SHAP on growth rate\n")

# World population and GDP-per-capita growth instead of the ssp_u draw
shap_cols <- c(setdiff(feature_cols, "ssp_u"), ssp_feats)

df_shap <- input_matrix |>
  dplyr::inner_join(growth_df |> dplyr::select(run_id, mat_cagr, growth_bin), by = "run_id") |>
  dplyr::left_join(ssp_assign |> dplyr::select(run_id, dplyr::all_of(ssp_feats)), by = "run_id")

X <- as.matrix(df_shap[, shap_cols])
y <- df_shap$mat_cagr

set.seed(GLOBAL_SEED)
n <- nrow(X)
train_idx <- sample(n, floor(0.8 * n))
test_idx <- setdiff(seq_len(n), train_idx)

dtrain <- lgb.Dataset(X[train_idx, ], label = y[train_idx])
lgb_params <- list(
  objective = "regression", metric = "rmse", num_leaves = 63L, learning_rate = 0.05,
  feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 5L, verbose = -1L
)
model <- lgb.train(params = lgb_params, data = dtrain, nrounds = 1000L, verbose = -1L)

y_pred_test <- predict(model, X[test_idx, ])
r2 <- 1 - sum((y[test_idx] - y_pred_test)^2) / sum((y[test_idx] - mean(y[test_idx]))^2)

if (r2 < 0.80) {
  cat(sprintf("  LightGBM R2 = %.4f < 0.80 -- retrying with a larger surrogate\n", r2))
  lgb_params$num_leaves <- 127L
  model <- lgb.train(params = lgb_params, data = dtrain, nrounds = 1500L, verbose = -1L)
  y_pred_test <- predict(model, X[test_idx, ])
  r2 <- 1 - sum((y[test_idx] - y_pred_test)^2) / sum((y[test_idx] - mean(y[test_idx]))^2)
}
cat(sprintf("  LightGBM held-out R2 = %.4f (growth rate outcome)\n", r2))

shap_vals <- predict(model, X, type = "contrib")[, seq_len(length(shap_cols))]
colnames(shap_vals) <- shap_cols

# Top-N levers by GLOBAL mean |SHAP| (same param set shown in every growth
# bin, so a lever's presence/absence across bins is comparable) + "Other".
global_mean_shap <- colMeans(abs(shap_vals))
param_order <- sort(global_mean_shap, decreasing = TRUE)
# Population and GDP per capita are always shown, plus the top other levers
top_params <- c(ssp_feats, head(setdiff(names(param_order), ssp_feats), N_TOP_OTHER))
other_params <- setdiff(names(param_order), top_params)

shap_abs_df <- as.data.frame(abs(shap_vals))
shap_abs_df$growth_bin <- df_shap$growth_bin

bin_means <- shap_abs_df |> dplyr::group_by(growth_bin) |> dplyr::summarise(dplyr::across(dplyr::all_of(shap_cols), mean), .groups = "drop")
bin_mat <- as.matrix(bin_means[, shap_cols])
rownames(bin_mat) <- as.character(bin_means$growth_bin)
bin_norm <- sweep(bin_mat, 1, rowSums(bin_mat), "/") * 100

bin_top <- bin_norm[, top_params, drop = FALSE]
bin_top <- cbind(bin_top, Other = rowSums(bin_norm[, other_params, drop = FALSE]))

# Family-shaded colour ramp (identical recipe to "Figure 5 - PrepareData.R"
# STEP 7, project-wide family_pal) -- ramped across EVERY member of a family
# (not just the top-10 subset shown here), so a given lever's shade matches
# whatever this same family_pal/family_by_param recipe assigns it in Figure 7
# / Figure 5, keeping colour consistent across figures (Figure Design
# Pre-Prompt: "Enforce color consistency across figures within the same
# project").
stack_order_params <- rev(top_params)
all_labels_ordered <- c(col_labels[top_params], "Other")

fam_rows_all <- family_by_param |> dplyr::filter(param != "ssp_u") |> dplyr::arrange(family, display_label) # ssp_u not in panel a
SHAP_PARAM_COLORS <- c("Other" = family_pal[["Other"]])
for (fam in setdiff(names(family_pal), "Other")) {
  fam_rows <- fam_rows_all |> dplyr::filter(family == fam)
  n_fam <- nrow(fam_rows)
  if (n_fam == 0L) next
  base_rgb <- grDevices::col2rgb(family_pal[[fam]]) / 255
  light_rgb <- pmin(1, base_rgb + (1 - base_rgb) * 0.6)
  dark_rgb <- base_rgb * 0.55
  light_hex <- grDevices::rgb(light_rgb[1], light_rgb[2], light_rgb[3])
  dark_hex <- grDevices::rgb(dark_rgb[1], dark_rgb[2], dark_rgb[3])
  fam_shades <- if (n_fam == 1) family_pal[[fam]] else grDevices::colorRampPalette(c(light_hex, family_pal[[fam]], dark_hex))(n_fam)
  SHAP_PARAM_COLORS <- c(SHAP_PARAM_COLORS, stats::setNames(fam_shades, fam_rows$display_label))
}
fill_vals <- setNames(
  vapply(as.character(all_labels_ordered), function(lbl) if (lbl %in% names(SHAP_PARAM_COLORS)) SHAP_PARAM_COLORS[[lbl]] else "#AAAAAA", character(1L)),
  all_labels_ordered
)

plot_df_a <- as_tibble(bin_top, rownames = "growth_bin") |>
  dplyr::mutate(growth_bin = factor(growth_bin, levels = GROWTH_BIN_LEVELS)) |>
  tidyr::pivot_longer(cols = -growth_bin, names_to = "parameter", values_to = "pct") |>
  dplyr::mutate(
    display_label = if_else(parameter == "Other", "Other", col_labels[parameter]),
    fill_hex = fill_vals[display_label],
    display_label_factor = factor(display_label, levels = rev(all_labels_ordered)),
    stack_order = as.integer(display_label_factor)
  )

cat("  Top parameters:", paste(col_labels[top_params], collapse = ", "), "\n\n")


# STEP 7: 2060 per-capita consumption per material, Low/High groups ---------------
# World totals first, then ratios (same aggregation as Figure 2): per run,
# primary consumption, in-use stock and fossil energy are summed over regions
# and divided by the run's world population / GDP (continuous SSP blend,
# region-level 2024 anchors x blended indices).

cat("STEP 7: per-capita consumption densities\n")

results_fig <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year == FORECAST_END) |>
  dplyr::select(run_id, region, material_group, material_key, year, primary_consumption_Mt, in_use_stock_Mt, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::collect()

run_ssp <- results_fig |> dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo)

# 2024 (base year), the same in every run: mc_state_2024.csv (03-RunSimulations.R)
results_fig <- dplyr::bind_rows(
  tidyr::crossing(
    run_ssp,
    read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |>
      dplyr::select(region, material_group, material_key, year, primary_consumption_Mt, in_use_stock_Mt)
  ),
  results_fig
)

base_2024 <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L) |>
  dplyr::select(region = Region, gdp_2024 = GDP_PPP2021USD) |>
  dplyr::left_join(
    read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
      dplyr::filter(year == 2024L) |>
      dplyr::select(region = Region, pop_2024 = population),
    by = "region"
  )

ssp_idx <- ssp_drivers |>
  dplyr::filter(variable %in% c("Population", "GDP|PPP [per capita]"), year %in% c(GROWTH_WINDOW_START, FORECAST_END)) |>
  dplyr::select(scenario, region, year, variable, index)

world_by_run <- run_ssp |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_lo = scenario, idx_lo = index), by = "ssp_lo", relationship = "many-to-many") |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_hi = scenario, idx_hi = index), by = c("ssp_hi", "region", "year", "variable")) |>
  dplyr::mutate(idx = ssp_share_lo * idx_lo + (1 - ssp_share_lo) * idx_hi) |>
  dplyr::select(run_id, region, year, variable, idx) |>
  tidyr::pivot_wider(names_from = variable, values_from = idx) |>
  dplyr::left_join(base_2024, by = "region") |>
  dplyr::mutate(pop = pop_2024 * Population, gdp = gdp_2024 * Population * `GDP|PPP [per capita]`) |>
  dplyr::group_by(run_id, year) |>
  dplyr::summarise(world_pop = sum(pop, na.rm = TRUE), world_gdp = sum(gdp, na.rm = TRUE), .groups = "drop")

# Per run x year x material: world totals, then per-capita consumption and the grouping metric
mat_by_run <- results_fig |>
  dplyr::mutate(
    material = dplyr::case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% METAL_GROUPS_ALL ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    ),
    energy_MJ = primary_consumption_Mt * 1e9 * dplyr::coalesce(unname(ENERGY_DENSITY_MJ_PER_KG[material_key]), 0)
  ) |>
  dplyr::group_by(run_id, year, material) |>
  dplyr::summarise(
    primary_Mt = sum(primary_consumption_Mt, na.rm = TRUE),
    stock_Mt = sum(in_use_stock_Mt, na.rm = TRUE), # metals: metal mass
    energy_MJ = sum(energy_MJ, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::left_join(world_by_run, by = c("run_id", "year")) |>
  dplyr::mutate(
    percap_t = primary_Mt * 1e6 / world_pop,
    metric = dplyr::case_when(
      material == "Biomass" ~ percap_t, # t/cap
      material == "Fossil fuels" ~ energy_MJ / world_gdp, # MJ/$
      TRUE ~ stock_Mt * 1e9 / world_gdp # kg stock/$
    )
  )

# Recovery rates per run (world rate achieved at FORECAST_END, see STEP 4): metals = mean of Fe and
# pooled non-Fe recycling (ore-weighted, see STEP 4), minerals = downcycling
rate_by_run <- real_matrix |>
  dplyr::transmute(
    run_id,
    `Metal ores` = (recycling_rate_fe + recycling_rate_nonfe) / 2,
    `Non-metallic minerals` = downcycling
  ) |>
  tidyr::pivot_longer(-run_id, names_to = "material", values_to = "rate")

# Group thresholds from the run distribution (2 significant digits, so the
# panel labels state the exact rule); rate is NA for biomass and fossil fuels
density_groups <- mat_by_run |>
  dplyr::filter(year == FORECAST_END) |>
  dplyr::left_join(rate_by_run, by = c("run_id", "material")) |>
  dplyr::group_by(material) |>
  dplyr::summarise(
    lo = signif(stats::quantile(metric, DENSITY_Q_LO, names = FALSE), 2),
    hi = signif(stats::quantile(metric, DENSITY_Q_HI, names = FALSE), 2),
    rate_mid = signif(stats::median(rate), 2),
    .groups = "drop"
  ) |>
  dplyr::mutate(low_rate_min = rate_mid, high_rate_max = rate_mid) |>
  dplyr::select(-rate_mid) |>
  dplyr::inner_join(DENSITY_GROUPS, by = "material")

density_df <- mat_by_run |>
  dplyr::filter(year == FORECAST_END) |>
  dplyr::left_join(density_groups, by = "material") |>
  dplyr::left_join(rate_by_run, by = c("run_id", "material")) |>
  dplyr::mutate(
    grp = dplyr::case_when(
      metric < lo & (is.na(low_rate_min) | rate > low_rate_min) ~ "Low",
      metric > hi & (is.na(high_rate_max) | rate < high_rate_max) ~ "High",
      TRUE ~ NA_character_
    ),
    mg = primary_Mt * 1e9 / world_gdp, # material consumption per GDP, kg/$ (Alt1 v2 panel c)
    total_Gt = primary_Mt / 1e3 # world primary consumption, Gt (Alt1 v2 panel c)
  ) |>
  # sampled target ore grades (real units), for the Alt1 v2 panel c metal groups
  dplyr::left_join(real_matrix |> dplyr::select(run_id, grade_ore_fe, grade_ore_nonfe), by = "run_id") |>
  # 2024 levels (Alt1: per-capita growth 2024-FORECAST_END, material shares)
  dplyr::left_join(
    mat_by_run |>
      dplyr::filter(year == GROWTH_WINDOW_START) |>
      dplyr::transmute(run_id, material, percap_t_2024 = percap_t, total_Gt_2024 = primary_Mt / 1e3),
    by = c("run_id", "material")
  ) |>
  dplyr::select(run_id, material, percap_t, total_Gt, metric, grp, mg, rate, grade_ore_fe, grade_ore_nonfe, percap_t_2024, total_Gt_2024)

# Reference lines: 2024 level (the same in every run; per capita v0, total v0_Gt) held
# flat (0%/yr) or grown at 2.5%/yr to FORECAST_END
density_lines <- mat_by_run |>
  dplyr::filter(year == GROWTH_WINDOW_START) |>
  dplyr::group_by(material) |>
  dplyr::summarise(v0 = median(percap_t, na.rm = TRUE), v0_Gt = median(primary_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  dplyr::mutate(v25 = v0 * 1.025^(FORECAST_END - GROWTH_WINDOW_START)) |>
  dplyr::left_join(density_groups, by = "material")

# Extra row: TOTAL primary consumption per capita (all 4 materials), one group per dominant SSP
total_by_run <- mat_by_run |>
  dplyr::group_by(run_id, year) |>
  dplyr::summarise(percap_t = sum(percap_t), .groups = "drop")

density_df <- dplyr::bind_rows(
  density_df,
  total_by_run |>
    dplyr::filter(year == FORECAST_END) |>
    dplyr::left_join(run_dom, by = "run_id") |>
    dplyr::transmute(run_id, material = "All materials", percap_t, metric = NA_real_, grp = ssp)
)
density_lines <- dplyr::bind_rows(
  density_lines,
  total_by_run |>
    dplyr::filter(year == GROWTH_WINDOW_START) |>
    dplyr::summarise(v0 = median(percap_t, na.rm = TRUE)) |>
    dplyr::mutate(material = "All materials", v25 = v0 * 1.025^(FORECAST_END - GROWTH_WINDOW_START))
)

cat("  2060 metric range and group sizes:\n")
print(
  density_df |>
    dplyr::group_by(material) |>
    dplyr::summarise(
      metric_p05 = quantile(metric, 0.05, na.rm = TRUE), metric_p50 = median(metric, na.rm = TRUE), metric_p95 = quantile(metric, 0.95, na.rm = TRUE),
      n_low = sum(grp == "Low", na.rm = TRUE), n_high = sum(grp == "High", na.rm = TRUE), n_total = dplyr::n(),
      .groups = "drop"
    )
)
cat("\n")


# STEP 8: Save outputs --------------------------------------------------------------

cat("STEP 8: Save outputs\n")

write_csv(
  plot_df_a |> dplyr::select(growth_bin, display_label, stack_order, pct, fill_hex),
  "Parameters/Intermediate/Figure5_GrowthImportance.csv"
)
write_csv(growth_df, "Parameters/Intermediate/Figure5_Scatter.csv")
write_csv(density_df, "Parameters/Intermediate/Figure5_Densities.csv")
write_csv(density_lines, "Parameters/Intermediate/Figure5_DensityLines.csv")

cat("  Saved: Figure5_GrowthImportance.csv, Figure5_Scatter.csv, Figure5_Densities.csv, Figure5_DensityLines.csv\n\n")

cat("=== Figure 3 - Sensitivity - Prepare Data done ===\n")

# EoF
