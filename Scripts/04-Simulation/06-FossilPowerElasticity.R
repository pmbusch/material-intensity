# 06-FossilPowerElasticity.R --------
# Kg of power-sector and EV battery primary material gained per kg of fossil fuel
# reduced, estimated across the Monte Carlo runs, world level, cumulative 2025-2060.
#
# Regression per scope and material (metal ores, non-metallic minerals, total):
#   cum power primary (Mt) ~ cum fossil fuels (Mt) + SSP pair + SSP pair x ssp_share_lo
#   kg per kg reduced = -slope on cum fossil fuels
# SSP control: each run mixes two neighbouring SSPs (ssp_lo, ssp_hi) with weight
# ssp_share_lo on ssp_lo; that position fixes population and GDP of every region.
# Each SSP pair has its own intercept and its own slope on ssp_share_lo, so the
# slope on fossil fuels compares runs at the same SSP position.
# Energy version: same with cum fossil energy (EJ) of coal, gas and oil
# (Other fossil fuels has no energy density and is left out) -> kg per GJ.
# Scopes: power sector, EV batteries (rebuilt from the Vehicles end use), and both.
# Power primary = primary_consumption_Mt of the 4 power end uses (metals in
# ore equivalent).
#
# Note: power capacity follows the ScenarioMIP scenarios bracketing each run's
# fossil index, so the coefficient describes the scenario set, not a model
# mechanism.
#
# Run after 03-RunSimulations.R.
# Reads: Results/MC/mc_results.parquet, mc_power_materials.csv, mc_power_capacity.csv, mc_ssp_assignment.csv;
#        Parameters/Simulation/power_material_intensity.csv
# Writes: Results/MC/fossil_power_elasticity.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

YEARS_CUM <- 2025:FORECAST_END


# Load data -------------------

fossil <- arrow::open_dataset("Results/MC/mc_results.parquet", format = "parquet") |>
  dplyr::filter(material_group == "fossil_fuels", year %in% YEARS_CUM) |>
  dplyr::select(run_id, material_key, primary_consumption_Mt) |>
  dplyr::collect()

power <- readr::read_csv("Results/MC/mc_power_materials.csv", show_col_types = FALSE) |>
  dplyr::filter(year %in% YEARS_CUM)

run_ssp <- readr::read_csv("Results/MC/mc_ssp_assignment.csv", show_col_types = FALSE) |>
  dplyr::select(run_id, ssp_lo, ssp_hi, ssp_share_lo)


# Cumulative fossil fuels (mass and energy) and power primary per run -------------------

# Mt x MJ/kg = PJ; / 1e3 = EJ
cum_fossil <- fossil |>
  dplyr::mutate(
    fuel = dplyr::recode(material_key, "Coal" = "coal", "Natural Gas" = "gas", "Petroleum" = "oil", .default = NA_character_),
    energy_EJ = primary_consumption_Mt * ENERGY_DENSITY_MJ_PER_KG[fuel] / 1e3
  ) |>
  dplyr::group_by(run_id) |>
  dplyr::summarise(cum_fossil_Mt = sum(primary_consumption_Mt), cum_fossil_EJ = sum(energy_EJ, na.rm = TRUE), .groups = "drop")

cum_power <- power |>
  dplyr::mutate(material = dplyr::if_else(material_group == "nonmetallic_minerals", "Non-metallic minerals", "Metal ores")) |>
  dplyr::group_by(run_id, material) |>
  dplyr::summarise(cum_power_Mt = sum(primary_consumption_Mt), .groups = "drop") |>
  dplyr::mutate(scope = "Power sector")

# EV batteries: reported inside the "Vehicles" end use, so rebuilt here.
# EV battery inflow (GWh x t/GWh) x the primary (ore-equivalent) consumption per
# unit of inflow of the Vehicles row of the same run x region x material x year
# (secondary supply is split by demand share, so this ratio is the same for all vehicles inflow)
ev_inflow <- readr::read_csv("Results/MC/mc_power_capacity.csv", show_col_types = FALSE) |>
  dplyr::filter(tech %in% VEHICLE_TECHS$unit_key, year %in% YEARS_CUM) |>
  dplyr::select(run_id, region, unit_key = tech, year, inflow_units) |>
  dplyr::inner_join(
    readr::read_csv("Parameters/Simulation/power_material_intensity.csv", show_col_types = FALSE) |> dplyr::select(unit_key, material_group, t_per_unit),
    by = "unit_key",
    relationship = "many-to-many"
  ) |>
  dplyr::group_by(run_id, region, material_group, year) |>
  # GWh x t/GWh / 1e6 = Mt
  dplyr::summarise(ev_inflow_Mt = sum(pmax(0, inflow_units) * t_per_unit) / 1e6, .groups = "drop")
vehicles <- arrow::open_dataset("Results/MC/mc_results.parquet", format = "parquet") |>
  dplyr::filter(material_key == "Vehicles", year %in% YEARS_CUM) |>
  dplyr::select(run_id, region, material_group, year, primary_consumption_Mt, total_inflow_Mt) |>
  dplyr::collect()
cum_ev <- ev_inflow |>
  dplyr::inner_join(vehicles, by = c("run_id", "region", "material_group", "year")) |>
  dplyr::mutate(
    ev_primary_Mt = dplyr::if_else(total_inflow_Mt > 0, ev_inflow_Mt * primary_consumption_Mt / total_inflow_Mt, 0),
    material = dplyr::if_else(material_group == "nonmetallic_minerals", "Non-metallic minerals", "Metal ores")
  ) |>
  dplyr::group_by(run_id, material) |>
  dplyr::summarise(cum_power_Mt = sum(ev_primary_Mt), .groups = "drop") |>
  dplyr::mutate(scope = "EV batteries")

cum_power <- dplyr::bind_rows(cum_power, cum_ev)
cum_power <- dplyr::bind_rows(
  cum_power,
  cum_power |> dplyr::group_by(run_id, material) |> dplyr::summarise(cum_power_Mt = sum(cum_power_Mt), .groups = "drop") |> dplyr::mutate(scope = "Power sector + EV batteries")
)
cum_power <- dplyr::bind_rows(
  cum_power,
  cum_power |> dplyr::group_by(run_id, scope) |> dplyr::summarise(cum_power_Mt = sum(cum_power_Mt), .groups = "drop") |> dplyr::mutate(material = "Total")
)

reg_data <- cum_power |>
  dplyr::inner_join(cum_fossil, by = "run_id") |>
  dplyr::inner_join(run_ssp, by = "run_id") |>
  dplyr::mutate(ssp_pair = paste(ssp_lo, ssp_hi, sep = "-"))
cat("Runs:", dplyr::n_distinct(reg_data$run_id), "\n")


# Regressions -------------------

# Mt per Mt = kg/kg; Mt per EJ = kg/GJ. Sign flipped: positive = power material gained per unit fossil reduced
# SSP control: intercept and slope on ssp_share_lo per SSP pair; one slope on fossil shared by all runs
coef_mass <- reg_data |>
  dplyr::group_by(scope, material) |>
  dplyr::reframe(
    broom::tidy(lm(cum_power_Mt ~ cum_fossil_Mt + ssp_pair + ssp_pair:ssp_share_lo), conf.int = TRUE),
    r2 = summary(lm(cum_power_Mt ~ cum_fossil_Mt + ssp_pair + ssp_pair:ssp_share_lo))$r.squared
  ) |>
  dplyr::filter(term == "cum_fossil_Mt") |>
  dplyr::mutate(fossil_unit = "kg power per kg fossil reduced")

coef_energy <- reg_data |>
  dplyr::group_by(scope, material) |>
  dplyr::reframe(
    broom::tidy(lm(cum_power_Mt ~ cum_fossil_EJ + ssp_pair + ssp_pair:ssp_share_lo), conf.int = TRUE),
    r2 = summary(lm(cum_power_Mt ~ cum_fossil_EJ + ssp_pair + ssp_pair:ssp_share_lo))$r.squared
  ) |>
  dplyr::filter(term == "cum_fossil_EJ") |>
  dplyr::mutate(fossil_unit = "kg power per GJ fossil reduced")

elasticity <- dplyr::bind_rows(coef_mass, coef_energy) |>
  dplyr::transmute(
    scope, material, fossil_unit,
    value = -estimate, ci_low = -conf.high, ci_high = -conf.low,
    p_value = p.value, r2,
    n_runs = dplyr::n_distinct(reg_data$run_id)
  ) |>
  # Mean cumulative values, for reference
  dplyr::left_join(reg_data |> dplyr::group_by(scope, material) |> dplyr::summarise(mean_cum_power_Mt = mean(cum_power_Mt), .groups = "drop"), by = c("scope", "material")) |>
  dplyr::mutate(mean_cum_fossil_Mt = mean(cum_fossil$cum_fossil_Mt), mean_cum_fossil_EJ = mean(cum_fossil$cum_fossil_EJ))

print(as.data.frame(elasticity |> dplyr::mutate(dplyr::across(where(is.numeric), ~ signif(.x, 3)))))

readr::write_csv(elasticity, "Results/MC/fossil_power_elasticity.csv")

# EoF
