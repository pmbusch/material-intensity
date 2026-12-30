## Manuscript_Numbers.R  -> Results/MC/manuscript_numbers.csv
## Numbers to quote in the text, one row each. For numbers that vary across
## simulations: value = median, lo / hi = 2.5th / 97.5th percentile ("95% range
## across simulations"). Numbers that are one value (historical data, shares of
## runs, fitted coefficients, Figure 4 thresholds) have lo = hi = NA.
## Start levels, changes and growth rates are for 2024 (base year, the same in
## every run) to FORECAST_END. Cumulative totals are 2025 to FORECAST_END.
## `figure` = the figure or table of Figures/ that shows the number.
## Run after the figure scripts (it reads their prepared data).
##
## Reads:  Results/MC/mc_decoupling.parquet, Results/MC/mc_results.parquet,
##         Results/MC/mc_state_2024.csv,
##         Parameters/UNEP-Materials/materials_region_DMC.csv, Inputs/Dict_Materials.xlsx,
##         Figures/RawData/fig4_thresholds.csv,
##         Parameters/Intermediate/Figure4_RunCO2.csv, Figure4_CO2Emulator.csv,
##         Parameters/Intermediate/Figure5_Alt1_Decomposition.csv
## Writes: Results/MC/manuscript_numbers.csv
##         (id, section, figure, quantity, value, lo, hi, unit, definition, source)

source("Scripts/00-Libraries.R", encoding = "UTF-8")

YEAR_START <- 2024L # base year
YEAR_END <- FORECAST_END
WINDOW <- paste0(YEAR_START, "-", YEAR_END)


# Fig1: UNEP 2024 consumption by material group (one value) ---------------------

fixed_fig1 <- readr::read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024) |>
  dplyr::left_join(
    readxl::read_excel("Inputs/Dict_Materials.xlsx", sheet = "Categories") |> dplyr::select(material_category = Material_22, Material_group),
    by = "material_category"
  ) |>
  dplyr::filter(!is.na(Material_group)) |>
  dplyr::group_by(group = Material_group) |>
  dplyr::summarise(value = sum(DMC_Mt, na.rm = TRUE) / 1e3, .groups = "drop")
fixed_fig1 <- dplyr::bind_rows(fixed_fig1, tibble::tibble(group = "Total", value = sum(fixed_fig1$value))) |>
  dplyr::transmute(
    id = paste0("fig1_dmc_2024_", group), section = "Historical", figure = "Fig1",
    quantity = paste0("World material consumption 2024, ", group), value, unit = "Gt per year",
    definition = "UNEP domestic material consumption, sum of regions", source = "Parameters/UNEP-Materials/materials_region_DMC.csv"
  )


# Fig2 and Fig4: world consumption and growth per run ---------------------------
# mc_decoupling (05-Decoupling.R), window 2024-2060: world primary consumption at
# both ends, per person, and the growth rates of consumption and GDP

decoupling <- arrow::read_parquet("Results/MC/mc_decoupling.parquet") |>
  dplyr::filter(variant_id == paste0("window_", YEAR_START, "_", YEAR_END)) |>
  dplyr::mutate(group = as.character(material_group), section = "Projection", figure = "Fig2", source = "Results/MC/mc_decoupling.parquet")

runs_fig2 <- dplyr::bind_rows(
  decoupling |> dplyr::mutate(
    id = paste0("fig2_consumption_", YEAR_START, "_", group), quantity = paste0("World primary consumption ", YEAR_START, ", ", group),
    x = mf_start_total_Mt / 1e3, unit = "Gt per year", definition = "Primary consumption (metals in ore equivalent), sum of regions"
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_consumption_", YEAR_END, "_", group), quantity = paste0("World primary consumption ", YEAR_END, ", ", group),
    x = mf_end_total_Mt / 1e3, unit = "Gt per year", definition = "Primary consumption (metals in ore equivalent), sum of regions"
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_consumption_change_", group), quantity = paste0("Change in world primary consumption ", WINDOW, ", ", group),
    x = 100 * (mf_end_total_Mt / mf_start_total_Mt - 1), unit = "%", definition = paste0(YEAR_END, " over ", YEAR_START, " minus 1, per run")
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_consumption_growth_", group), quantity = paste0("Annual growth of world primary consumption ", WINDOW, ", ", group),
    x = 100 * mf_total_cagr, unit = "% per year", definition = "Compound annual growth rate, per run"
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_percapita_", YEAR_START, "_", group), quantity = paste0("World primary consumption per person ", YEAR_START, ", ", group),
    x = mf_start_t, unit = "t per person", definition = "World primary consumption over world population of the run"
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_percapita_", YEAR_END, "_", group), quantity = paste0("World primary consumption per person ", YEAR_END, ", ", group),
    x = mf_end_t, unit = "t per person", definition = "World primary consumption over world population of the run"
  ),
  decoupling |> dplyr::mutate(
    id = paste0("fig2_percapita_growth_", group), quantity = paste0("Annual growth of world primary consumption per person ", WINDOW, ", ", group),
    x = 100 * mf_percap_cagr, unit = "% per year", definition = "Compound annual growth rate, per run"
  ),
  decoupling |> dplyr::filter(group == "Total") |> dplyr::mutate(
    id = "fig2_gdp_growth", quantity = paste0("Annual growth of world GDP ", WINDOW),
    x = 100 * gdp_total_cagr, unit = "% per year", definition = "Compound annual growth rate of world GDP (PPP), per run"
  ),
  decoupling |> dplyr::filter(group == "Total") |> dplyr::mutate(
    id = "fig2_gdp_percapita_growth", quantity = paste0("Annual growth of world GDP per person ", WINDOW),
    x = 100 * gdp_percap_cagr, unit = "% per year", definition = "Compound annual growth rate of world GDP (PPP) per person, per run"
  )
)

# Shares of runs (one value each): falling consumption and decoupling class
fixed_fig3 <- dplyr::bind_rows(
  decoupling |>
    dplyr::group_by(group) |>
    dplyr::summarise(value = 100 * mean(mf_total_cagr < 0, na.rm = TRUE), .groups = "drop") |>
    dplyr::transmute(
      id = paste0("fig3_share_runs_falling_", group), quantity = paste0("Runs with lower world primary consumption in ", YEAR_END, " than in ", YEAR_START, ", ", group),
      value, definition = "Share of simulations with negative annual growth of total consumption"
    ),
  decoupling |>
    dplyr::filter(!is.na(decoupling_class)) |>
    dplyr::count(group, decoupling_class) |>
    dplyr::group_by(group) |>
    dplyr::mutate(value = 100 * n / sum(n)) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      id = paste0("fig3_share_runs_", decoupling_class, "_", group), quantity = paste0("Runs classified as ", decoupling_class, " ", WINDOW, ", ", group),
      value, definition = "Share of simulations by decoupling class (consumption per person against GDP per person, 05-Decoupling.R)"
    )
) |>
  dplyr::mutate(section = "Decoupling", figure = "Fig4", unit = "% of simulations", source = "Results/MC/mc_decoupling.parquet")

# Zero-growth thresholds and fitted growth at the star (Figure 4 script)
fixed_fig3_thresholds <- readr::read_csv("Figures/RawData/fig4_thresholds.csv", show_col_types = FALSE) |>
  dplyr::mutate(is_star = point == "star") |>
  dplyr::transmute(
    id = paste0("fig3", panel, "_", dplyr::if_else(is_star, "growth_at_star", point)), section = "Decoupling", figure = paste0("Fig4", panel),
    quantity = dplyr::if_else(
      is_star,
      paste0("Fitted annual growth of primary consumption ", WINDOW, " at the historical point, ", material),
      paste0(material, ": ", point)
    ),
    value = dplyr::if_else(is_star, 100 * growth, y_value),
    unit = dplyr::if_else(is_star, "% per year", y_unit),
    definition = dplyr::if_else(
      is_star,
      paste0("Fitted surface of the panel at GDP growth ", signif(100 * gdp_growth, 3), "% per year and ", signif(y_value, 4), " ", y_unit),
      paste0("Value on the y axis where the fitted surface crosses 0% growth, at GDP growth ", signif(100 * gdp_growth, 3), "% per year (NA: outside the plotted range)")
    ),
    source = "Figures/RawData/fig4_thresholds.csv"
  )


# Fig5: cumulative fossil CO2 and warming ----------------------------------------

run_co2 <- readr::read_csv("Parameters/Intermediate/Figure4_RunCO2.csv", show_col_types = FALSE)
co2_fit <- readr::read_csv("Parameters/Intermediate/Figure4_CO2Emulator.csv", show_col_types = FALSE) |> dplyr::filter(stat == "t_med")

runs_fig4 <- dplyr::bind_rows(
  run_co2 |> dplyr::mutate(
    id = "fig4_cumulative_fossil_co2", quantity = paste0("Cumulative fossil CO2 emissions 2025-", YEAR_END),
    x = cum_co2_Gt, unit = "Gt CO2", definition = "Sum of annual fossil CO2 of the run, 2025 to 2060"
  ),
  run_co2 |> dplyr::mutate(
    id = "fig4_warming_2060", quantity = "Warming in 2060 (median of the climate ensemble)",
    x = t_med, unit = "C", definition = "Straight-line fit of 2060 warming on cumulative fossil CO2 across the scenarios, applied to the run"
  )
) |>
  dplyr::mutate(section = "Climate", figure = "Fig5", source = "Parameters/Intermediate/Figure4_RunCO2.csv")

fixed_fig4 <- tibble::tibble(
  id = c("fig4_fit_intercept", "fig4_fit_slope", "fig4_fit_r2", "fig4_fit_residual_sd", "fig4_fit_scenarios", "fig4_share_runs_above_scenarios"),
  section = "Climate", figure = "Fig5",
  quantity = c(
    "Fit of 2060 warming on cumulative fossil CO2: intercept", "Fit of 2060 warming on cumulative fossil CO2: slope",
    "Fit of 2060 warming on cumulative fossil CO2: R2", "Fit of 2060 warming on cumulative fossil CO2: residual standard deviation",
    "Scenarios in the fit", "Runs with more cumulative fossil CO2 than any scenario"
  ),
  value = c(co2_fit$a, 1000 * co2_fit$b, co2_fit$r2, co2_fit$resid_sd, co2_fit$n, 100 * mean(run_co2$cum_co2_Gt > co2_fit$co2_max)),
  unit = c("C", "C per 1,000 Gt CO2", "-", "C", "scenarios", "% of simulations"),
  definition = "Figure 5 - Climate - PrepareData.R",
  source = c(rep("Parameters/Intermediate/Figure4_CO2Emulator.csv", 5), "Parameters/Intermediate/Figure4_RunCO2.csv")
)


# Fig3: contribution of each driver to growth -------------------------------------

runs_fig5 <- readr::read_csv("Parameters/Intermediate/Figure5_Alt1_Decomposition.csv", show_col_types = FALSE) |>
  dplyr::transmute(
    run_id, id = paste0("fig5_driver_", term), section = "Drivers", figure = "Fig3",
    quantity = paste0("Contribution to annual growth of world primary consumption ", WINDOW, ": ", term),
    x = pct_yr, unit = "percentage points per year", definition = "Term of the growth decomposition (Figure 3 - Alt1 - PrepareData.R), per run",
    source = "Parameters/Intermediate/Figure5_Alt1_Decomposition.csv"
  )


# Table1 and ExtFig04: in-use stock and regional consumption per run ---------------

results <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year %in% c(YEAR_START, YEAR_END)) |>
  dplyr::select(run_id, region, material_group, year, in_use_stock_Mt, primary_consumption_Mt) |>
  dplyr::collect()
# 2024 (base year), the same in every run
results <- dplyr::bind_rows(
  tidyr::crossing(
    run_id = unique(results$run_id),
    readr::read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |>
      dplyr::select(region, material_group, year, in_use_stock_Mt, primary_consumption_Mt)
  ),
  results
)

stock_run <- results |>
  dplyr::filter(material_group %in% STOCK_GROUPS) |>
  dplyr::mutate(group = dplyr::if_else(material_group == "nonmetallic_minerals", "Non-metallic minerals", "Metals")) |>
  dplyr::group_by(run_id, group, year) |>
  dplyr::summarise(stock_Gt = sum(in_use_stock_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  tidyr::pivot_wider(names_from = year, values_from = stock_Gt, names_prefix = "y") |>
  dplyr::rename(y_start = paste0("y", YEAR_START), y_end = paste0("y", YEAR_END))

runs_table1 <- dplyr::bind_rows(
  stock_run |> dplyr::mutate(id = paste0("table1_stock_", YEAR_START, "_", group), quantity = paste0("World in-use stock ", YEAR_START, ", ", group), x = y_start, unit = "Gt"),
  stock_run |> dplyr::mutate(id = paste0("table1_stock_", YEAR_END, "_", group), quantity = paste0("World in-use stock ", YEAR_END, ", ", group), x = y_end, unit = "Gt"),
  stock_run |> dplyr::mutate(id = paste0("table1_stock_change_", group), quantity = paste0("Change in world in-use stock ", WINDOW, ", ", group), x = 100 * (y_end / y_start - 1), unit = "%")
) |>
  dplyr::mutate(section = "Projection", figure = "Table1", definition = "In-use stock, sum of regions and end uses (as Table 1)", source = "Results/MC/mc_results.parquet")

region_run <- results |>
  dplyr::group_by(run_id, region, year) |>
  dplyr::summarise(primary_Gt = sum(primary_consumption_Mt, na.rm = TRUE) / 1e3, .groups = "drop") |>
  tidyr::pivot_wider(names_from = year, values_from = primary_Gt, names_prefix = "y") |>
  dplyr::rename(y_start = paste0("y", YEAR_START), y_end = paste0("y", YEAR_END))

runs_extfig07 <- dplyr::bind_rows(
  region_run |> dplyr::mutate(id = paste0("extfig07_consumption_", YEAR_START, "_", region), quantity = paste0("Primary consumption ", YEAR_START, ", ", region), x = y_start, unit = "Gt per year"),
  region_run |> dplyr::mutate(id = paste0("extfig07_consumption_", YEAR_END, "_", region), quantity = paste0("Primary consumption ", YEAR_END, ", ", region), x = y_end, unit = "Gt per year"),
  region_run |> dplyr::mutate(id = paste0("extfig07_consumption_change_", region), quantity = paste0("Change in primary consumption ", WINDOW, ", ", region), x = 100 * (y_end / y_start - 1), unit = "%")
) |>
  dplyr::mutate(section = "Regions", figure = "ExtFig04", definition = "Primary consumption of all materials (metals in ore equivalent) in the region", source = "Results/MC/mc_results.parquet")


# Assemble: median and 95% range across simulations --------------------------------

runs_long <- dplyr::bind_rows(runs_fig2, runs_fig4, runs_fig5, runs_table1, runs_extfig07)

manuscript_numbers <- dplyr::bind_rows(
  fixed_fig1,
  runs_long |>
    dplyr::group_by(id, section, figure, quantity, unit, definition, source) |>
    dplyr::summarise(
      value = median(x, na.rm = TRUE),
      lo = quantile(x, 0.025, na.rm = TRUE, names = FALSE),
      hi = quantile(x, 0.975, na.rm = TRUE, names = FALSE),
      .groups = "drop"
    ) |>
    dplyr::arrange(match(id, unique(runs_long$id))),
  fixed_fig3, fixed_fig3_thresholds, fixed_fig4
) |>
  dplyr::mutate(id = tolower(gsub("[^A-Za-z0-9]+", "_", id))) |>
  dplyr::arrange(match(figure, c("Fig1", "Fig2", "Fig3", "Fig4", "Fig4a", "Fig4b", "Fig4c", "Fig4d", "Fig5", "Table1", "ExtFig04"))) |>
  dplyr::select(id, section, figure, quantity, value, lo, hi, unit, definition, source)
stopifnot(!anyDuplicated(manuscript_numbers$id))

readr::write_csv(manuscript_numbers, "Results/MC/manuscript_numbers.csv", na = "")
cat("Saved: Results/MC/manuscript_numbers.csv (", nrow(manuscript_numbers), "numbers )\n")
print(as.data.frame(dplyr::count(manuscript_numbers, figure)))

# EoF
