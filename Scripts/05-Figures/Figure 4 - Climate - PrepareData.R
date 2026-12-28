## Figure 4 - Climate - PrepareData.R  (run before Figure 4 - Climate.R)
## Gives every MC run a 2060 warming from its cumulative fossil CO2.
##
## 1. ScenarioMIP scenarios: cumulative fossil CO2 FIG_START-FIG_END = coal, oil and
##    gas primary energy (EJ, World) x emission factor, as the sum of the annual
##    values of FIG_START to FIG_END (linear between the reported years) -- the
##    same method as for the MC runs in 3.
## 2. Straight-line fit across scenarios: 2060 warming = a + b x cumulative CO2
##    (median, 33rd and 67th percentile GSAT).
## 3. MC runs: per fuel, ScenarioMIP median FIG_START primary energy x the run's
##    consumption index (FIG_START = 1) summed over FIG_START-FIG_END x emission
##    factor; "Other fossil fuels" is left out on both sides. Warming from the fit.
##
## Reads:  Parameters/IIASA-Trajectories/metrics_levels_raw.csv, the ScenarioMIP
##         climate file, Results/MC/mc_results.parquet
## Writes: Parameters/Intermediate/Figure4_CO2Emulator.csv (fit per statistic)
##         Parameters/Intermediate/Figure4_RunCO2.csv (run_id, cum_co2_Gt, t_med)
##         Figures/Supporting-Figures/S19_Climate_CO2Emulator.png (median only; + SVG, RawData)

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("small")

cat("=== Figure 4 - Prepare Data ===\n\n")

# Parameters ------------------------------------------------------------

FIG_START <- 2025L
FIG_END <- FORECAST_END # 2060

CLIMATE_FILE <- "Inputs/IIASA_SSP/2026-MIP-CMIP7/climate_iamc_data-0e7dfab0-46ee-486b-b50d-4faf3de27da4.csv"
TEMP_VARS <- c(
  "Climate Assessment|Surface Temperature (GSAT)|33rd Percentile [MAGICC v7.6.0a3]" = "t_p33",
  "Climate Assessment|Surface Temperature (GSAT)|Median [MAGICC v7.6.0a3]" = "t_med",
  "Climate Assessment|Surface Temperature (GSAT)|67th Percentile [MAGICC v7.6.0a3]" = "t_p67"
)
STAT_LABELS <- c(t_p33 = "33rd percentile", t_med = "Median", t_p67 = "67th percentile")

# ScenarioMIP primary energy metric, MC material and emission factor (Mt CO2 per EJ)
FUELS <- tibble::tribble(
  ~metric         , ~material_key , ~ef  ,
  "pe_coal_total" , "Coal"        , 94.6 ,
  "pe_oil_total"  , "Petroleum"   , 73.3 ,
  "pe_gas_total"  , "Natural Gas" , 56.1
)

# ScenarioMIP scenarios: cumulative fossil CO2 and 2060 warming -----------------

scen_pe <- readr::read_csv("Parameters/IIASA-Trajectories/metrics_levels_raw.csv", show_col_types = FALSE) |>
  dplyr::filter(region == "World", metric %in% FUELS$metric, year >= FIG_START, year <= FIG_END) |>
  dplyr::inner_join(FUELS, by = "metric")

# Sum of the annual values FIG_START-FIG_END (both ends included, as for the MC
# runs), linear between the reported years = trapezoid + half of the first and
# of the last year; only scenarios with the three fuels on the full grid
scen_co2 <- scen_pe |>
  dplyr::arrange(year) |>
  dplyr::group_by(model, family, ssp, metric) |>
  dplyr::summarise(
    co2_Gt = ef[1] * (sum((value + dplyr::lag(value)) / 2 * (year - dplyr::lag(year)), na.rm = TRUE) + (dplyr::first(value) + dplyr::last(value)) / 2) / 1e3,
    full = min(year) == FIG_START & max(year) == FIG_END,
    .groups = "drop"
  ) |>
  dplyr::group_by(model, family, ssp) |>
  dplyr::filter(dplyr::n() == nrow(FUELS), all(full)) |>
  dplyr::summarise(cum_co2_Gt = sum(co2_Gt), .groups = "drop")

scen <- readr::read_csv(CLIMATE_FILE, col_types = readr::cols(.default = "c")) |>
  dplyr::distinct() |>
  dplyr::filter(variable %in% names(TEMP_VARS)) |>
  dplyr::mutate(
    scenario_clean = stringr::str_squish(stringr::str_remove(scenario, stringr::fixed("(Marker)"))),
    ssp = stringr::str_extract(scenario_clean, "SSP[1-5]"),
    family = stringr::str_squish(stringr::str_remove(scenario_clean, "-\\s*SSP[1-5]$")),
    stat = unname(TEMP_VARS[variable]),
    t = as.numeric(.data[[as.character(FIG_END)]])
  ) |>
  dplyr::filter(!is.na(t)) |>
  dplyr::select(model, family, ssp, stat, t) |>
  dplyr::inner_join(scen_co2, by = c("model", "family", "ssp"))

# Fit: warming = a + b x cumulative CO2 -----------------------------------------
# One fit per statistic; lomo_rmse = error when each model's scenarios are
# predicted from a fit to the other models

emulator <- list()
for (s in names(STAT_LABELS)) {
  d <- scen |> dplyr::filter(stat == s)
  fit <- lm(t ~ cum_co2_Gt, data = d)
  err <- c()
  for (m in unique(d$model)) {
    err <- c(err, d$t[d$model == m] - predict(lm(t ~ cum_co2_Gt, data = d[d$model != m, ]), d[d$model == m, ]))
  }
  emulator[[s]] <- tibble::tibble(
    stat = s, a = coef(fit)[[1]], b = coef(fit)[[2]], r2 = summary(fit)$r.squared, resid_sd = sigma(fit),
    lomo_rmse = sqrt(mean(err^2)), co2_min = min(d$cum_co2_Gt), co2_max = max(d$cum_co2_Gt), n = nrow(d)
  )
}
emulator <- dplyr::bind_rows(emulator)
cat("  Fit across", emulator$n[1], "scenarios (a in C, b in C per Gt CO2):\n")
print(as.data.frame(emulator))

# MC runs: cumulative fossil CO2 and warming -------------------------------------

pe_start <- scen_pe |>
  dplyr::filter(year == FIG_START) |>
  dplyr::group_by(material_key, ef) |>
  dplyr::summarise(pe_EJ = median(value), .groups = "drop")

run_co2 <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(material_group == "fossil_fuels", material_key %in% FUELS$material_key, year >= FIG_START, year <= FIG_END) |>
  dplyr::group_by(run_id, material_key, year) |>
  dplyr::summarise(M_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  dplyr::collect() |>
  dplyr::group_by(run_id, material_key) |>
  dplyr::summarise(index_sum = sum(M_Mt / M_Mt[year == FIG_START]), .groups = "drop") |>
  dplyr::inner_join(pe_start, by = "material_key") |>
  dplyr::group_by(run_id) |>
  dplyr::summarise(cum_co2_Gt = sum(pe_EJ * index_sum * ef) / 1e3, .groups = "drop") |>
  dplyr::mutate(t_med = emulator$a[emulator$stat == "t_med"] + emulator$b[emulator$stat == "t_med"] * cum_co2_Gt)

cat(
  "\n  Runs:", nrow(run_co2), "| cumulative fossil CO2 (Gt), min / median / max:",
  paste(round(quantile(run_co2$cum_co2_Gt, c(0, 0.5, 1))), collapse = " / "),
  "| share of runs outside the scenarios' range:",
  round(mean(run_co2$cum_co2_Gt < emulator$co2_min[1] | run_co2$cum_co2_Gt > emulator$co2_max[1]), 3), "\n"
)

# Save ------------------------------------------------------------------

readr::write_csv(emulator, "Parameters/Intermediate/Figure4_CO2Emulator.csv")
readr::write_csv(run_co2, "Parameters/Intermediate/Figure4_RunCO2.csv")
cat("  Saved: Parameters/Intermediate/Figure4_CO2Emulator.csv, Figure4_RunCO2.csv\n")

# SI figure: scenarios' 2060 median warming vs cumulative fossil CO2, with the fit -----
# One panel, one column; model legend inside, in the empty lower-right corner

scen_plot <- scen |> dplyr::filter(stat == "t_med")
fit_plot <- emulator |>
  dplyr::filter(stat == "t_med") |>
  dplyr::mutate(
    label = paste0("T = ", sprintf("%.2f", a), " + ", sprintf("%.2f", b * 1e3), " per 1,000 Gt\nR² = ", sprintf("%.2f", r2), ", s.d. = ", sprintf("%.2f", resid_sd), " °C")
  )

ggplot(scen_plot, aes(x = cum_co2_Gt, y = t)) +
  geom_abline(data = fit_plot, aes(intercept = a, slope = b), colour = "grey30", linewidth = 0.4) +
  geom_point(aes(colour = model), size = 1.2) +
  geom_text(data = fit_plot, aes(x = -Inf, y = Inf, label = label), hjust = -0.05, vjust = 1.3, size = pb_annot_size("small", 7), lineheight = 0.95) +
  scale_colour_brewer(palette = "Dark2", name = NULL, labels = scales::label_wrap(24)) +
  scale_x_continuous(breaks = seq(500, 1500, 500), labels = scales::comma) +
  labs(
    x = paste0("Cumulative fossil CO₂ ", FIG_START, "–", FIG_END, " (Gt)"),
    y = paste0("Median warming in ", FIG_END, " (°C)")
  ) +
  theme_pb("small") +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.02), legend.justification = c(1, 0), legend.key.height = grid::unit(0.3, "cm"))
ggsave("Figures/Supporting-Figures/S19_Climate_CO2Emulator.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 8.7, height = 8.7, bg = "white")
ggsave("Figures/SVG/Supporting-Figures/S19_Climate_CO2Emulator.svg", ggplot2::last_plot(), units = "cm", width = 8.7, height = 8.7, bg = "transparent")
group_svg_layers("Figures/SVG/Supporting-Figures/S19_Climate_CO2Emulator.svg")
readr::write_csv(scen_plot, "Figures/Supporting-Figures/RawData/S19_scenarios.csv")
cat("  Saved: Figures/Supporting-Figures/S19_Climate_CO2Emulator.png\n")

# EoF
