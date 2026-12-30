## =============================================================================
## ExtFig04 - RegionalAnalysis.R  -> Extended Data Figure 4
## 2 rows x 3 columns, all panels by region (8 regions, PALETTE_REGIONS), all at
## FIG_YEAR (2060). Shown as P, G/P, and M/P (primary material mass per person,
## tonnes per person -- NOT divided by GDP) per material group:
##   Row 1: a) P (population), b) G/P (GDP per capita), c) M/P -- Biomass
##   Row 2: d) M/P -- Fossil fuels, e) M/P -- Metal ores, f) M/P -- Non-metallic minerals
## P and G/P don't vary by material (region-level demographic/economic values),
## so they each get ONE panel; M/P (primary material consumption per person) gets
## its own panel per material group -- 2 + 4 = 6 panels.
##
## Each panel: horizontal bars (one per region, sorted high-to-low, high at
## top), no y-axis text -- region name direct-labelled above its bar,
## left-aligned (never over the bar, CI or point). Bar = median across
## MC runs; error bar = 5th-95th percentile (90% CI); yellow diamond = the
## base year (FIG_YEAR_BASE = 2024), the same in every run: population and GDP
## of 2024, primary consumption from Results/MC/mc_state_2024.csv
## (03-RunSimulations.R). Every panel's bars are filled by region (PALETTE_REGIONS,
## same colour throughout) -- no material/end-use composition breakdown and no
## world/average reference line (a world total or average doesn't read
## sensibly once the bars are raw region-level mass rather than a ratio).
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

FIG_YEAR <- 2060L # this figure's snapshot year
FIG_YEAR_BASE <- 2024L # base year -- this figure's "point" reference
HIST_FILL <- "#E0A030" # base-year diamonds (as the historical diamonds of Figure 3)

pb_set_geom_defaults("largeFont")

cat("=== ExtFig04 - Regional Analysis ===\n\n")

# STEP 1: Load data ------------------------------------------------------------

results <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year == FIG_YEAR) |>
  dplyr::select(run_id, region, material_group, year, primary_consumption_Mt, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::collect()
# 2024 (base year), the same in every run
results <- dplyr::bind_rows(
  tidyr::crossing(
    results |> dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo),
    readr::read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |> dplyr::select(region, material_group, year, primary_consumption_Mt)
  ),
  results
)
gdp_region_hist <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE)
pop_region_hist <- readr::read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE)
ssp_drivers <- readr::read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)

cat("  Runs:", dplyr::n_distinct(results$run_id), "| Regions:", dplyr::n_distinct(results$region), "\n\n")

# STEP 2: Per-run, per-region population & GDP, both years --------------------
# Continuous SSP blend (same construction Figure 4 uses for its world total),
# kept at region level and at both FIG_YEAR_BASE/FIG_YEAR here.

gdp_2024_region <- gdp_region_hist |>
  dplyr::filter(year == 2024) |>
  dplyr::rename(region = Region, gdp_2024 = GDP_PPP2021USD) |>
  dplyr::select(region, gdp_2024)

pop_2024_region <- pop_region_hist |>
  dplyr::filter(year == 2024) |>
  dplyr::rename(region = Region, pop_2024 = population) |>
  dplyr::select(region, pop_2024)

run_ssp <- results |>
  dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo)

pop_idx_region <- ssp_drivers |>
  dplyr::filter(variable == "Population", year %in% c(FIG_YEAR_BASE, FIG_YEAR)) |>
  dplyr::select(scenario, region, year, pop_idx = index)

gdppc_idx_region <- ssp_drivers |>
  dplyr::filter(variable == "GDP|PPP [per capita]", year %in% c(FIG_YEAR_BASE, FIG_YEAR)) |>
  dplyr::select(scenario, region, year, gdppc_idx = index)

pop_idx_blend <- run_ssp |>
  dplyr::select(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::left_join(
    pop_idx_region |> dplyr::rename(ssp_lo = scenario),
    by = "ssp_lo",
    relationship = "many-to-many"
  ) |>
  dplyr::left_join(
    pop_idx_region |> dplyr::rename(ssp_hi = scenario, pop_idx_hi = pop_idx),
    by = c("ssp_hi", "region", "year")
  ) |>
  dplyr::mutate(pop_idx_blend = ssp_share_lo * pop_idx + (1 - ssp_share_lo) * pop_idx_hi) |>
  dplyr::select(run_id, region, year, pop_idx_blend)

gdppc_idx_blend <- run_ssp |>
  dplyr::select(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::left_join(
    gdppc_idx_region |> dplyr::rename(ssp_lo = scenario),
    by = "ssp_lo",
    relationship = "many-to-many"
  ) |>
  dplyr::left_join(
    gdppc_idx_region |> dplyr::rename(ssp_hi = scenario, gdppc_idx_hi = gdppc_idx),
    by = c("ssp_hi", "region", "year")
  ) |>
  dplyr::mutate(gdppc_idx_blend = ssp_share_lo * gdppc_idx + (1 - ssp_share_lo) * gdppc_idx_hi) |>
  dplyr::select(run_id, region, year, gdppc_idx_blend)

run_region_year <- pop_idx_blend |>
  dplyr::left_join(gdppc_idx_blend, by = c("run_id", "region", "year")) |>
  dplyr::left_join(pop_2024_region, by = "region") |>
  dplyr::left_join(gdp_2024_region, by = "region") |>
  dplyr::mutate(
    pop_run = pop_2024 * pop_idx_blend,
    gdp_run = gdp_2024 * pop_idx_blend * gdppc_idx_blend
  ) |>
  dplyr::select(run_id, region, year, pop_run, gdp_run)

# STEP 3: Primary material mass by run/region/year, per material group --------
# "Primary" = primary_consumption_Mt only (secondary_supply_Mt excluded).
# Bars are coloured by region (not by material/end-use detail), so this is
# just each group's total mass -- no composition breakdown needed.

material_long <- dplyr::bind_rows(
  results |>
    dplyr::filter(material_group == "biomass") |>
    dplyr::transmute(run_id, region, year, panel = "Biomass", primary_Mt = primary_consumption_Mt),
  results |>
    dplyr::filter(material_group == "fossil_fuels") |>
    dplyr::transmute(run_id, region, year, panel = "Fossil fuels", primary_Mt = primary_consumption_Mt),
  results |>
    dplyr::filter(material_group %in% METAL_GROUPS_ALL) |>
    dplyr::transmute(run_id, region, year, panel = "Metal ores", primary_Mt = primary_consumption_Mt),
  results |>
    dplyr::filter(material_group == "nonmetallic_minerals") |>
    dplyr::transmute(run_id, region, year, panel = "Non-metallic minerals", primary_Mt = primary_consumption_Mt)
) |>
  dplyr::group_by(run_id, region, year, panel) |>
  dplyr::summarise(primary_Mt = sum(primary_Mt, na.rm = TRUE), .groups = "drop")

# STEP 4: Long panel table (all 6 panels), value in each panel's own display
# unit -- P: million people, G/P: '000 USD/person, M/P: tonnes per person
# (primary mass over the run's own population of that region and year) --------

panel_long <- dplyr::bind_rows(
  run_region_year |> dplyr::transmute(run_id, region, year, panel = "P", value = pop_run / 1e6),
  run_region_year |> dplyr::transmute(run_id, region, year, panel = "G/P", value = gdp_run / pop_run / 1e3),
  material_long |>
    dplyr::left_join(run_region_year |> dplyr::select(run_id, region, year, pop_run), by = c("run_id", "region", "year")) |>
    dplyr::transmute(run_id, region, year, panel, value = primary_Mt * 1e6 / pop_run)
)

# STEP 5: Region-level bar (median) + 90% CI (5th-95th pct), FIG_YEAR ----------

region_total_long <- panel_long |>
  dplyr::group_by(run_id, region, year, panel) |>
  dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = "drop")

region_total_stats <- region_total_long |>
  dplyr::filter(year == FIG_YEAR) |>
  dplyr::group_by(panel, region) |>
  dplyr::summarise(
    bar_med = median(value),
    p05 = quantile(value, 0.05),
    p95 = quantile(value, 0.95),
    .groups = "drop"
  )

# STEP 6: Region-level point -- same median statistic, FIG_YEAR_BASE ----------

region_point <- region_total_long |>
  dplyr::filter(year == FIG_YEAR_BASE) |>
  dplyr::group_by(panel, region) |>
  dplyr::summarise(point = median(value), .groups = "drop")

# STEP 7: Label placement -- region name above its bar, left-aligned at the
# panel's left edge (the bar, CI and point sit in the lower half of each row) --

region_total_stats <- region_total_stats |>
  dplyr::left_join(region_point, by = c("panel", "region")) |>
  dplyr::group_by(panel) |>
  dplyr::mutate(
    panel_max = max(bar_med, na.rm = TRUE),
    label_x = 0.015 * max(p95, na.rm = TRUE)
  ) |>
  dplyr::ungroup()

cat("  Panel rows -- region_total_stats:", nrow(region_total_stats), "\n\n")

# NOTE on region ordering: each panel sorts its own 8 regions independently
# (high-to-low). forcats::fct_reorder() is deliberately called separately for
# EACH panel's plot below (never once on the combined table) -- a factor
# column has one shared levels order, so computing it once across all 6
# panels stacked together would silently collapse every panel onto the same
# order instead of each panel's own.

# Plot --------------------------------------------------------------------

X_LAB <- c(
  "P" = "Population (million people)",
  "G/P" = "GDP per capita ('000 $)",
  # one short title for the four material panels (the longer per-material titles ran into each other)
  "Biomass" = "Primary consumption (t/person)",
  "Fossil fuels" = "Primary consumption (t/person)",
  "Metal ores" = "Primary consumption (t/person)",
  "Non-metallic minerals" = "Primary consumption (t/person)"
)

# Panel a: Population -- fill = region (direct labels carry region identity,
# so no legend).
totals_a <- region_total_stats |>
  dplyr::filter(panel == "P") |>
  dplyr::mutate(region_fct = forcats::fct_reorder(region, bar_med))
point_a <- region_point |>
  dplyr::filter(panel == "P") |>
  dplyr::mutate(region_fct = factor(region, levels = levels(totals_a$region_fct)))

p_a <- ggplot(totals_a, aes(x = bar_med, y = region_fct)) +
  geom_col(aes(fill = region), width = 0.36, colour = "black", linewidth = 0.15, show.legend = FALSE, position = position_nudge(y = -0.18)) +
  geom_errorbar(aes(xmin = p05, xmax = p95), width = 0.2, linewidth = 0.35, position = position_nudge(y = -0.18)) +
  geom_point(
    data = point_a,
    aes(x = point, y = region_fct),
    shape = 23,
    fill = HIST_FILL,
    colour = "black",
    size = 1.5,
    stroke = 0.3,
    position = position_nudge(y = -0.18)
  ) +
  geom_text(aes(x = label_x, label = region), hjust = 0, nudge_y = 0.25, colour = "#222222", size = pb_annot_size("largeFont")) +
  scale_fill_manual(values = PALETTE_REGIONS) +
  scale_x_continuous(labels = scales::label_comma(accuracy = 1), expand = expansion(mult = c(0, 0.12))) +
  # Direct label of the open circle: on East Asia's name line, ending just above its point
  annotate("text", x = totals_a$point[totals_a$region == "East Asia"] + 0.03 * max(totals_a$p95), y = match("East Asia", levels(totals_a$region_fct)) + 0.25, label = paste0(FIG_YEAR_BASE, " value"), hjust = 1, fontface = "bold", colour = "#222222", size = pb_annot_size("largeFont")) +
  labs(tag = "a", title = "Population (P)", x = X_LAB[["P"]], y = NULL) +
  theme_pb_large() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.tag = element_text(face = "bold"),
    plot.tag.location = "panel",
    plot.tag.position = c(0.96, 0.94) # top-right corner, inside the panel
  )

# Panel b: GDP per capita -- fill = region.
totals_b <- region_total_stats |>
  dplyr::filter(panel == "G/P") |>
  dplyr::mutate(region_fct = forcats::fct_reorder(region, bar_med))
point_b <- region_point |>
  dplyr::filter(panel == "G/P") |>
  dplyr::mutate(region_fct = factor(region, levels = levels(totals_b$region_fct)))

p_b <- ggplot(totals_b, aes(x = bar_med, y = region_fct)) +
  geom_col(aes(fill = region), width = 0.36, colour = "black", linewidth = 0.15, show.legend = FALSE, position = position_nudge(y = -0.18)) +
  geom_errorbar(aes(xmin = p05, xmax = p95), width = 0.2, linewidth = 0.35, position = position_nudge(y = -0.18)) +
  geom_point(
    data = point_b,
    aes(x = point, y = region_fct),
    shape = 23,
    fill = HIST_FILL,
    colour = "black",
    size = 1.5,
    stroke = 0.3,
    position = position_nudge(y = -0.18)
  ) +
  geom_text(aes(x = label_x, label = region), hjust = 0, nudge_y = 0.25, colour = "#222222", size = pb_annot_size("largeFont")) +
  scale_fill_manual(values = PALETTE_REGIONS) +
  scale_x_continuous(labels = scales::label_comma(accuracy = 1), expand = expansion(mult = c(0, 0.12))) +
  labs(tag = "b", title = "GDP per capita (G/P)", x = X_LAB[["G/P"]], y = NULL) +
  theme_pb_large() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.tag = element_text(face = "bold"),
    plot.tag.location = "panel",
    plot.tag.position = c(0.96, 0.94) # top-right corner, inside the panel
  )

# Panels c-f: M -- fill = region (same as panels a/b).
mg_panels <- list(
  c(tag = "c", panel = "Biomass", title = "Biomass (M/P)"),
  c(tag = "d", panel = "Fossil fuels", title = "Fossil fuels (M/P)"),
  c(tag = "e", panel = "Metal ores", title = "Metal ores (M/P)"),
  c(tag = "f", panel = "Non-metallic minerals", title = "Non-metallic minerals (M/P)")
)

mg_plots <- list()
for (spec in mg_panels) {
  pnl <- spec[["panel"]]
  totals_pnl <- region_total_stats |>
    dplyr::filter(panel == pnl) |>
    dplyr::mutate(region_fct = forcats::fct_reorder(region, bar_med))
  point_pnl <- region_point |>
    dplyr::filter(panel == pnl) |>
    dplyr::mutate(region_fct = factor(region, levels = levels(totals_pnl$region_fct)))

  mg_plots[[pnl]] <- ggplot(totals_pnl, aes(x = bar_med, y = region_fct)) +
    geom_col(aes(fill = region), width = 0.36, colour = "black", linewidth = 0.15, show.legend = FALSE, position = position_nudge(y = -0.18)) +
    geom_errorbar(aes(xmin = p05, xmax = p95), width = 0.2, linewidth = 0.35, position = position_nudge(y = -0.18)) +
    geom_point(
      data = point_pnl,
      aes(x = point, y = region_fct),
      shape = 23,
      fill = HIST_FILL,
      colour = "black",
      size = 1.5,
      stroke = 0.3,
      position = position_nudge(y = -0.18)
    ) +
    geom_text(aes(x = label_x, label = region), hjust = 0, nudge_y = 0.25, colour = "#222222", size = pb_annot_size("largeFont")) +
    scale_fill_manual(values = PALETTE_REGIONS) +
    scale_x_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.12))) +
    labs(tag = spec[["tag"]], title = spec[["title"]], x = X_LAB[[pnl]], y = NULL) +
    theme_pb_large() +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.tag = element_text(face = "bold"),
      plot.tag.location = "panel",
      plot.tag.position = c(0.96, 0.94) # top-right corner, inside the panel
    )
}

fig <- (p_a + p_b + mg_plots[["Biomass"]] + mg_plots[["Fossil fuels"]] + mg_plots[["Metal ores"]] + mg_plots[["Non-metallic minerals"]]) +
  patchwork::plot_layout(ncol = 3, nrow = 2)

# Save ------------------------------------------------------------------

ggsave("Figures/Ext-Data-Figures/ExtFig04_RegionalAnalysis.png", fig, units = "cm", dpi = 600, width = 17.4, height = 13)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig04_RegionalAnalysis.svg", fig, units = "cm", width = 17.4, height = 13)
clean_svg("Figures/SVG/Ext-Data-Figures/ExtFig04_RegionalAnalysis.svg")

dir.create("Figures/Ext-Data-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(region_total_stats, "Figures/Ext-Data-Figures/RawData/ExtFig04_region_totals.csv")
readr::write_csv(region_point, "Figures/Ext-Data-Figures/RawData/ExtFig04_region_point.csv")

cat("  Saved: Figures/Ext-Data-Figures/ExtFig04_RegionalAnalysis.png, Figures/SVG/Ext-Data-Figures/ExtFig04_RegionalAnalysis.svg\n")
cat("=== ExtFig04 - Regional Analysis done ===\n")

# EoF
