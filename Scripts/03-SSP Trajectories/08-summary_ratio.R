## =============================================================================
## 08-summary_ratio.R
## Summary of the RATIO_BASE_YEAR->END_YEAR ratio (value2060 / value2025) of
## every GDP-intensity ("_gdp") metric and of the per-capita biomass metrics
## (PC_METRICS: crops, livestock, roundwood -- sampled per capita in
## 04-Simulation/01-Sampling.R), per (Variable, Region, SSP), across
## every individual run -- literal min/median/max + 90% CI (5th/95th percentile).
## Moved out of 04-trajectory_figures.R: same input (metrics_levels_raw.csv),
## same years and same ratio definition (runs with value_base <= 0 dropped),
## so it stays consistent with the per-panel tables in 04-07 (those
## tables keep showing the RAW, unfixed ratios).
##
## One fix applied to the summary (raw values kept in Min_raw/Max_raw, every
## touched cell marked in the Fix column):
##   SSP4 has a single run (one model, one scenario): its Min/Median/Max/CI90 are
##   borrowed from the SSP2 cell of the same Variable x Region ("ssp2_bounds").
##   N keeps SSP4's own run count.
##
## Figure: horizontal min-max range bars of the ratio for a selected set
## of /GDP variables, one panel per variable (4x2 grid, common x scale); y axis
## = SSP, each a tight cluster (World = thick black bar, then R10 regions as
## thin coloured bars). Regions labelled directly in the roundwood SSP3 cluster.
##
## The per-capita biomass metrics are also summarised pooled over all SSPs, by
## region (N, Min, Median, Max, P05, P95): the bounds 01-Sampling.R uses
## for biomass. Runs with a negative end value are dropped everywhere.
##
## Input:  Parameters/IIASA-Trajectories/metrics_levels_raw.csv, metric_units.csv (from 03)
## Outputs:
##   Parameters/IIASA-Trajectories/summary_ratio_{END_YEAR}_{RATIO_BASE_YEAR}.csv
##   Parameters/IIASA-Trajectories/summary_ratio_pc_pooled_{END_YEAR}_{RATIO_BASE_YEAR}.csv
##   Figures/Inputs/IIASA/Trajectories/GDP/SummaryRatio/summary_ratio_{END_YEAR}_{RATIO_BASE_YEAR}.png (+ SVG mirror)
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(patchwork)

RATIO_BASE_YEAR <- 2025L # reference year for all ratio/index calcs (2020 excluded: an anomalous year)
OUT_DIR <- "Parameters/IIASA-Trajectories"
FIG_DIR <- "Figures/Inputs/IIASA/Trajectories/GDP/SummaryRatio"
FIG_DIR_SVG <- "Figures/Inputs/IIASA/SVG/Trajectories/GDP/SummaryRatio"

dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(FIG_DIR_SVG, showWarnings = FALSE, recursive = TRUE)


# Step 1: Load metric levels, keep GDP-intensity metrics -------------------------

cat("STEP 1: Load metric levels\n")

metrics_levels_raw <- read_csv(file.path(OUT_DIR, "metrics_levels_raw.csv"), show_col_types = FALSE)
metric_units <- read_csv(file.path(OUT_DIR, "metric_units.csv"), show_col_types = FALSE)

END_YEAR <- max(metrics_levels_raw$year) # FORECAST_END, read off the data itself
GDP_METRICS <- metric_units$metric[str_ends(metric_units$metric, "_gdp")]
# Biomass does not scale with GDP: its ratios are also summarised per capita
PC_METRICS <- c("agri_crops_pc", "agri_livestock_pc", "forestry_production_pc")
GDP_METRICS <- c(GDP_METRICS, PC_METRICS) # same ratio, min-max and fix below
cat("  /GDP metrics:", length(GDP_METRICS) - length(PC_METRICS), "| per-capita biomass metrics:", length(PC_METRICS), "\n")


# Step 2: Raw min/max/90%CI of the ratio per (Variable, Region, SSP) ----------

cat("\nSTEP 2: Raw ratio summary\n")

summary_base <- metrics_levels_raw %>%
  filter(metric %in% GDP_METRICS, year == RATIO_BASE_YEAR) %>%
  dplyr::select(metric, region, model, family, ssp, value_base = value)

# Ratio of every individual run; a negative end value (one scenario reports
# negative gas primary energy for Europe) is not a ratio and is dropped
ratio_runs <- metrics_levels_raw %>%
  filter(metric %in% GDP_METRICS, year == END_YEAR) %>%
  dplyr::select(metric, region, model, family, ssp, value_end = value) %>%
  inner_join(summary_base, by = c("metric", "region", "model", "family", "ssp")) %>%
  filter(value_base > 0, value_end >= 0) %>%
  mutate(rel = value_end / value_base)

summary_raw <- ratio_runs %>%
  group_by(metric, region, ssp) %>%
  summarise(
    N = n(),
    Min = min(rel), Median = median(rel), Max = max(rel),
    CI90_Lo = quantile(rel, 0.05, names = FALSE), CI90_Hi = quantile(rel, 0.95, names = FALSE),
    .groups = "drop"
  ) %>%
  mutate(Min_raw = Min, Max_raw = Max)

cat("  Cells:", nrow(summary_raw), "\n")


# Step 3: SSP4 (single run) borrows SSP2 bounds (same Variable x Region) --------

cat("\nSTEP 3: SSP4 <- SSP2 bounds\n")

ssp2_cells <- summary_raw %>%
  filter(ssp == "SSP2") %>%
  dplyr::select(metric, region, S2_Min = Min, S2_Median = Median, S2_Max = Max, S2_CI90_Lo = CI90_Lo, S2_CI90_Hi = CI90_Hi)

summary_fix <- summary_raw %>%
  left_join(ssp2_cells, by = c("metric", "region")) %>%
  mutate(
    borrow = ssp == "SSP4" & !is.na(S2_Max),
    Fix = if_else(borrow, "ssp2_bounds", NA_character_),
    Min = if_else(borrow, S2_Min, Min),
    Median = if_else(borrow, S2_Median, Median),
    Max = if_else(borrow, S2_Max, Max),
    CI90_Lo = if_else(borrow, S2_CI90_Lo, CI90_Lo),
    CI90_Hi = if_else(borrow, S2_CI90_Hi, CI90_Hi)
  )

cat("  SSP4 cells borrowing SSP2 bounds:", sum(summary_fix$borrow), "of", sum(summary_fix$ssp == "SSP4"), "\n")

summary_ratio <- summary_fix %>%
  transmute(Variable = metric, Region = region, SSP = ssp, N, Min, Median, Max, CI90_Lo, CI90_Hi, Min_raw, Max_raw, Fix) %>%
  arrange(Variable, Region, SSP)

summary_file <- file.path(OUT_DIR, paste0("summary_ratio_", END_YEAR, "_", RATIO_BASE_YEAR, ".csv"))
write_csv(summary_ratio, summary_file)
cat("  Saved", summary_file, "(", nrow(summary_ratio), "rows )\n")


# Step 4: Per-capita biomass metrics pooled over all SSPs -------------------------
# Biomass use per person barely responds to income across scenarios, so its
# bounds are pooled over SSPs and sampled independently of GDP (01-Sampling.R).

cat("\nSTEP 4: Per-capita biomass ratios pooled over SSPs\n")

summary_pc_pooled <- ratio_runs %>%
  filter(metric %in% PC_METRICS) %>%
  group_by(metric, region) %>%
  summarise(
    N = n(),
    Min = min(rel), Median = median(rel), Max = max(rel),
    P05 = quantile(rel, 0.05, names = FALSE), P95 = quantile(rel, 0.95, names = FALSE),
    .groups = "drop"
  ) %>%
  transmute(Variable = metric, Region = region, N, Min, Median, Max, P05, P95) %>%
  arrange(Variable, Region)

print(summary_pc_pooled %>% mutate(across(c(Min, Max, P05, P95), \(x) round(x, 2))) %>% as.data.frame())
pooled_file <- file.path(OUT_DIR, paste0("summary_ratio_pc_pooled_", END_YEAR, "_", RATIO_BASE_YEAR, ".csv"))
write_csv(summary_pc_pooled, pooled_file)
cat("  Saved", pooled_file, "(", nrow(summary_pc_pooled), "rows )\n")


# Step 5: Range figure -- selected /GDP variables, semantic groups = columns ---

cat("\nSTEP 5: Summary ratio range figure\n")

FIG_VARS <- tibble::tribble(
  ~group, ~Variable, ~var_label,
  "Fossil fuels", "pe_coal_gdp", "Coal primary energy per GDP",
  "Fossil fuels", "pe_gas_gdp", "Gas primary energy per GDP",
  "Fossil fuels", "pe_oil_gdp", "Oil primary energy per GDP",
  "Materials", "steel_gdp", "Steel production per GDP",
  "Materials", "cement_gdp", "Cement production per GDP",
  "Biomass", "agri_crops_pc", "Crop production per capita",
  "Biomass", "agri_livestock_pc", "Livestock production per capita",
  "Biomass", "forestry_production_pc", "Roundwood production per capita"
) %>%
  mutate(group = factor(group, levels = unique(group))) %>%
  group_by(group) %>%
  mutate(k = row_number()) %>%
  ungroup()

REGION_ORDER <- c(
  "World", "Africa (R10)", "China+ (R10)", "Europe (R10)", "India+ (R10)",
  "Latin America (R10)", "Middle East (R10)", "North America (R10)",
  "Pacific OECD (R10)", "Reforming Economies (R10)", "Rest of Asia (R10)"
)

# Sort R10 regions by GDP/cap (median across runs, RATIO_BASE_YEAR), richest first; World stays on top
gdppc_order <- metrics_levels_raw %>%
  filter(metric == "gdp_pc", year == RATIO_BASE_YEAR, region %in% REGION_ORDER[-1]) %>%
  group_by(region) %>%
  summarise(gdppc = median(value, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(gdppc))
REGION_ORDER <- c("World", gdppc_order$region)
print(as.data.frame(gdppc_order))

# fmt: skip
PALETTE_R10 <- c(
  "World"                      = "#000000",
  "Africa (R10)"                = "#EE7733",
  "China+ (R10)"                = "#CC3311",
  "Europe (R10)"                = "#0077BB",
  "India+ (R10)"                = "#AA3377",
  "Latin America (R10)"         = "#228B22",
  "Middle East (R10)"           = "#CCBB44",
  "North America (R10)"         = "#004488",
  "Pacific OECD (R10)"          = "#33BBEE",
  "Reforming Economies (R10)"   = "#882255",
  "Rest of Asia (R10)"          = "#44AA99"
)

SSP_LEVELS <- SSP_SAMPLED # SSP4 excluded unless re-added in 00-CommonParameters.R

pb_set_geom_defaults("wide")

# Row positions (y, top-down): one panel per variable, one tight cluster per
# SSP centred on y = s (World first, then R10 regions), REGION_STEP apart.
REGION_STEP <- 0.045 # cluster height = 10 * 0.045 = 0.45 -> 0.55 gap between SSPs
LABEL_VAR <- "forestry_production_pc" # panel carrying the direct region labels
LABEL_SSP <- "SSP3" # SSP cluster labelled within that panel

fig_data <- summary_ratio %>%
  inner_join(FIG_VARS, by = "Variable") %>%
  filter(Region %in% REGION_ORDER, SSP %in% SSP_LEVELS) %>%
  mutate(
    s = match(SSP, SSP_LEVELS),
    r = match(Region, REGION_ORDER),
    y = s + (r - (length(REGION_ORDER) + 1) / 2) * REGION_STEP,
    is_world = Region == "World",
    var_label = factor(var_label, levels = FIG_VARS$var_label)
  )

fig_region_labels <- fig_data %>%
  filter(Variable == LABEL_VAR, SSP == LABEL_SSP) %>%
  mutate(
    label = str_remove(Region, " \\(R10\\)"),
    lab_size = if_else(is_world, pb_annot_size("wide", 8), pb_annot_size("wide", 7))
  )

# Representative run per SSP: IIASA marker scenario; SSP2 has 3 markers -> keep
# the Medium one; SSP4 has no marker -> its single run.
MARKER_FAMILY_SSP2 <- "Medium"

fig_marker <- metrics_levels_raw %>%
  filter(
    metric %in% FIG_VARS$Variable, region %in% REGION_ORDER, year %in% c(RATIO_BASE_YEAR, END_YEAR),
    marker | ssp == "SSP4", !(ssp == "SSP2" & family != MARKER_FAMILY_SSP2)
  ) %>%
  dplyr::select(metric, region, ssp, year, value) %>%
  pivot_wider(names_from = year, values_from = value, names_prefix = "v") %>%
  mutate(rel = .data[[paste0("v", END_YEAR)]] / .data[[paste0("v", RATIO_BASE_YEAR)]]) %>%
  filter(.data[[paste0("v", RATIO_BASE_YEAR)]] > 0) %>%
  inner_join(fig_data, by = c("metric" = "Variable", "region" = "Region", "ssp" = "SSP")) %>%
  mutate(pt_size = if_else(is_world, 1.6, 1.0))

X_MAX <- 4 # fixed zoom via coord_cartesian: bars beyond it are clipped, not dropped

# One plot per variable (patchwork), so every panel carries its own x axis title
plots_ratio <- list()
for (v in levels(fig_data$var_label)) {
  fig_data_v <- fig_data %>% filter(var_label == v)
  fig_marker_v <- fig_marker %>% filter(var_label == v)
  fig_region_labels_v <- fig_region_labels %>% filter(var_label == v)
  # Bars cut at X_MAX: their maximum, written at the right end above the bar
  # (below it when another cut bar sits just above in the same SSP cluster)
  fig_beyond_v <- fig_data_v %>%
    filter(Max > X_MAX) %>%
    group_by(SSP) %>%
    arrange(y) %>%
    mutate(lab_vjust = if_else(row_number() == 1, -0.4, 1.4)) %>%
    ungroup()

  plots_ratio[[v]] <- ggplot(fig_data_v) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey60", linewidth = 0.3) +
    geom_segment(
      data = fig_data_v %>% filter(Max > Min),
      aes(x = Min, xend = Max, y = y, yend = y, colour = Region, linewidth = is_world)
    ) +
    geom_point(
      data = fig_data_v %>% filter(Max == Min),
      aes(x = Min, y = y, colour = Region, size = is_world)
    ) +
    geom_point(
      data = fig_marker_v, aes(x = rel, y = y, colour = region),
      shape = 21, fill = "white", stroke = 0.5, size = fig_marker_v$pt_size
    ) +
    geom_text(
      data = fig_beyond_v, aes(x = X_MAX - 0.03, y = y, label = sprintf("%.1f", Max), colour = Region, vjust = lab_vjust),
      hjust = 1, size = pb_annot_size("wide", 7)
    ) +
    scale_colour_manual(values = PALETTE_R10, guide = "none") +
    scale_linewidth_manual(values = c(`TRUE` = 1.3, `FALSE` = 0.35), guide = "none") +
    scale_size_manual(values = c(`TRUE` = 1.0, `FALSE` = 0.5), guide = "none") +
    scale_x_continuous(breaks = 0:X_MAX, labels = scales::label_number(accuracy = 1)) +
    scale_y_reverse(breaks = seq_along(SSP_LEVELS), labels = SSP_LEVELS) +
    coord_cartesian(xlim = c(0, X_MAX), ylim = c(length(SSP_LEVELS) + 0.4, 0.6), expand = FALSE) +
    labs(title = v, x = paste0("Ratio ", END_YEAR, " / ", RATIO_BASE_YEAR), y = NULL) +
    theme_pb_wide() +
    theme(
      axis.ticks.y = element_blank(),
      panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank(),
      plot.title = element_text(size = 8),
      plot.margin = margin(t = 2, r = 4, b = 4, l = 4)
    )
  # direct region labels, only in the panel that carries them
  if (nrow(fig_region_labels_v) > 0) {
    plots_ratio[[v]] <- plots_ratio[[v]] +
      ggrepel::geom_text_repel(
        data = fig_region_labels_v, aes(x = Max, y = y, label = label, colour = Region),
        hjust = 0, nudge_x = 2.5 - fig_region_labels_v$Max, direction = "y", fontface = "bold",
        size = fig_region_labels_v$lab_size, segment.size = 0.2, segment.colour = "grey60",
        min.segment.length = 0, box.padding = 0.05, point.padding = 0, max.overlaps = Inf, seed = 1
      )
  }
}
fig_ratio <- patchwork::wrap_plots(plots_ratio, ncol = 2, nrow = 4) +
  patchwork::plot_annotation(
    caption = paste0(
      "Bars: min–max of the per-run ratio.\n",
      "Open circles: marker scenario (SSP2: ", MARKER_FAMILY_SSP2, " marker)."
    ),
    theme = theme_pb_wide() + theme(plot.caption = element_text(size = 7, hjust = 0, colour = "#666666"))
  )

fig_name <- paste0("summary_ratio_", END_YEAR, "_", RATIO_BASE_YEAR)
ggsave("Figures/Supporting-Figures/S03_SSP_IntensityRatio_2060_2025.png", fig_ratio, units = "cm", dpi = 600, width = 17, height = 20)
ggsave("Figures/SVG/Supporting-Figures/S03_SSP_IntensityRatio_2060_2025.svg", fig_ratio, units = "cm", width = 17, height = 20)
group_svg_layers("Figures/SVG/Supporting-Figures/S03_SSP_IntensityRatio_2060_2025.svg")
dir.create("Figures/Supporting-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(
  fig_data %>% dplyr::select(Variable, var_label, SSP, Region, Min, Max) %>%
    left_join(fig_marker %>% dplyr::select(Variable = metric, Region = region, SSP = ssp, marker_ratio = rel), by = c("Variable", "Region", "SSP")),
  "Figures/Supporting-Figures/RawData/S03_SSP_IntensityRatio_2060_2025.csv"
)

cat("  Saved", "Figures/Supporting-Figures/S03_SSP_IntensityRatio_2060_2025.png", "\n")

# EoF
