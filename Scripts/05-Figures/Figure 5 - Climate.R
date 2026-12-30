## Figure 5 - Climate.R  -> Figures/Fig5 - Climate.png (MAIN Figure 5)
## Run "Figure 3 - Sensitivity - PrepareData.R" and "Figure 5 - Climate - PrepareData.R"
## first: the script stops if their outputs are older than Results/MC/mc_results.parquet.
## Runs assigned to their SSP label (closest world GDP/cap growth); SSP4 is not sampled by the MC (SSP_SAMPLED).
##   Fig5 - Climate, two columns, two panels side by side:
##     a) material vs. GDP growth, GROWTH_START-FIG_END (Figure5_Scatter.csv),
##        margins: material density (top), GDP histogram (right)
##     (a and b: filled 33%/66% HDR contours + median run per SSP, no points)
##     b) cumulative material use vs. the run's cumulative fossil CO2 (bottom axis)
##        and the 2060 median warming it implies (top axis; straight-line fit across
##        ScenarioMIP scenarios, Figure 5 - Climate - PrepareData.R): 33%/66% HDR
##        contours
##   Also: SI S08 (cumulative material composition per SSP) and Extended Data
##   Figure 7 (warming fit and panel b by material group).
## Cumulative totals: FIG_START-FIG_END (2025-2060). Growth rates: from the base
## year GROWTH_START (2024).
## Dashed lines: 1.5 °C / 2 °C (Paris), and GROWTH_START annual use held constant.
## Deprecated Ridge / Histogram / Even versions: Scripts/05-Figures/Deprecated/.

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

pb_set_geom_defaults("small")

cat("=== Figure 5 - Climate ===\n\n")

# Parameters ------------------------------------------------------------

FIG_START <- 2025L # first year of the cumulative totals
FIG_END <- FORECAST_END # 2060 (Scripts/00-CommonParameters.R)
N_YEARS <- FIG_END - FIG_START + 1L # 36 yr, both ends inclusive
GROWTH_START <- 2024L # base year of the growth rates and of the fixed-consumption line
PARIS_LEVELS <- c(1.5, 2.0) # °C above 1850-1900
GROWTH_RATE <- 0.02 # reference line: GROWTH_START annual use growing 2%/yr

TEMP_TITLE <- paste0("Temperature change ", FIG_END, " (vs. 1850–1900)")

HDR_PROBS <- c(0.66, 0.33) # contours enclosing 66% / 33% of the density
HDR_ALPHA <- c("66%" = 0.25, "33%" = 0.55) # filled contours: 66% lighter, 33% medium (median dot: full colour)
MAP_BW <- c(1500, 0.25) # 2D-density bandwidths (Gt, °C), MASS::kde2d convention

MATERIAL_MAP <- c(
  "biomass" = "Biomass", "fossil_fuels" = "Fossil fuels", "metal_fe" = "Metal ores",
  "metal_cu" = "Metal ores", "metal_al" = "Metal ores", "metal_othernonfe" = "Metal ores", "metal_gold" = "Metal ores",
  "nonmetallic_minerals" = "Non-metallic minerals"
)
# Stacking order, bottom -> top
MAT_LEVELS <- c("Non-metallic minerals", "Metal ores", "Fossil fuels", "Biomass")

# Load data ---------------------------------------------------------------

# Annual world primary consumption per run, year and material group (summed over regions)
mc_annual <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year >= FIG_START, year <= FIG_END) |>
  dplyr::group_by(run_id, year, material_group, ssp = ssp_label) |> # SSP label: closest world GDP/cap growth
  dplyr::summarise(mass_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  dplyr::collect() |>
  dplyr::mutate(material = unname(MATERIAL_MAP[material_group]))
stopifnot(!anyNA(mc_annual$material))

# Prepared inputs must be newer than the runs
PREPARED <- paste0("Parameters/Intermediate/", c("Figure4_RunCO2.csv", "Figure4_CO2Emulator.csv", "Figure5_Scatter.csv"))
if (any(file.mtime(PREPARED) < file.mtime("Results/MC/mc_results.parquet"))) {
  stop("Older than Results/MC/mc_results.parquet, rerun the PrepareData scripts: ", paste(PREPARED[file.mtime(PREPARED) < file.mtime("Results/MC/mc_results.parquet")], collapse = ", "))
}

# Each run's cumulative fossil CO2 (Gt) and the 2060 median warming it implies
# (t_med = a + b x cum_co2_Gt, Figure 5 - Climate - PrepareData.R)
run_map <- readr::read_csv("Parameters/Intermediate/Figure4_RunCO2.csv", show_col_types = FALSE)
co2_fit <- readr::read_csv("Parameters/Intermediate/Figure4_CO2Emulator.csv", show_col_types = FALSE) |>
  dplyr::filter(stat == "t_med")

# Cumulative use per run --------------------------------------------------

# Cumulative FIG_START-FIG_END use per run and material group (Gt), and each
# group's share of the run total
cum_mat <- mc_annual |>
  dplyr::group_by(run_id, ssp, material) |>
  dplyr::summarise(cum_Gt = sum(mass_Mt) / 1e3, .groups = "drop") |>
  dplyr::group_by(run_id) |>
  dplyr::mutate(total_Gt = sum(cum_Gt), share = cum_Gt / total_Gt) |>
  dplyr::ungroup()

# Base-year use held constant: GROWTH_START annual use (the same in every run,
# mc_state_2024.csv) x N_YEARS
today_mat <- readr::read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |>
  dplyr::group_by(material = unname(MATERIAL_MAP[material_group])) |>
  dplyr::summarise(mass_Mt = sum(primary_consumption_Mt), .groups = "drop")
today_const_Gt <- sum(today_mat$mass_Mt) * N_YEARS / 1e3

# Same GROWTH_START level growing GROWTH_RATE per year: geometric sum over FIG_START-FIG_END
growth_Gt <- sum(today_mat$mass_Mt) * (1 + GROWTH_RATE) * ((1 + GROWTH_RATE)^N_YEARS - 1) / GROWTH_RATE / 1e3

VLINES <- tibble::tibble(
  x = c(today_const_Gt, growth_Gt),
  label = c("0%/yr growth", paste0("+", GROWTH_RATE * 100, "%/yr growth"))
)

cat(
  "  Runs:", dplyr::n_distinct(cum_mat$run_id), "| today's use held constant:", round(today_const_Gt),
  "Gt | +2%/yr:", round(growth_Gt), "Gt\n"
)

# Per-run cumulative total (mapped version below)
totals_df <- cum_mat |>
  dplyr::distinct(run_id, ssp, total_Gt) |>
  dplyr::mutate(ssp = factor(ssp, levels = SSP_SAMPLED))

# Mapped version: scatter + 2D density ---------------------------------------

mapped_df <- totals_df |>
  dplyr::mutate(ssp = as.character(ssp)) |>
  dplyr::inner_join(run_map, by = "run_id")
stopifnot(nrow(mapped_df) == nrow(totals_df))

X_LIM_MAP <- c(floor(min(mapped_df$total_Gt) / 500) * 500, ceiling(max(mapped_df$total_Gt) / 500) * 500) # range of the runs, rounded out to 500 Gt

# Single reference line: GROWTH_START use held constant
VLINES_MAP <- VLINES[1, ] |> dplyr::mutate(label = paste0("Fixed ", GROWTH_START, " consumption"))

# Warming range of the runs, with a small pad (not rounded to 0.25, so the axis
# ends just above the highest value)
map_ylim <- list(t_med = c(floor((min(mapped_df$t_med) - 0.02) * 20) / 20, ceiling((max(mapped_df$t_med) + 0.02) * 20) / 20))

# Contour key of ExtFig08 ("fried egg": dot = median run, inner/outer circle =
# 33%/66% highest-density contour), sizes in mm
KEY_R <- c(inner = 1.8, outer = 3.2) # circle radii, mm
KEY_ANG <- seq(0, 2 * pi, length.out = 100)

# Inset: pooled cumulative material composition per SSP (sums to 100%),
# stacked left -> right as Biomass, Fossil, Metals, Minerals
MAT_ORDER_INSET <- rev(MAT_LEVELS)
SSP_ORDER_INSET <- c("SSP5", "SSP3", "SSP2", "SSP1") # top -> bottom

comp_df <- cum_mat |>
  dplyr::group_by(ssp, material) |>
  dplyr::summarise(cum_Gt = sum(cum_Gt), .groups = "drop") |>
  dplyr::group_by(ssp) |>
  dplyr::mutate(share = cum_Gt / sum(cum_Gt)) |>
  dplyr::ungroup() |>
  dplyr::mutate(ssp = factor(ssp, levels = rev(SSP_ORDER_INSET)), material = factor(material, levels = MAT_LEVELS)) |>
  dplyr::arrange(ssp, match(material, MAT_ORDER_INSET)) |>
  dplyr::group_by(ssp) |>
  dplyr::mutate(x_mid = cumsum(share) - share / 2) |>
  dplyr::ungroup()

n_ssp_comp <- length(SSP_SAMPLED)

# Paris levels inside the panels' temperature range (dashed reference lines)
paris_in <- PARIS_LEVELS[PARIS_LEVELS > map_ylim$t_med[1] & PARIS_LEVELS < map_ylim$t_med[2]]


# Panel a data: material vs. GDP growth ---------------------------------------------
# Same data as "Figure 3 - Sensitivity.R" STEP 3 ("Figure 3 - Sensitivity -
# PrepareData.R"). Names: x = material growth, y = GDP growth (the panel draws
# GDP on X and material on Y).

scatter_df <- read_csv("Parameters/Intermediate/Figure5_Scatter.csv", show_col_types = FALSE)
JITTER_SEED <- 20260305L # local plotting-only seed (row order of the saved data)

# Material growth: from -1%/yr to the highest run, rounded out to 0.5%; runs
# below -1%/yr fall outside the panel (count printed)
x_range_b <- c(-0.01, ceiling(max(scatter_df$mat_cagr, na.rm = TRUE) / 0.005) * 0.005)
cat("  Panel a: runs with material growth below -1%/yr (outside the panel):", sum(scatter_df$mat_cagr < x_range_b[1]), "of", nrow(scatter_df), "| lowest:", round(100 * min(scatter_df$mat_cagr), 2), "%/yr\n")
y_range_b <- range(scatter_df$gdp_cagr, na.rm = TRUE) # GDP growth

# Regression of material on GDP growth (saved with the panel data, not drawn)
fit_b <- lm(mat_cagr ~ gdp_cagr, data = scatter_df)
fit_line_b <- tibble::tibble(gdp_cagr = y_range_b) |> dplyr::mutate(mat_cagr = coef(fit_b)[[1]] + coef(fit_b)[[2]] * gdp_cagr)

set.seed(JITTER_SEED)
scatter_df <- scatter_df[sample(nrow(scatter_df)), ]

# Per-SSP median run position (dot, as in panel b)
median_b <- scatter_df |>
  dplyr::group_by(ssp) |>
  dplyr::summarise(x = median(mat_cagr), y = median(gdp_cagr), .groups = "drop")

# Contour key: concentric outline rings for the 66% / 33% contours around a
# median dot. Sizes in mm, converted to data units with the panel side
# (BOX_CM, set below: 54 mm)
MM_X_A <- diff(x_range_b) / 54
MM_Y_A <- diff(y_range_b) / 54
KEY_R_A <- c(inner = 2.6, outer = 5.2) # ring radii, mm

# Panel a margins: densities per SSP over each SSP's own data range (truncated),
# closed by a vertical drop line at both ends so the cut reads as a bound of the
# runs, not a curve fading out. GDP growth is bounded by construction: each
# run's world GDP/cap growth lies between the lowest- and highest-growth SSP
# (03-RunSimulations.R STEP 4).
marg_a_rows <- list()
for (s in unique(scatter_df$ssp)) {
  for (v in c("mat_cagr", "gdp_cagr")) {
    vals <- scatter_df[[v]][scatter_df$ssp == s]
    d <- stats::density(vals, from = min(vals), to = max(vals), n = 256)
    # material: count-scaled (as before); GDP: each SSP's curve shifted so its
    # lowest point sits on the box edge (truncated, fairly flat densities would
    # otherwise float off the box), then scaled to its own peak
    dens_y <- if (v == "mat_cagr") d$y * length(vals) else (d$y - min(d$y)) / (max(d$y) - min(d$y))
    marg_a_rows[[paste(s, v)]] <- tibble::tibble(ssp = s, var = v, x = d$x, y = dens_y)
  }
}
marg_a <- dplyr::bind_rows(marg_a_rows)
marg_a_ends <- marg_a |>
  dplyr::group_by(ssp, var) |>
  dplyr::filter(x == min(x) | x == max(x)) |>
  dplyr::ungroup()

# Panel b margin: cumulative material use density per SSP, same construction
# as panel a's material margin (count-scaled, truncated to each SSP's own range,
# end drop lines)
marg_b_rows <- list()
for (s in unique(mapped_df$ssp)) {
  vals <- mapped_df$total_Gt[mapped_df$ssp == s]
  d <- stats::density(vals, from = min(vals), to = max(vals), n = 256)
  marg_b_rows[[s]] <- tibble::tibble(ssp = s, x = d$x, y = d$y * length(vals))
}
marg_b <- dplyr::bind_rows(marg_b_rows)
marg_b_ends <- marg_b |>
  dplyr::group_by(ssp) |>
  dplyr::filter(x == min(x) | x == max(x)) |>
  dplyr::ungroup()

BOX_CM <- 5.4 # side of panels a and b (equal squares)


# Figure 5: panels side by side, material use on the Y axis ------------------------
# a) X = GDP growth, Y = material growth; b) X = 2060 median warming,
# Y = cumulative material use. Top margin = density of the X variable, right
# margin = density of material use.

## Panel a: material growth vs. GDP growth ------------------------------------------

# SSP label above each cloud: centred on the SSP's median GDP growth,
# just above its 97th percentile of material growth
ssp_lab_v2a <- scatter_df |>
  dplyr::group_by(ssp) |>
  dplyr::summarise(x = median(gdp_cagr), y = quantile(mat_cagr, 0.97) + 0.03 * diff(x_range_b), .groups = "drop")

# Contour key (empty lower-right corner: high GDP growth, low material growth)
KEY_X0_V2 <- y_range_b[1] + 0.80 * diff(y_range_b)
KEY_Y0_V2 <- x_range_b[1] + 0.19 * diff(x_range_b)
key_rings_v2 <- tibble::tibble(
  ring = rep(names(KEY_R_A), each = length(KEY_ANG)),
  x = KEY_X0_V2 + rep(KEY_R_A, each = length(KEY_ANG)) * MM_Y_A * cos(KEY_ANG),
  y = KEY_Y0_V2 + rep(KEY_R_A, each = length(KEY_ANG)) * MM_X_A * sin(KEY_ANG)
)
key_labels_v2 <- tibble::tibble(
  label = c("66%", "33%"),
  x = KEY_X0_V2 + c(0, -0.3) * MM_Y_A,
  y = KEY_Y0_V2 + c(3.9, 1.3) * MM_X_A
)

p4v2_a_main <- ggplot(scatter_df, aes(x = gdp_cagr, y = mat_cagr)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  ggdensity::geom_hdr(
    aes(fill = ssp), colour = NA,
    probs = HDR_PROBS, method = ggdensity::method_kde(),
    xlim = y_range_b, ylim = x_range_b
  ) +
  geom_point(data = median_b, aes(x = y, y = x, fill = ssp), shape = 21, colour = "white", stroke = 0.4, size = 2) +
  geom_text(data = ssp_lab_v2a, aes(x = x, y = y, label = ssp, colour = ssp), hjust = 0.5, vjust = 0, fontface = "bold", size = pb_annot_size("small", 7)) +
  geom_path(data = key_rings_v2, aes(x = x, y = y, group = ring), inherit.aes = FALSE, colour = "grey10", linewidth = 0.25) +
  annotate(
    "segment", x = KEY_X0_V2 - 3.6 * MM_Y_A, y = KEY_Y0_V2 - 5.8 * MM_X_A, xend = KEY_X0_V2 - 0.4 * MM_Y_A, yend = KEY_Y0_V2 - 0.4 * MM_X_A,
    colour = "grey10", linewidth = 0.2
  ) +
  annotate("point", x = KEY_X0_V2, y = KEY_Y0_V2, shape = 21, size = 1.2, fill = "white", colour = "grey10", stroke = 0.4) +
  geom_text(data = key_labels_v2, aes(x = x, y = y, label = label), inherit.aes = FALSE, colour = "grey10", size = pb_annot_size("small", 7)) +
  annotate("text", x = KEY_X0_V2 - 4.5 * MM_Y_A, y = KEY_Y0_V2 - 7.2 * MM_X_A, label = "median", colour = "grey10", size = pb_annot_size("small", 7)) +
  annotate("text", x = y_range_b[1], y = x_range_b[2], label = "a", fontface = "bold", hjust = -0.4, vjust = 1.3, size = pb_annot_size("small", 10)) +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  scale_fill_manual(values = SSP_COLORS, guide = "none") +
  scale_alpha_manual(values = unname(HDR_ALPHA[c("66%", "33%")]), guide = "none") +
  coord_cartesian(xlim = y_range_b, ylim = x_range_b, expand = FALSE, clip = "off") +
  # X (GDP): ticks every 0.25%, labels every 0.5%
  scale_x_continuous(
    breaks = function(lims) (ceiling(lims[1] / 0.0025 - 1e-9):floor(lims[2] / 0.0025 + 1e-9)) * 0.0025,
    labels = function(x) {
      pct <- round(x * 100, 6)
      ifelse(abs(pct * 2 - round(pct * 2)) < 1e-6, paste0(format(round(pct, 1), drop0trailing = TRUE, trim = TRUE), "%"), "")
    }
  ) +
  # Y (material): ticks every 0.5%, labels on whole percents only
  scale_y_continuous(
    breaks = seq(x_range_b[1], x_range_b[2], by = 0.005),
    labels = function(x) {
      pct <- round(x * 100, 6)
      ifelse(abs(pct - round(pct)) < 1e-6, paste0(round(pct), "%"), "")
    }
  ) +
  labs(x = paste0("GDP annual growth ", GROWTH_START, "–", FIG_END), y = paste0("Material consumption\nannual growth ", GROWTH_START, "–", FIG_END)) +
  guides(x.sec = "axis", y.sec = "axis") + # tick marks repeated on the top and right sides (inward, no labels)
  theme_pb_small() +
  theme(axis.text.x.top = element_blank(), axis.text.y.right = element_blank(), axis.ticks.length.x.top = grid::unit(-2, "pt"), axis.ticks.length.y.right = grid::unit(-2, "pt"), plot.margin = margin(t = 0, r = 0, b = 4, l = 4, unit = "pt"))

# Top margin: GDP-growth density (each SSP scaled to its own peak), 2%/yr line
p4v2_a_top <- ggplot(marg_a |> dplyr::filter(var == "gdp_cagr"), aes(x = x, y = y, colour = ssp)) +
  geom_line(linewidth = 0.4) +
  geom_vline(xintercept = 0.02, linetype = "dashed", colour = "grey20", linewidth = 0.4) +
  annotate("text", x = 0.02, y = Inf, label = "2%", hjust = -0.2, vjust = 1.1, size = pb_annot_size("small", 7), colour = "grey20") +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  coord_cartesian(xlim = y_range_b, ylim = c(0, 1.45), expand = FALSE, clip = "off") +
  labs(title = "Material use & GDP") +
  theme_void() +
  theme(plot.title = theme_pb_small()$plot.title, plot.margin = margin(t = 2, r = 0, b = 0, l = 4, unit = "pt"))

# Right margin: material-growth density (count-scaled, end drop lines), 0% and 2%/yr lines;
# cut at the panel's lower limit
p4v2_a_right <- ggplot(marg_a |> dplyr::filter(var == "mat_cagr", x >= x_range_b[1]), aes(x = x, y = y, colour = ssp)) +
  geom_line(linewidth = 0.4) +
  geom_segment(data = marg_a_ends |> dplyr::filter(var == "mat_cagr", x >= x_range_b[1]), aes(xend = x, yend = 0), linewidth = 0.4) +
  geom_vline(xintercept = c(0, 0.02), linetype = "dashed", colour = "grey20", linewidth = 0.4) +
  annotate("text", x = c(0, 0.02), y = Inf, label = c("0%", "2%"), hjust = -0.1, vjust = -0.3, size = pb_annot_size("small", 7), colour = "grey20") +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  coord_flip(xlim = x_range_b, ylim = c(0, NA), expand = FALSE, clip = "off") +
  theme_void() +
  theme(plot.margin = margin(t = 0, r = 22, b = 4, l = 0, unit = "pt"))

## Panel b (v2): cumulative material use vs. 2060 median warming ----------------------

T_LIM_V2 <- map_ylim$t_med
T_BREAKS_V2 <- seq(ceiling(T_LIM_V2[1] * 5) / 5, floor(T_LIM_V2[2] * 5) / 5, by = 0.2)
map_median_v2 <- mapped_df |>
  dplyr::group_by(ssp) |>
  dplyr::summarise(x = median(t_med), y = median(total_Gt), .groups = "drop")

# SSP labels above each cloud (95th percentile of cumulative use); SSP2 and SSP3
# below their clouds (5th percentile), since other clouds sit right above them
ssp_lab_v2b <- mapped_df |>
  dplyr::group_by(ssp) |>
  dplyr::summarise(x = median(t_med), y_hi = quantile(total_Gt, 0.95), y_lo = quantile(total_Gt, 0.05), .groups = "drop") |>
  dplyr::mutate(
    below = as.character(ssp) %in% c("SSP2", "SSP3"),
    y = dplyr::if_else(below, y_lo - 0.04 * diff(X_LIM_MAP), y_hi + 0.04 * diff(X_LIM_MAP)),
    vj = dplyr::if_else(below, 1, 0)
  )

# Bottom axis: cumulative fossil CO2 (round values, placed at the warming they imply);
# top axis: that warming. The fixed-consumption line is labelled at the end of the
# right margin, clear of the contours
CO2_BREAKS_V2 <- seq(0, 3000, 250)
TEMP_FIT_LABEL <- paste0("Fit for ", FIG_END, " temperature\nincrease vs. 1850–1900")
p4v2_b_main <- ggplot(mapped_df, aes(x = t_med, y = total_Gt, colour = ssp)) +
  geom_vline(xintercept = paris_in, colour = "grey80", linewidth = 0.3) +
  geom_hline(data = VLINES_MAP, aes(yintercept = x), linetype = "dashed", colour = "grey55", linewidth = 0.3) +
  ggdensity::geom_hdr(
    aes(fill = ssp), colour = NA,
    probs = HDR_PROBS, method = ggdensity::method_kde(h = rev(MAP_BW)),
    xlim = T_LIM_V2, ylim = X_LIM_MAP
  ) +
  geom_point(data = map_median_v2, aes(x = x, y = y, fill = ssp), shape = 21, colour = "white", stroke = 0.4, size = 2) +
  geom_text(data = ssp_lab_v2b, aes(x = x, y = y, label = ssp, vjust = vj), hjust = 0.5, fontface = "bold", size = pb_annot_size("small", 7)) +
  annotate("text", x = T_LIM_V2[1], y = X_LIM_MAP[2], label = "b", fontface = "bold", hjust = -0.4, vjust = 1.3, size = pb_annot_size("small", 10), colour = "black") +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  scale_fill_manual(values = SSP_COLORS, guide = "none") +
  scale_alpha_manual(values = unname(HDR_ALPHA[c("66%", "33%")]), guide = "none") +
  scale_x_continuous(
    breaks = co2_fit$a + co2_fit$b * CO2_BREAKS_V2,
    labels = ifelse(CO2_BREAKS_V2 %% 500 == 0, scales::comma(CO2_BREAKS_V2), ""),
    sec.axis = dup_axis(breaks = T_BREAKS_V2, labels = NULL) # ticks only; its labels are on the margin above
  ) +
  annotate(
    "text", x = T_LIM_V2[2], y = X_LIM_MAP[2], hjust = 1.04, vjust = 1.3, colour = "grey30", size = pb_annot_size("small", 7),
    lineheight = 0.9, label = TEMP_FIT_LABEL
  ) +
  # Y: ticks every 1,000 Gt, labels every 2,000 Gt
  scale_y_continuous(
    breaks = scales::breaks_width(1000),
    labels = function(x) ifelse(round(x) %% 2000 == 0, scales::comma(x), "")
  ) +
  coord_cartesian(xlim = T_LIM_V2, ylim = X_LIM_MAP, expand = FALSE, clip = "off") +
  labs(x = paste0("Cumulative fossil CO₂ ", FIG_START, "–", FIG_END, " (Gt)"), y = paste0("Cumulative material use ", FIG_START, "–", FIG_END, " (Gt)")) +
  guides(y.sec = "axis") +
  theme_pb_small() +
  theme(axis.text.x.top = element_blank(), axis.title.x.top = element_blank(), axis.text.y.right = element_blank(), axis.ticks.length.x.top = grid::unit(-2, "pt"), axis.ticks.length.y.right = grid::unit(-2, "pt"), plot.margin = margin(t = 0, r = 0, b = 4, l = 4, unit = "pt"))

# Top margin: temperature density per SSP (each scaled to its own peak), Paris levels
p4v2_b_top <- ggplot(mapped_df, aes(x = t_med)) +
  geom_density(aes(y = after_stat(scaled), colour = ssp), fill = NA, linewidth = 0.4, adjust = 1.8, trim = TRUE) +
  geom_vline(xintercept = paris_in, linetype = "dashed", colour = "grey20", linewidth = 0.4) +
  annotate("text", x = paris_in, y = Inf, label = paste0(sprintf("%.1f", paris_in), "°C"), hjust = -0.15, vjust = 1, size = pb_annot_size("small", 7), colour = "grey20") +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  # warming labels of panel b's top ticks
  scale_x_continuous(breaks = T_BREAKS_V2, labels = paste0("+", sprintf("%.1f", T_BREAKS_V2), "°C")) +
  coord_cartesian(xlim = T_LIM_V2, ylim = c(0, 1.45), expand = FALSE, clip = "off") +
  labs(title = "Material use & Global Temperature") +
  theme_void() +
  theme(plot.title = theme_pb_small()$plot.title, axis.text.x = theme_pb_small()$axis.text, plot.margin = margin(t = 2, r = 0, b = 0, l = 4, unit = "pt"))

# Right margin: cumulative material use density (count-scaled, end drop lines);
# the fixed-2024-consumption line continues from the panel
p4v2_b_right <- ggplot(marg_b, aes(x = x, y = y, colour = ssp)) +
  geom_line(linewidth = 0.4) +
  geom_segment(data = marg_b_ends, aes(xend = x, yend = 0), linewidth = 0.4) +
  geom_vline(xintercept = VLINES_MAP$x, linetype = "dashed", colour = "grey55", linewidth = 0.3) +
  annotate("text", x = VLINES_MAP$x, y = Inf, label = sub(" consumption", "\nconsumption", VLINES_MAP$label), hjust = -0.06, vjust = 0.5, lineheight = 0.9, size = pb_annot_size("small", 7), colour = "grey35") +
  scale_colour_manual(values = SSP_COLORS, guide = "none") +
  coord_flip(xlim = X_LIM_MAP, ylim = c(0, NA), expand = FALSE, clip = "off") +
  theme_void() +
  theme(plot.margin = margin(t = 0, r = 40, b = 4, l = 0, unit = "pt")) # r: room for the fixed-consumption label

## Assemble and save (v2) -----------------------------------------------------------

fig4_v2 <- patchwork::wrap_plots(
  p4v2_a_top, patchwork::plot_spacer() + theme(plot.margin = margin(0, 0, 0, 0)), p4v2_b_top, patchwork::plot_spacer() + theme(plot.margin = margin(0, 0, 0, 0)),
  p4v2_a_main, p4v2_a_right, p4v2_b_main, p4v2_b_right,
  design = "ABCD\nEFGH",
  widths = grid::unit(c(BOX_CM, 0.8, BOX_CM, 0.8), "cm"), heights = grid::unit(c(1.2, BOX_CM), "cm")
)
ggsave("Figures/Fig5 - Climate.png", fig4_v2, units = "cm", dpi = 600, width = 17.4, height = 8.7, bg = "white")
ggsave("Figures/SVG/Fig5 - Climate.svg", fig4_v2, units = "cm", width = 17.4, height = 8.7, bg = "transparent")
group_svg_layers("Figures/SVG/Fig5 - Climate.svg")

# Save figure data, one file per panel (margins are densities of the same runs)
dir.create("Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(
  dplyr::bind_rows(
    scatter_df |> dplyr::mutate(layer = "mc_runs"),
    fit_line_b |> dplyr::mutate(layer = "regression_line")
  ),
  "Figures/RawData/fig5a.csv"
)
readr::write_csv(mapped_df, "Figures/RawData/fig5b.csv")


dir.create("Figures/Ext-Data-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)

print(comp_df |> dplyr::select(ssp, material, share) |> tidyr::pivot_wider(names_from = material, values_from = share))


# SI S08: cumulative material composition per SSP (objects still named s24) ------
# One panel per material group (columns), one bar per SSP (rows): pooled share
# of FIG_START-FIG_END cumulative use (= former panel c); whisker below each bar =
# 95% range (2.5th-97.5th percentile) of the per-run share within that SSP.
S24_BAR <- c(lo = -0.05, hi = 0.35) # bar extent around the row position (row units)
S24_WHISK_Y <- -0.2 # whisker offset below the row position
S24_CAP <- 0.07 # whisker end-cap half height

s24_df <- cum_mat |>
  dplyr::group_by(ssp, material) |>
  dplyr::summarise(q_lo = stats::quantile(share, 0.025), q_hi = stats::quantile(share, 0.975), .groups = "drop") |>
  dplyr::inner_join(comp_df |> dplyr::transmute(ssp = as.character(ssp), material = as.character(material), share), by = c("ssp", "material")) |>
  dplyr::mutate(
    y = match(ssp, rev(SSP_ORDER_INSET)), # SSP5 on top
    material = factor(material, levels = MAT_ORDER_INSET)
  )
s24_title <- tibble::tibble(material = factor(MAT_ORDER_INSET, levels = MAT_ORDER_INSET))

ggplot(s24_df) +
  geom_rect(aes(xmin = 0, xmax = share, ymin = y + S24_BAR[["lo"]], ymax = y + S24_BAR[["hi"]], fill = material), colour = "black", linewidth = 0.15) +
  geom_segment(aes(x = q_lo, xend = q_hi, y = y + S24_WHISK_Y, yend = y + S24_WHISK_Y), linewidth = 0.4) +
  geom_segment(aes(x = q_lo, xend = q_lo, y = y + S24_WHISK_Y - S24_CAP, yend = y + S24_WHISK_Y + S24_CAP), linewidth = 0.4) +
  geom_segment(aes(x = q_hi, xend = q_hi, y = y + S24_WHISK_Y - S24_CAP, yend = y + S24_WHISK_Y + S24_CAP), linewidth = 0.4) +
  geom_text(aes(x = share, y = y + (S24_BAR[["lo"]] + S24_BAR[["hi"]]) / 2, label = paste0(round(share * 100), "%")), hjust = -0.2, size = pb_annot_size("largeFont", 8)) +
  # direct label of the whiskers, once: below the bottom row's whisker in the first panel
  geom_text(
    data = s24_df |> dplyr::filter(y == 1, material == MAT_ORDER_INSET[1]),
    aes(x = (q_lo + q_hi) / 2, y = y + S24_WHISK_Y - S24_CAP - 0.05, label = "95% of runs"),
    vjust = 1, colour = "grey20", size = pb_annot_size("largeFont", 8)
  ) +
  # material name as the panel title, in its colour
  geom_text(data = s24_title, aes(x = 0, y = n_ssp_comp + 0.8, label = material, colour = material), hjust = 0, fontface = "bold", size = pb_annot_size("largeFont", 10)) +
  scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1), expand = expansion(mult = c(0, 0.3))) +
  scale_y_continuous(breaks = seq_len(n_ssp_comp), labels = rev(SSP_ORDER_INSET), limits = c(0.3, n_ssp_comp + 1), expand = c(0, 0)) + # 0.3: room for the whisker label
  facet_wrap(~material, nrow = 1, scales = "free_x") +
  coord_cartesian(clip = "off") +
  labs(x = paste0("Share of cumulative material use ", FIG_START, "–", FIG_END), y = NULL) +
  theme_pb_large() +
  theme(
    panel.border = element_blank(), panel.background = element_blank(), panel.grid = element_blank(),
    strip.text = element_blank(), strip.background = element_blank(),
    axis.line.x = element_line(colour = "black", linewidth = 0.3), axis.line.y = element_blank(), axis.ticks.y = element_blank(),
    axis.text.y = element_text(face = "bold", colour = unname(SSP_COLORS[rev(SSP_ORDER_INSET)])),
    panel.spacing.x = unit(5, "pt")
  )
ggsave("Figures/Supporting-Figures/S08_MaterialShare_SSP.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17, height = 6.5, bg = "white")
ggsave("Figures/SVG/Supporting-Figures/S08_MaterialShare_SSP.svg", ggplot2::last_plot(), units = "cm", width = 17, height = 6.5, bg = "transparent")
group_svg_layers("Figures/SVG/Supporting-Figures/S08_MaterialShare_SSP.svg")
readr::write_csv(s24_df |> dplyr::select(ssp, material, share, q_lo, q_hi), "Figures/Supporting-Figures/RawData/S08_MaterialShare_SSP.csv")
print(s24_df |> dplyr::select(ssp, material, share, q_lo, q_hi) |> dplyr::mutate(dplyr::across(c(share, q_lo, q_hi), \(v) round(100 * v, 1))) |> as.data.frame())

# Extended Data Figure 8: warming fit and Figure 5 panel b by material group (objects still named s39) ----
# 3 columns x 2 rows of square panels.
# a) ScenarioMIP scenarios: 2060 median warming vs. cumulative fossil CO2, with the
#    straight-line fit that gives every run its warming (Figure 5 - Climate -
#    PrepareData.R); points coloured by model, model names below the panel.
# b-e) one panel per material group, same design as Figure 5 panel b: cumulative
#    FIG_START-FIG_END use of the group (Y) vs. the run's cumulative fossil CO2
#    (bottom axis) and the 2060 median warming it implies (top axis; the whole run's,
#    same in every panel). Same 33%/66% HDR contours, median dot, top temperature
#    density and right use density as panel b. Y range free per group; X range shared
#    (panel b's, also panel a's). KDE use bandwidth: MAP_BW[1] scaled by the SD of the
#    group's cumulative use relative to the SD of the total (panel b).
S39_BOX_CM <- 4.1 # side of each main panel
S39_MARG_CM <- 0.5 # width of the right margin (use density)
S39_TOP_CM <- 1.1 # height of the top margin (temperature density)
S39_X_TITLE <- paste0("Cumulative fossil CO₂\n", FIG_START, "–", FIG_END, " (Gt)")

# Fixed GROWTH_START use per group: GROWTH_START annual use x N_YEARS
today_mat_Gt <- today_mat |>
  dplyr::transmute(material, x = mass_Mt * N_YEARS / 1e3, label = paste0("Fixed ", GROWTH_START, " consumption"))

s39_df <- cum_mat |>
  dplyr::select(run_id, ssp, material, cum_Gt) |>
  dplyr::inner_join(run_map, by = "run_id")
stopifnot(nrow(s39_df) == nrow(cum_mat))

## Panel a: scenarios and fit ---------------------------------------------------------
# X range = the CO2 range of the bottom axis of panels b-e; Y range with headroom
# for the fit label above the points
scen_s39 <- readr::read_csv("Parameters/Intermediate/Figure4_CO2Scenarios.csv", show_col_types = FALSE)
MODEL_COLS <- setNames(RColorBrewer::brewer.pal(8, "Dark2")[seq_along(unique(scen_s39$model))], sort(unique(scen_s39$model)))
CO2_LIM_S39 <- (T_LIM_V2 - co2_fit$a) / co2_fit$b
T_LIM_S39 <- c(1.4, 3.0)
stopifnot(min(scen_s39$t) > T_LIM_S39[1], max(scen_s39$t) < 2.6)
fit_label_s39 <- paste0(
  "T = ", sprintf("%.2f", co2_fit$a), " °C + ", sprintf("%.2f", co2_fit$b * 1e3), " °C\nper 1,000 Gt CO₂\nR² = ",
  sprintf("%.2f", co2_fit$r2), ", s.d. = ", sprintf("%.2f", co2_fit$resid_sd), " °C"
)

p_main_a <- ggplot(scen_s39, aes(x = cum_co2_Gt, y = t)) +
  geom_abline(intercept = co2_fit$a, slope = co2_fit$b, colour = "grey30", linewidth = 0.4) +
  geom_point(aes(colour = model), size = 1) +
  annotate(
    "text", x = CO2_LIM_S39[1] + 0.13 * diff(CO2_LIM_S39), y = T_LIM_S39[2], label = fit_label_s39, hjust = 0, vjust = 1.15,
    lineheight = 0.9, colour = "grey20", size = pb_annot_size("small", 7)
  ) +
  annotate("text", x = CO2_LIM_S39[1], y = T_LIM_S39[2], label = "a", fontface = "bold", hjust = -0.4, vjust = 1.3, size = pb_annot_size("small", 10), colour = "black") +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  scale_x_continuous(breaks = CO2_BREAKS_V2, labels = ifelse(CO2_BREAKS_V2 %% 500 == 0, scales::comma(CO2_BREAKS_V2), "")) +
  scale_y_continuous(breaks = seq(1.5, 3, 0.5), labels = sprintf("%.1f", seq(1.5, 3, 0.5))) +
  coord_cartesian(xlim = CO2_LIM_S39, ylim = T_LIM_S39, expand = FALSE, clip = "off") +
  labs(x = S39_X_TITLE, y = paste0("Median warming in ", FIG_END, " (°C)")) +
  theme_pb_small() +
  theme(plot.margin = margin(t = 0, r = 0, b = 4, l = 4, unit = "pt"))

# Top slot of panel a: title only
p_top_a <- ggplot() +
  labs(title = "ScenarioMIP scenarios") +
  theme_void() +
  theme(plot.title = theme_pb_small()$plot.title, plot.margin = margin(t = 2, r = 0, b = 0, l = 4, unit = "pt"))

# Below panel a: model names of panel a, in their colours (two-line name: half a row more)
legend_models <- tibble::tibble(model = names(MODEL_COLS)) |>
  dplyr::mutate(
    label = sub("GLOBIOM-", "GLOBIOM-\n", model),
    n_lines = stringr::str_count(label, "\n") + 1,
    y = -cumsum(dplyr::lag(1 + 0.6 * (n_lines - 1), default = 0)), # row of the first text line, top -> bottom
    y_text = y - 0.3 * (n_lines - 1)
  )
p_legend_s39 <- ggplot(legend_models) +
  geom_point(aes(x = 0, y = y, colour = model), size = 1) +
  geom_text(aes(x = 0.05, y = y_text, label = label), hjust = 0, lineheight = 0.9, colour = "grey20", size = pb_annot_size("small", 7)) +
  annotate("text", x = -0.02, y = 1.3, label = "Models (panel a)", hjust = 0, fontface = "bold", colour = "grey20", size = pb_annot_size("small", 7)) +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  coord_cartesian(xlim = c(-0.05, 1), ylim = c(-14.4, 1.8), expand = FALSE, clip = "off") + # slot = top margin + main panel of the second row
  theme_void() +
  theme(plot.margin = margin(t = 0, r = 0, b = 4, l = 4, unit = "pt"))

s39_blocks <- list(
  p_top_a, patchwork::plot_spacer() + theme(plot.margin = margin(0, 0, 0, 0)),
  p_main_a, patchwork::plot_spacer() + theme(plot.margin = margin(0, 0, 0, 0))
)

## Panels b-e: one per material group ---------------------------------------------------
for (i in seq_along(MAT_LEVELS)) {
  m <- MAT_LEVELS[i]
  df_m <- s39_df |> dplyr::filter(material == m)
  vline_m <- today_mat_Gt |> dplyr::filter(material == m)

  # Y range: round anchors around the runs and the fixed-use line; ticks every
  # step, numbers on every other tick
  y_breaks_m <- pretty(c(df_m$cum_Gt, vline_m$x), n = 6)
  y_lim_m <- range(y_breaks_m)
  bw_m <- c(MAP_BW[2], MAP_BW[1] * sd(df_m$cum_Gt) / sd(mapped_df$total_Gt)) # (°C, Gt)

  median_m <- df_m |>
    dplyr::group_by(ssp) |>
    dplyr::summarise(x = median(t_med), y = median(cum_Gt), .groups = "drop")

  # Contour key (panel b only): dot = median run, inner/outer circle = 33%/66%
  # contour, sizes in mm; below the clouds
  MM_X_M <- diff(T_LIM_V2) / (S39_BOX_CM * 10)
  MM_Y_M <- diff(y_lim_m) / (S39_BOX_CM * 10)
  KEY_X0_M <- T_LIM_V2[1] + 0.45 * diff(T_LIM_V2)
  KEY_Y0_M <- y_lim_m[1] + 0.11 * diff(y_lim_m)
  key_circles_m <- tibble::tibble(
    ring = rep(names(KEY_R), each = length(KEY_ANG)),
    x = KEY_X0_M + rep(KEY_R, each = length(KEY_ANG)) * MM_X_M * cos(KEY_ANG),
    y = KEY_Y0_M + rep(KEY_R, each = length(KEY_ANG)) * MM_Y_M * sin(KEY_ANG)
  )
  key_labels_m <- tibble::tibble(
    label = c("66% of runs", "33% of runs", "Median run"),
    x_from = c(KEY_R[["outer"]] * cos(pi / 4), KEY_R[["inner"]], 0.5),
    y_from = c(KEY_R[["outer"]] * sin(pi / 4), 0, -0.3),
    y_to = c(3, 0, -3)
  ) |>
    dplyr::mutate(
      x = KEY_X0_M + x_from * MM_X_M, y = KEY_Y0_M + y_from * MM_Y_M,
      xend = KEY_X0_M + 5 * MM_X_M, yend = KEY_Y0_M + y_to * MM_Y_M
    )

  p_main_m <- ggplot(df_m, aes(x = t_med, y = cum_Gt, colour = ssp)) +
    geom_vline(xintercept = paris_in, colour = "grey80", linewidth = 0.3) +
    geom_hline(data = vline_m, aes(yintercept = x), linetype = "dashed", colour = "grey55", linewidth = 0.3) +
    ggdensity::geom_hdr(
      aes(fill = ssp), colour = NA,
      probs = HDR_PROBS, method = ggdensity::method_kde(h = bw_m),
      xlim = T_LIM_V2, ylim = y_lim_m
    ) +
    geom_point(data = median_m, aes(x = x, y = y, fill = ssp), shape = 21, colour = "white", stroke = 0.4, size = 2) +
    # SSP labels and contour key in panel b only
    (if (i == 1) {
      list(
        geom_text(data = median_m, aes(x = x, y = y, label = ssp), hjust = -0.3, vjust = -0.5, fontface = "bold", size = pb_annot_size("small", 7)),
        geom_polygon(data = key_circles_m |> dplyr::filter(ring == "outer"), aes(x = x, y = y), inherit.aes = FALSE, fill = "grey30", colour = NA, alpha = HDR_ALPHA[["66%"]]),
        geom_polygon(data = key_circles_m |> dplyr::filter(ring == "inner"), aes(x = x, y = y), inherit.aes = FALSE, fill = "white", colour = NA),
        geom_polygon(data = key_circles_m |> dplyr::filter(ring == "inner"), aes(x = x, y = y), inherit.aes = FALSE, fill = "grey30", colour = NA, alpha = HDR_ALPHA[["33%"]]),
        annotate("point", x = KEY_X0_M, y = KEY_Y0_M, shape = 21, size = 2, fill = "grey30", colour = "white", stroke = 0.4),
        geom_segment(data = key_labels_m, aes(x = x, y = y, xend = xend, yend = yend), inherit.aes = FALSE, colour = "grey50", linewidth = 0.2),
        geom_text(data = key_labels_m, aes(x = xend, y = yend, label = label), inherit.aes = FALSE, hjust = -0.08, colour = "grey20", size = pb_annot_size("small", 7)),
        annotate("text", x = T_LIM_V2[2], y = y_lim_m[2], hjust = 1.04, vjust = 1.3, colour = "grey30", size = pb_annot_size("small", 7), lineheight = 0.9, label = TEMP_FIT_LABEL)
      )
    }) +
    annotate("text", x = T_LIM_V2[1], y = y_lim_m[2], label = letters[i + 1], fontface = "bold", hjust = -0.4, vjust = 1.3, size = pb_annot_size("small", 10), colour = "black") +
    # Fixed-consumption line labelled in the last panel only, below its right end
    (if (i == length(MAT_LEVELS)) {
      annotate("text", x = T_LIM_V2[2], y = vline_m$x, label = sub(" consumption", "\nconsumption", vline_m$label), hjust = 1.05, vjust = 1.25, lineheight = 0.9, size = pb_annot_size("small", 7), colour = "grey35")
    }) +
    scale_colour_manual(values = SSP_COLORS, guide = "none") +
    scale_fill_manual(values = SSP_COLORS, guide = "none") +
    scale_alpha_manual(values = unname(HDR_ALPHA[c("66%", "33%")]), guide = "none") +
    # Bottom axis: cumulative fossil CO2; top axis: ticks of the warming it implies
    # (labels on the margin above), as in Figure 5 panel b
    scale_x_continuous(
      breaks = co2_fit$a + co2_fit$b * CO2_BREAKS_V2,
      labels = ifelse(CO2_BREAKS_V2 %% 500 == 0, scales::comma(CO2_BREAKS_V2), ""),
      sec.axis = dup_axis(breaks = T_BREAKS_V2, labels = NULL)
    ) +
    scale_y_continuous(breaks = y_breaks_m, labels = ifelse(seq_along(y_breaks_m) %% 2 == 1, scales::comma(y_breaks_m), "")) +
    coord_cartesian(xlim = T_LIM_V2, ylim = y_lim_m, expand = FALSE, clip = "off") +
    # Y title on the left material panel of each row (b, d)
    labs(x = S39_X_TITLE, y = if (i %in% c(1, 3)) paste0("Cumulative use ", FIG_START, "–", FIG_END, " (Gt)") else NULL) +
    guides(y.sec = "axis") +
    theme_pb_small() +
    theme(axis.text.x.top = element_blank(), axis.title.x.top = element_blank(), axis.text.y.right = element_blank(), axis.ticks.length.x.top = grid::unit(-2, "pt"), axis.ticks.length.y.right = grid::unit(-2, "pt"), plot.margin = margin(t = 0, r = 0, b = 4, l = 4, unit = "pt"))

  # Top margin: temperature density per SSP and warming labels of the top ticks
  # (Figure 5 panel b's; a label on every other tick in these narrower panels),
  # with the material as title
  title_m <- theme_pb_small()$plot.title
  title_m$colour <- PALETTE_MATERIAL_GROUPS[[m]]
  p_top_m <- suppressMessages(
    p4v2_b_top +
      scale_x_continuous(breaks = T_BREAKS_V2, labels = ifelse(seq_along(T_BREAKS_V2) %% 2 == 1, paste0("+", sprintf("%.1f", T_BREAKS_V2), "°C"), "")) +
      labs(title = m) +
      theme(plot.title = title_m)
  )

  # Right margin: cumulative use density per SSP (count-scaled, truncated, end drop
  # lines); the fixed-consumption line continues from the panel
  marg_m_rows <- list()
  for (s in unique(df_m$ssp)) {
    vals <- df_m$cum_Gt[df_m$ssp == s]
    d <- stats::density(vals, from = min(vals), to = max(vals), n = 256)
    marg_m_rows[[s]] <- tibble::tibble(ssp = s, x = d$x, y = d$y * length(vals))
  }
  marg_m <- dplyr::bind_rows(marg_m_rows)

  p_right_m <- ggplot(marg_m, aes(x = x, y = y, colour = ssp)) +
    geom_line(linewidth = 0.4) +
    geom_segment(data = marg_m |> dplyr::group_by(ssp) |> dplyr::filter(x == min(x) | x == max(x)) |> dplyr::ungroup(), aes(xend = x, yend = 0), linewidth = 0.4) +
    geom_vline(xintercept = vline_m$x, linetype = "dashed", colour = "grey55", linewidth = 0.3) +
    scale_colour_manual(values = SSP_COLORS, guide = "none") +
    coord_flip(xlim = y_lim_m, ylim = c(0, NA), expand = FALSE, clip = "off") +
    theme_void() +
    theme(plot.margin = margin(t = 0, r = 0, b = 4, l = 0, unit = "pt"))

  s39_blocks <- c(s39_blocks, list(p_top_m, patchwork::plot_spacer() + theme(plot.margin = margin(0, 0, 0, 0)), p_main_m, p_right_m))
}
s39_blocks <- c(s39_blocks, list(p_legend_s39))

# One flat aligned grid (nested fixed-size patchworks overlap): per panel,
# top margin / spacer over main / right margin. Panel a top left with the model
# names below it; the four materials in a 2 x 2 grid at its right
# (a: A-D, b: E-H, c: I-L, d: M-P, e: Q-T, model names: U)
fig_s39 <- patchwork::wrap_plots(
  s39_blocks,
  design = "ABEFIJ\nCDGHKL\nU#MNQR\nU#OPST",
  widths = grid::unit(rep(c(S39_BOX_CM, S39_MARG_CM), 3), "cm"),
  heights = grid::unit(rep(c(S39_TOP_CM, S39_BOX_CM), 2), "cm")
)
ggsave("Figures/Ext-Data-Figures/ExtFig08_Climate_ByMaterial.png", fig_s39, units = "cm", dpi = 600, width = 18, height = 15, bg = "white")
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig08_Climate_ByMaterial.svg", fig_s39, units = "cm", width = 18, height = 15, bg = "transparent")
group_svg_layers("Figures/SVG/Ext-Data-Figures/ExtFig08_Climate_ByMaterial.svg")
readr::write_csv(scen_s39, "Figures/Ext-Data-Figures/RawData/ExtFig08_scenarios.csv")
readr::write_csv(s39_df, "Figures/Ext-Data-Figures/RawData/ExtFig08_runs.csv")
readr::write_csv(today_mat_Gt, "Figures/Ext-Data-Figures/RawData/ExtFig08_fixed_use.csv")

cat("  Saved: Figures/Fig5 - Climate.png, Supporting-Figures/S08_MaterialShare_SSP.png, ExtFig08_Climate_ByMaterial.png (+ SVG)\n")
cat("=== Figure 5 done ===\n")

# EoF
