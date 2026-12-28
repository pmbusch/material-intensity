## =============================================================================
## Figure 5 - Alt1.R  -> Figures/Ext-Data-Figures/ExtFig09_LeversByGDPGrowth.png
##                       + Figures/Simulation/GDPElasticity.png
## (main Figure 5 = "Figure 5 - Drivers.R")
## ExtFig09: a = variable importance, b-e = 2060 per-capita use by GDP growth and
## favourable / unfavourable levers. Also saves the deprecated Fig5_Jitter.png.
## Panel a comes from "Figure 5 - Sensitivity.R" (sourced first).
##
## Panel c, one row per term, each row split in two halves:
##   top    bar = the term's median contribution, stacked as a cascade (each bar
##          starts where the previous one ends); Total row = median total growth
##   bottom the term's distribution across runs, drawn downward, shifted to the
##          bar's start so its median line falls on the bar's end
##   colour: adds to growth (median > 0) vs reduces growth (median < 0)
##   Unit: contribution to the 2024-2060 annual growth rate of total material
##   consumption, in % per year (terms add up to the total growth rate).
## GDPElasticity.png: GDP elasticity of material growth per material group
## (dashed line at 1; not in the SI, objects named s22).
## =============================================================================

source("Scripts/05-Figures/Figure 5 - Sensitivity.R", encoding = "UTF-8")

cat("\n=== Figure 5 - Alt1 ===\n\n")

dec <- read_csv("Parameters/Intermediate/Figure5_Alt1_Decomposition.csv", show_col_types = FALSE)
s22 <- read_csv("Parameters/Intermediate/FigureGDPElasticity.csv", show_col_types = FALSE)

TERM_ORDER <- c(
  "Population", "GDP per capita", "Biomass per GDP", "Fossil fuels per GDP",
  "Metal stock per GDP", "Metal lifetime retirement rate", "Metal stock growth", "Fe ore grade", "Non-Fe ore grade",
  "Ferrous recycling", "Non-ferrous recycling",
  "Mineral stock per GDP", "Mineral lifetime retirement rate", "Mineral stock growth",
  "Mineral downcycling rate", "Mineral absorption caps"
)
# Row labels: the material is named once in its group header (GROUP_HEADER), not on every row
TERM_LABELS <- c(
  "Population" = "Population",
  "GDP per capita" = "GDP per capita",
  "Biomass per GDP" = "Material intensity",
  "Fossil fuels per GDP" = "Material intensity",
  "Metal stock per GDP" = "Stock intensity",
  "Mineral stock per GDP" = "Stock intensity",
  "Metal lifetime retirement rate" = "Lifetime retirement rate",
  "Mineral lifetime retirement rate" = "Lifetime retirement rate",
  "Metal stock growth" = "Stock growth",
  "Mineral stock growth" = "Stock growth",
  "Ferrous recycling" = "Ferrous recycling",
  "Non-ferrous recycling" = "Non-ferrous recycling",
  "Mineral downcycling rate" = "Downcycling rate",
  "Mineral absorption caps" = "Absorption caps",
  "Fe ore grade" = "Ferrous ore grade",
  "Non-Fe ore grade" = "Non-ferrous ore grade",
  "Total" = "Total growth"
)
# Term -> group (row label colour, group header, black separator lines)
TERM_GROUP <- c(
  "Population" = "drivers", "GDP per capita" = "drivers",
  "Biomass per GDP" = "Biomass", "Fossil fuels per GDP" = "Fossil fuels",
  "Metal stock per GDP" = "Metal ores", "Metal lifetime retirement rate" = "Metal ores", "Metal stock growth" = "Metal ores",
  "Ferrous recycling" = "Metal ores", "Non-ferrous recycling" = "Metal ores",
  "Fe ore grade" = "Metal ores", "Non-Fe ore grade" = "Metal ores",
  "Mineral stock per GDP" = "Non-metallic minerals", "Mineral lifetime retirement rate" = "Non-metallic minerals",
  "Mineral stock growth" = "Non-metallic minerals", "Mineral downcycling rate" = "Non-metallic minerals",
  "Mineral absorption caps" = "Non-metallic minerals",
  "Total" = "total"
)
GROUP_HEADER <- c(
  "drivers" = "2024 → 2060", "Biomass" = "Biomass", "Fossil fuels" = "Fossil fuels",
  "Metal ores" = "Metal ores", "Non-metallic minerals" = "Non-metallic minerals"
)
GROUP_COLS <- c(
  "drivers" = "grey15", "total" = "grey15",
  PALETTE_MATERIAL_GROUPS[c("Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals")]
)
SIGN_COLS <- c("adds" = "#B2182B", "reduces" = "#1B7837", "total" = "grey25", "zero" = "grey45") # zero: value labels that round to 0.00%
DENS_ALPHA <- 0.75 # density fill opacity
HALF <- 0.45 # half-row height: bar above the row line, density below it
HEADER_GAP <- 0.8 # vertical slot above each group holding its header


# Panel c -- median cascade (top half) + inverted distributions (bottom half) ------

# Rows top -> bottom (y decreasing): each group opens with a header slot (black
# separator line on its top edge, except the first group), then one unit per
# row; Total last, after a half-row gap and a separator
cursor <- 0
row_y <- c()
header_y <- c()
sep_y <- c()
for (i in seq_along(TERM_ORDER)) {
  g <- TERM_GROUP[[TERM_ORDER[i]]]
  if (i == 1 || g != TERM_GROUP[[TERM_ORDER[i - 1]]]) {
    if (i > 1) sep_y <- c(sep_y, cursor)
    header_y[g] <- cursor - HEADER_GAP / 2
    cursor <- cursor - HEADER_GAP
  }
  row_y[TERM_ORDER[i]] <- cursor - 0.5
  cursor <- cursor - 1
}
sep_y <- c(sep_y, cursor)
row_y["Total"] <- cursor - 0.75
Y_LIM_C <- c(row_y[["Total"]] - HALF - 0.1, 0.1)

# Left-margin labels (drawn as text, so each can carry its group's colour)
lab_c <- dplyr::bind_rows(
  tibble::tibble(
    y = row_y, label = TERM_LABELS[names(row_y)], col = GROUP_COLS[TERM_GROUP[names(row_y)]],
    face = dplyr::if_else(names(row_y) == "Total", "bold", "plain")
  ),
  tibble::tibble(y = header_y, label = GROUP_HEADER[names(header_y)], col = GROUP_COLS[names(header_y)], face = "bold")
)

casc <- dec |>
  dplyr::group_by(term) |>
  dplyr::summarise(med = stats::median(pct_yr), .groups = "drop") |>
  dplyr::filter(term != "Total") |>
  dplyr::mutate(term = factor(term, levels = TERM_ORDER)) |>
  dplyr::arrange(term) |>
  dplyr::mutate(end = cumsum(med), start = dplyr::lag(end, default = 0), term = as.character(term), sign = dplyr::if_else(med >= 0, "adds", "reduces"))
casc <- dplyr::bind_rows(
  casc,
  tibble::tibble(term = "Total", med = stats::median(dec$pct_yr[dec$term == "Total"])) |> dplyr::mutate(start = 0, end = med, sign = "total")
) |>
  dplyr::mutate(y = row_y[term], next_y = dplyr::lead(y))
cat(sprintf("  Cascade of term medians ends at %+.2f %%/yr; median total growth %+.2f %%/yr\n", casc$end[casc$term == TERM_ORDER[length(TERM_ORDER)]], casc$med[casc$term == "Total"]))

# Densities across runs, shifted by the bar's start (median -> bar end), drawn
# downward. Each curve is split at zero contribution (x = bar start): runs where
# the term adds growth (right) vs reduces it (left), sharing the boundary point.
dens_rows <- list()
for (tm in casc$term) {
  v <- dec$pct_yr[dec$term == tm]
  d <- stats::density(v, n = 256)
  cr <- casc[casc$term == tm, ]
  dd <- tibble::tibble(x = cr$start + d$x, depth = d$y / max(d$y) * (HALF - 0.03))
  if (cr$start > min(dd$x) && cr$start < max(dd$x)) {
    dd <- dplyr::bind_rows(dd, tibble::tibble(x = cr$start, depth = stats::approx(dd$x, dd$depth, xout = cr$start)$y)) |> dplyr::arrange(x)
  }
  dens_rows[[tm]] <- dplyr::bind_rows(
    dd |> dplyr::filter(x <= cr$start) |> dplyr::mutate(sign = "reduces"),
    dd |> dplyr::filter(x >= cr$start) |> dplyr::mutate(sign = "adds")
  ) |>
    dplyr::mutate(term = tm, y0 = cr$y - 0.02, grp = paste(term, sign))
}
dens <- dplyr::bind_rows(dens_rows)

# v2 alternative to the densities: full range (min-max line) + interquartile box,
# shifted by the bar's start like the densities
rng <- dec |>
  dplyr::group_by(term) |>
  dplyr::summarise(mn = min(pct_yr), q25 = stats::quantile(pct_yr, 0.25), q75 = stats::quantile(pct_yr, 0.75), mx = max(pct_yr), .groups = "drop") |>
  dplyr::inner_join(casc |> dplyr::select(term, start, y), by = "term") |>
  dplyr::inner_join(casc |> dplyr::select(term, end), by = "term") |> # end = start + median
  dplyr::mutate(dplyr::across(c(mn, q25, q75, mx), \(v) start + v), y_mid = y - HALF / 2)

# Shared x range (both versions), padded right for the value labels
X_RNG_C <- range(c(0, dens$x, rng$mn, rng$mx, casc$start, casc$end))
X_LIM_C <- X_RNG_C + c(-0.03, 0.12) * diff(X_RNG_C)

# Fig5_Jitter (deprecated, was SI S26): every run's contribution as a jittered point, shifted by the bar's start
jit_b <- dec |>
  dplyr::inner_join(casc |> dplyr::select(term, start, y), by = "term") |>
  dplyr::mutate(
    x = start + pct_yr, y_mid = y - HALF / 2,
    pt_col = dplyr::if_else(pct_yr >= 0, unname(SIGN_COLS["adds"]), "black") # red: run adds to growth, black: reduces it
  )

# Panel c, all versions: v1 = densities, v2 = range + IQR box (main Figure 5), jit = jittered runs (Fig5_Jitter, deprecated)
p_c_ver <- list()
for (ver in c("v1", "v2", "jit")) {
  p <- ggplot() +
    geom_vline(xintercept = 0, linewidth = 0.35, colour = "grey20") +
    geom_hline(yintercept = row_y, colour = "grey85", linewidth = 0.2) +
    geom_hline(yintercept = sep_y, colour = "black", linewidth = 0.3) +
    # cascade connectors: each bar's end is the next bar's start
    geom_segment(
      data = casc |> dplyr::filter(!term %in% c(TERM_ORDER[length(TERM_ORDER)], "Total")),
      aes(x = end, xend = end, y = y, yend = next_y + HALF), colour = "grey60", linewidth = 0.25, linetype = "dashed"
    )
  if (ver == "v1") {
    # bottom half: distribution across runs (inverted)
    p <- p +
      geom_ribbon(data = dens, aes(x = x, ymin = y0 - depth, ymax = y0, fill = sign, group = grp), alpha = DENS_ALPHA, colour = NA) +
      geom_line(data = dens, aes(x = x, y = y0 - depth, colour = sign, group = grp), linewidth = 0.3)
  } else if (ver == "jit") {
    # bottom half: every run as a point (alpha 0.3), jittered vertically only, + median line (= bar end)
    p <- p +
      geom_point(
        data = jit_b, aes(x = x, y = y_mid), position = position_jitter(width = 0, height = HALF * 0.3, seed = 1),
        size = 0.4, alpha = 0.3, colour = jit_b$pt_col, shape = 16
      ) +
      geom_segment(data = rng, aes(x = end, xend = end, y = y_mid - HALF * 0.4, yend = y_mid + HALF * 0.4), colour = "black", linewidth = 0.4)
  } else {
    # bottom half: min-max line + 25-75% box, neutral grey so the bars stay the focus
    p <- p +
      geom_segment(data = rng, aes(x = mn, xend = mx, y = y_mid, yend = y_mid), colour = "grey45", linewidth = 0.3) +
      geom_rect(data = rng, aes(xmin = q25, xmax = q75, ymin = y_mid - HALF * 0.25, ymax = y_mid + HALF * 0.25), fill = "grey75", colour = "grey35", linewidth = 0.15) +
      # median line through the box (= bar end)
      geom_segment(data = rng, aes(x = end, xend = end, y = y_mid - HALF * 0.25, yend = y_mid + HALF * 0.25), colour = "black", linewidth = 0.4)
  }
  p_c_ver[[ver]] <- p +
    # top half: median contribution bar
    geom_rect(data = casc, aes(xmin = pmin(start, end), xmax = pmax(start, end), ymin = y + 0.02, ymax = y + HALF, fill = sign), colour = "black", linewidth = 0.15) +
    # median line at the bar end (top half only; none on the distribution)
    geom_segment(data = casc, aes(x = end, xend = end, y = y + 0.02, yend = y + HALF), colour = "black", linewidth = 0.4) +
    geom_text(data = casc, aes(x = pmax(start, end), y = y + HALF / 2, label = sprintf("%+.2f%%", med), colour = sign), hjust = -0.2, size = pb_annot_size("largeFont", 6.5), fontface = "bold") +
    # row labels and group headers, left of the panel, in their group colour
    geom_text(
      data = lab_c, aes(x = X_LIM_C[1] - 0.015 * diff(X_LIM_C), y = y, label = label),
      colour = lab_c$col, fontface = lab_c$face, size = pb_annot_size("largeFont", 6.5), hjust = 1
    ) +
    scale_fill_manual(values = SIGN_COLS, guide = "none") +
    scale_colour_manual(values = SIGN_COLS, guide = "none") +
    scale_y_continuous(breaks = NULL) +
    scale_x_continuous(labels = function(x) sprintf("%+.0f%%", x)) +
    coord_cartesian(xlim = X_LIM_C, ylim = Y_LIM_C, expand = FALSE, clip = "off") +
    labs(title = "Drivers of material growth", x = "Contribution to growth, 2024-2060 (%/yr)", y = NULL) +
    theme_pb_large() +
    theme(
      axis.ticks.y = element_blank(),
      panel.grid = element_blank(),
      plot.margin = margin(t = 4, r = 8, b = 4, l = 100, unit = "pt"), # l: room for the row labels
      plot.tag.location = "panel",
      plot.tag.position = c(0.95, 0.975) # top-right, inset from the panel border
    )
}


# Panel c, v2 -- low vs high GDP growth, each split into favourable / unfavourable runs
# One facet per material, two rows per facet (GDP growth >2%/yr top, <2%/yr bottom;
# total GDP annual growth 2024-2060). In each row: densities of FORECAST_END
# primary consumption per capita (t/cap; filled below the 2024 level and above
# the 2024 level grown +2%/yr) for that row's runs in the bottom vs
# top p of an "unfavourable" score (across ALL runs, then filtered by row; p from
# the quartile, widened until each density has >= MIN_N_DENS runs) = mean
# percentile rank of:
#   biomass: M/G (consumption per GDP, kg/$)
#   fossil fuels: primary energy per GDP (coal + oil + gas x net calorific value, MJ/$; as in Figure 3)
#   metals:   S/G (stock per GDP), low Fe ore grade, low non-Fe ore grade, low recycling
#   minerals: S/G, low downcycling
# Material colour ("Low") = favourable quartile, dark shade ("High") = unfavourable.
# Each curve is labelled with its group's medians (key in the facet strip): M/G
# (biomass, fossil); S/G, Fe / non-Fe ore grade and recycling (metals); S/G and
# downcycling (minerals).

GDP_SPLIT <- 0.02 # total GDP annual growth splitting the two rows
SSP_ROWS <- c("<2%" = 0, ">2%" = 1.15) # row baselines (name kept: row key used below)
ROW_H <- 0.75 # tallest curve per facet, in row units
PANEL_C_MM <- 74 # approx. rendered panel width (label clamping)
LABEL_LINE_U <- 0.23 # approx. height of one 8 pt label line, in y units
Y_TOP_V2 <- c("Biomass" = 2.4, "Fossil fuels" = 2.4, "Metal ores" = 3.0, "Non-metallic minerals" = 3.0) # panel top: headroom for the 2-3 line labels of the bottom pair
CHAR_MM <- 1.5 # approx. width of one 8 pt bold character
# Favourable = material colour, unfavourable = dark shade (as dens_pal "High")
pal_v2 <- dens_pal
pal_v2[paste(MAT_LEVELS, "Low")] <- unname(PALETTE_MATERIAL_GROUPS[MAT_LEVELS])

q_df <- density_df |>
  dplyr::filter(material %in% MAT_LEVELS) |>
  dplyr::inner_join(scatter_df |> dplyr::select(run_id, gdp_cagr), by = "run_id") |>
  dplyr::mutate(
    ssp = dplyr::if_else(gdp_cagr < GDP_SPLIT, "<2%", ">2%"),
    # biomass: kg/$; fossil fuels: `metric` = MJ/$ (PrepareData); metals / minerals: stock kg/$
    intensity = dplyr::if_else(material == "Biomass", mg, metric)
  ) |>
  # Score across ALL runs of the material (global), so both GDP rows share the
  # same favourable / unfavourable condition; rows only filter
  dplyr::group_by(material) |>
  dplyr::mutate(
    score = dplyr::case_when(
      material == "Metal ores" ~ (dplyr::percent_rank(intensity) + (1 - dplyr::percent_rank(grade_ore_fe)) +
        (1 - dplyr::percent_rank(grade_ore_nonfe)) + (1 - dplyr::percent_rank(rate))) / 4,
      material == "Non-metallic minerals" ~ (dplyr::percent_rank(intensity) + (1 - dplyr::percent_rank(rate))) / 2,
      TRUE ~ dplyr::percent_rank(intensity)
    )
  ) |>
  dplyr::ungroup()

# Global group bounds per material, set separately for each group:
#   Low  = score <= its p_low-quantile   (favourable: low M/G or S/G, ...)
#   High = score >= its (1 - p_high)-quantile
# Each p starts at the quartile (0.25) and widens in 0.01 steps (max 0.5) only
# until that group's density in every GDP row holds >= MIN_N_DENS runs -- so a
# group with enough runs keeps the quartile bound.
MIN_N_DENS <- 70
q_bounds <- tibble::tibble(material = MAT_LEVELS, p_low = NA_real_, p_high = NA_real_, lo = NA_real_, hi = NA_real_)
for (j in seq_along(MAT_LEVELS)) {
  sc <- q_df$score[q_df$material == MAT_LEVELS[j]]
  rw <- q_df$ssp[q_df$material == MAT_LEVELS[j]]
  for (p_high in seq(0.25, 0.5, by = 0.01)) {
    hi <- stats::quantile(sc, 1 - p_high, names = FALSE)
    n_high <- min(sapply(names(SSP_ROWS), \(r) sum(sc >= hi & rw == r)))
    if (n_high >= MIN_N_DENS) break
  }
  # Low may widen past the median, up to where the High group starts (no overlap)
  for (p_low in seq(0.25, 1 - p_high - 0.01, by = 0.01)) {
    lo <- stats::quantile(sc, p_low, names = FALSE)
    n_low <- min(sapply(names(SSP_ROWS), \(r) sum(sc <= lo & rw == r)))
    if (n_low >= MIN_N_DENS) break
  }
  if (min(n_low, n_high) < MIN_N_DENS) warning("Panel c: ", MAT_LEVELS[j], " has only ", min(n_low, n_high), " runs in its smallest density at the widest non-overlapping bounds")
  q_bounds$p_low[j] <- p_low
  q_bounds$p_high[j] <- p_high
  q_bounds$lo[j] <- lo
  q_bounds$hi[j] <- hi
}
cat("  v2 panel c global group bounds (Low = bottom p_low, High = top p_high of the score):\n")
print(as.data.frame(q_bounds |> dplyr::select(material, p_low, p_high)))

q_df <- q_df |>
  dplyr::left_join(q_bounds, by = "material") |>
  dplyr::mutate(q = dplyr::case_when(score <= lo ~ "Low", score >= hi ~ "High", TRUE ~ NA_character_)) |>
  dplyr::filter(!is.na(q))
cat("  v2 panel c runs per density (material x GDP-growth row x favourable Low / unfavourable High):\n")
print(as.data.frame(tidyr::pivot_wider(dplyr::count(q_df, material, ssp, q), names_from = q, values_from = n)))
cat(sprintf(
  "  GDP growth 2024-%d across runs: median %.2f %%/yr; runs <2%%: %d, >2%%: %d\n", FORECAST_END,
  100 * stats::median(scatter_df$gdp_cagr), sum(scatter_df$gdp_cagr < GDP_SPLIT), sum(scatter_df$gdp_cagr >= GDP_SPLIT)
))

# Densities of FORECAST_END primary consumption per capita (t/cap) per material x
# row x group, each row scaled to its own tallest curve
dens_q_rows <- list()
for (m in MAT_LEVELS) {
  for (s in names(SSP_ROWS)) {
    for (g in c("Low", "High")) {
      if (sum(q_df$material == m & q_df$ssp == s & q_df$q == g) < 2) next # fewer than 2 runs: no curve (warned above)
      d <- stats::density(q_df$percap_t[q_df$material == m & q_df$ssp == s & q_df$q == g], n = 512)
      dens_q_rows[[paste(m, s, g)]] <- tibble::tibble(material = m, ssp = s, q = g, x = d$x, dens = d$y)
    }
  }
}
dens_q <- dplyr::bind_rows(dens_q_rows) |>
  dplyr::group_by(material, ssp) |>
  dplyr::mutate(h = dens / max(dens) * ROW_H) |>
  dplyr::ungroup() |>
  dplyr::mutate(base = unname(SSP_ROWS[ssp]), col = unname(pal_v2[paste(material, q)]), material = factor(material, levels = MAT_LEVELS))

# Group medians: intensity rounded to 1 significant digit (2 when that would make
# the Low and High labels of the same row identical); ore grades and recovery
# rates as % (2 significant digits)
# (global group medians: the condition itself, identical in both GDP rows)
q_val <- q_df |>
  dplyr::group_by(material, q) |>
  dplyr::summarise(
    v = stats::median(intensity),
    g_fe = stats::median(grade_ore_fe),
    g_nfe = stats::median(grade_ore_nonfe),
    r = stats::median(rate),
    .groups = "drop"
  ) |>
  dplyr::group_by(material) |>
  dplyr::mutate(
    v_round = if (dplyr::n_distinct(signif(v, 1)) < dplyr::n()) signif(v, 2) else signif(v, 1),
    v_txt = paste0(
      format(v_round, drop0trailing = TRUE, trim = TRUE, scientific = FALSE),
      dplyr::case_when(material == "Fossil fuels" ~ " MJ/$", material == "Biomass" ~ " kg/$", TRUE ~ " kg stock/$")
    ),
    # one line per lever (metals: 3 lines, minerals: 2)
    label = dplyr::case_when(
      material == "Metal ores" ~ paste0(v_txt, "\n", signif(100 * g_fe, 2), "% Fe & ", signif(100 * g_nfe, 2), "% Non-Fe (ore grade)\n", signif(100 * r, 2), "% recycling rate"),
      material == "Non-metallic minerals" ~ paste0(v_txt, "\n", signif(100 * r, 2), "% downcycling rate"),
      TRUE ~ v_txt
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(material = factor(material, levels = MAT_LEVELS))

# Labels just above each curve's peak: the curve further left in its row
# right-aligned on its peak, the other left-aligned on its peak (never cross);
# shifted inward where the estimated text width would leave the panel.
# GDP-growth labels left of each row
q_lab <- dens_q |>
  dplyr::group_by(material, ssp, q, col, base) |>
  dplyr::slice_max(h, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::left_join(q_val |> dplyr::select(material, q, label), by = c("material", "q")) |>
  # x range of the panel: the curves and the +2%/yr reference line
  dplyr::left_join(
    dens_q |>
      dplyr::group_by(material) |>
      dplyr::summarise(x_min = min(x), x_max = max(x), .groups = "drop") |>
      dplyr::left_join(density_lines |> dplyr::transmute(material, v2 = v0 * (1 + GROWTH_REF)^(FORECAST_END - 2024L)), by = "material") |>
      dplyr::mutate(x_max = pmax(x_max, v2)) |>
      dplyr::select(-v2),
    by = "material"
  ) |>
  dplyr::mutate(
    n_lines = lengths(strsplit(label, "\n")),
    w = sapply(strsplit(label, "\n"), \(s) max(nchar(s))) * CHAR_MM / PANEL_C_MM * (x_max - x_min) # width of the longest line, data units
  ) |>
  dplyr::group_by(material, ssp) |>
  dplyr::mutate(
    left = x == min(x),
    hj = dplyr::if_else(left, 1, 0),
    x_lab = dplyr::if_else(left, pmax(x, x_min + w), pmin(x, x_max - w)),
    # if the right label would start before the left label's end (+ a 2-character
    # gap), the left label moves above the right label (LABEL_LINE_U y units per text line)
    stagger = any(!left & x_lab < max(x_lab[left]) + 2 * CHAR_MM / PANEL_C_MM * (x_max - x_min)),
    h_row = max(h),
    n_other = max(n_lines[!left])
  ) |>
  dplyr::ungroup() |>
  # right end of each row's curves (metal ores: the "<2%" row's label starts there)
  dplyr::left_join(
    dens_q |> dplyr::filter(h > 0.03) |> dplyr::group_by(material, ssp) |> dplyr::summarise(x_end = max(x), .groups = "drop"),
    by = c("material", "ssp")
  ) |>
  dplyr::mutate(
    metal = material == "Metal ores",
    # staggered labels (minerals) and metal ores: left-aligned text
    hj = dplyr::if_else(stagger | metal, 0, hj),
    x_lab = dplyr::case_when(
      metal & q == "High" ~ pmin(x_end + 0.02 * (x_max - x_min), x_max - w),
      stagger | metal ~ pmin(x, x_max - w),
      TRUE ~ x_lab
    ),
    # staggered: both labels just above the row's tallest curve, the left curve's on top;
    # metal ores: favourable label above the ">2%" row, unfavourable label right of the "<2%" curves
    y_lab = dplyr::case_when(
      metal & q == "High" ~ base + 0.08,
      metal ~ base + h_row + 0.04,
      left & stagger ~ base + h_row + 0.06 + n_other * LABEL_LINE_U,
      stagger ~ base + h_row + 0.03,
      TRUE ~ base + h + 0.03
    )
  ) |>
  # labels on the upper row only (same condition in both rows); metal ores: one label per row
  dplyr::filter((!metal & ssp == ">2%") | (metal & q == "Low" & ssp == ">2%") | (metal & q == "High" & ssp == "<2%"))

# Reference lines, labelled above every panel: 2024 per-capita level (median across
# runs) held flat (0%/yr) or grown +2%/yr to FORECAST_END
dens_vlines_pc <- density_lines |>
  dplyr::filter(material %in% MAT_LEVELS) |>
  dplyr::transmute(material, v0, v2 = v0 * (1 + GROWTH_REF)^(FORECAST_END - 2024L))
REF_LAB <- c("0%/yr material (per capita) growth",paste0("+", GROWTH_REF * 100, "%/yr"))
row_lab <- tibble::tibble(ssp = names(SSP_ROWS)) |>
  dplyr::mutate(base = unname(SSP_ROWS[ssp]), label = paste0("GDP\n", ssp))
# Panel letters b-e, one per material (top-left corner inside the box)
V2_TAG <- stats::setNames(letters[2:5], MAT_LEVELS)

# One panel per material (2 x 2), each with its own x-axis title
p_d_list <- list()
for (m in MAT_LEVELS) {
  dens_m <- dens_q |> dplyr::filter(material == m)
  REF_X <- c(dens_vlines_pc$v0[dens_vlines_pc$material == m], dens_vlines_pc$v2[dens_vlines_pc$material == m])
  p_d_list[[m]] <- ggplot(dens_m, aes(x = x)) +
    geom_hline(data = row_lab, aes(yintercept = base), colour = "grey80", linewidth = 0.2) +
    # fill under each curve: light below 0%/yr, dark above +2%/yr
    geom_ribbon(data = dens_m |> dplyr::filter(x <= REF_X[1]), aes(ymin = base, ymax = base + h, fill = col, group = interaction(ssp, q)), alpha = 0.3) +
    geom_ribbon(data = dens_m |> dplyr::filter(x >= REF_X[2]), aes(ymin = base, ymax = base + h, fill = col, group = interaction(ssp, q)), alpha = 0.75) +
    geom_vline(xintercept = REF_X, linetype = "dashed", colour = "grey40", linewidth = 0.35) +
    # growth-line labels above the panel, each starting at its line (ending at it when the line is in the
    # right half of the panel, so the text stays inside): +2% on the first text line, 0% on the second (it is long)
    annotate("text", x = REF_X, y = Inf, label = REF_LAB, hjust = as.numeric(REF_X > mean(range(c(dens_m$x, REF_X)))), vjust = c(-1.9, -0.5), colour = "grey40", size = pb_annot_size("largeFont", 8)) +
    geom_line(aes(y = base + h, colour = col, group = interaction(ssp, q)), linewidth = 0.5) +
    geom_text(data = q_lab |> dplyr::filter(material == m), aes(x = x_lab, y = y_lab, label = label, colour = col, hjust = hj), vjust = 0, lineheight = 0.9, fontface = "bold", size = pb_annot_size("largeFont", 6)) +
    geom_text(data = row_lab, aes(x = -Inf, y = base + 0.4, label = label), colour = "grey20", hjust = 1.15, lineheight = 0.9, fontface = "bold", size = pb_annot_size("largeFont", 6.5)) +
    annotate("text", x = -Inf, y = Inf, label = V2_TAG[[m]], hjust = -0.5, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
    scale_colour_identity() +
    scale_fill_identity() +
    scale_x_continuous(labels = scales::label_number(drop0trailing = TRUE)) +
    scale_y_continuous(limits = c(0, Y_TOP_V2[[m]]), expand = c(0, 0)) + # headroom for the group labels
    coord_cartesian(clip = "off") +
    labs(title = m, x = paste0("Material use per capita, ", FORECAST_END, " (t/cap)"), y = NULL) +
    theme_pb_large() +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.title = element_text(hjust = 0.5, colour = unname(PALETTE_MATERIAL_GROUPS[m]), margin = margin(b = 26, unit = "pt")), # b: room for the two growth-line labels
      plot.margin = margin(t = 4, r = 4, b = 4, l = 30, unit = "pt") # l: room for the GDP row labels
    )
}
# Row heights follow each pair's y range (+ ~1.4 units of title / axis overhead), so one y unit is the same height in all four
p_d_v2 <- patchwork::wrap_plots(p_d_list, ncol = 2, heights = c(Y_TOP_V2[["Biomass"]] + 1.4, Y_TOP_V2[["Metal ores"]] + 1.4))


# Assemble and save: panel a full width (panel b moved to Figure 4) ------------------

# Runs per dominant SSP (of N_RUNS)
cat("  Runs per dominant SSP:\n")
print(table(scatter_df$ssp))

# v2: panel a = variable importance, panels b-e = densities of per-capita material
# growth by GDP growth (2 x 2). Tags: "a" drawn inside panel a's box (top-left, in
# the space p_a reserves for it); b-e drawn inside each density panel.
p_a_tagged <- p_a +
  annotate("text", x = 0, y = Inf, label = "a", hjust = -0.4, vjust = 1.3, fontface = "bold", size = pb_annot_size("largeFont", 11))
fig5_v2 <- patchwork::wrap_plots(
  patchwork::wrap_elements(full = p_a_tagged), patchwork::wrap_elements(full = p_d_v2),
  ncol = 1, heights = c(0.75, 1.6)
)
ggsave("Figures/Ext-Data-Figures/ExtFig09_LeversByGDPGrowth.png", fig5_v2, units = "cm", dpi = 600, width = 18, height = 18)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig09_LeversByGDPGrowth.svg", fig5_v2, units = "cm", width = 18, height = 18)
group_svg_layers("Figures/SVG/Ext-Data-Figures/ExtFig09_LeversByGDPGrowth.svg")
cat("  Saved: Figures/Ext-Data-Figures/ExtFig09_LeversByGDPGrowth.png (+ SVG)\n")
# Figure data, panels b-e: density curves as drawn (h = row-scaled height) and the reference lines
readr::write_csv(dens_q |> dplyr::select(material, gdp_growth = ssp, group = q, percap_t = x, density = dens, h), "Figures/Ext-Data-Figures/RawData/ExtFig09_densities.csv")
readr::write_csv(dens_vlines_pc, "Figures/Ext-Data-Figures/RawData/ExtFig09_reference_lines.csv")


# Fig5_Jitter (deprecated, was SI S26) -- panel b's distributions as jittered runs (alpha 0.3) ------
# Same as main Figure 5, except the range + IQR box under each bar of panel b is
# replaced by every run's contribution (p_c_ver$jit); panels a and c unchanged.

fig_s26 <- patchwork::wrap_elements(full = p_a_tagged) / (p_c_ver$jit + patchwork::wrap_elements(full = p_d_v2) + patchwork::plot_layout(widths = c(0.9, 1.1))) +
  patchwork::plot_layout(heights = c(0.75, 1.6)) +
  patchwork::plot_annotation(tag_levels = list(c("", "b", ""))) &
  theme(plot.tag = element_text(face = "bold"))
ggsave("Figures/99-Deprecated/Supporting-Figures/Fig5_Jitter.png", fig_s26, units = "cm", dpi = 600, width = 18, height = 18)
ggsave("Figures/SVG/99-Deprecated/Supporting-Figures/Fig5_Jitter.svg", fig_s26, units = "cm", width = 18, height = 18)
# group_svg_layers() skipped here: one SVG node per run x term (~200k at 10,000 runs) makes the regrouping take >1 h
cat("  Saved: Figures/99-Deprecated/Supporting-Figures/Fig5_Jitter.png\n")
readr::write_csv(dec, "Figures/99-Deprecated/Supporting-Figures/RawData/Fig5_Jitter_RunContributions.csv") # panels a, c as in fig5a / fig5c-f


# GDPElasticity.png (not in the SI) -- GDP elasticity per material group -----------

S22_ORDER <- c("Biomass", "Fossil fuels", "Metal ores Fe", "Metal ores NonFe", "Non-metallic minerals", "Total")
S22_COLS <- c(
  "Biomass" = PALETTE_MATERIAL_GROUPS[["Biomass"]], "Fossil fuels" = PALETTE_MATERIAL_GROUPS[["Fossil fuels"]],
  "Metal ores Fe" = PALETTE_MATERIALS[["Ferrous ores"]], "Metal ores NonFe" = PALETTE_MATERIALS[["Non-ferrous ores"]],
  "Non-metallic minerals" = PALETTE_MATERIAL_GROUPS[["Non-metallic minerals"]], "Total" = "black"
)
pb_set_geom_defaults("small")
ggplot(s22 |> dplyr::mutate(group = factor(group, levels = rev(S22_ORDER))), aes(x = elasticity, y = group, colour = group)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40", linewidth = 0.35) +
  geom_point(size = 2) +
  geom_text(aes(label = sprintf("%.2f", elasticity)), vjust = -0.9, size = pb_annot_size("small", 7), show.legend = FALSE) +
  scale_colour_manual(values = S22_COLS, guide = "none") +
  labs(title = "GDP elasticity of material growth, 2024-2060", x = "% material growth per 1% GDP growth", y = NULL) +
  theme_pb_small()
ggsave("Figures/Simulation/GDPElasticity.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 8.7, height = 8.7)
ggsave("Figures/SVG/Simulation/GDPElasticity.svg", ggplot2::last_plot(), units = "cm", width = 8.7, height = 8.7)
cat("  Saved: Figures/Simulation/GDPElasticity.png\n")
readr::write_csv(s22, "Figures/Simulation/RawData/GDPElasticity.csv")

cat("=== Figure 5 - Alt1 done ===\n")

# EoF
