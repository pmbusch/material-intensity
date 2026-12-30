## =============================================================================
## Figure 3 - Region.R  -> Figures/Ext-Data-Figures/ExtFig03_DriversByRegion.png
## Drivers of material growth by region: the 16-term decomposition of Figure 3
## merged into 13 rows (biomass 1, fossil fuels 1, metal ores 5, non-metallic
## minerals 4; same cascade + range / IQR box), one panel per region (2 x 4),
## each on the region's own population, GDP per capita and primary consumption
## (cascade ends on the region's own mean total growth, 2024-2060).
## Bars = mean contribution across runs; box = P25-P75; whisker = min-max;
## black line = median; diamond = historical contribution, 1970-2024.
## Shared x range across the 8 panels.
## Reads Parameters/Intermediate/Figure5_Region_Decomposition.csv
## ("Figure 3 - Region - PrepareData.R") and Figure5_Historical_Region.csv
## ("Figure 3 - Historical - PrepareData.R"); writes the PNG / SVG and
## Figures/Ext-Data-Figures/RawData/ExtFig03_DriversByRegion.csv.
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

pb_set_geom_defaults("largeFont")

cat("=== Figure 3 - Region ===\n\n")

dec_reg <- read_csv("Parameters/Intermediate/Figure5_Region_Decomposition.csv", show_col_types = FALSE)
hist_reg <- read_csv("Parameters/Intermediate/Figure5_Historical_Region.csv", show_col_types = FALSE)
HIST_FILL <- "#E0A030" # historical diamonds (as Figure 3)

# Region order: North America, Europe & Russia, Oceania, East Asia (top row);
# Latin America, Middle East & North Africa, South Asia, Sub-Saharan Africa (bottom row)
REGION_ORDER <- c(
  "North America", "Europe & Russia", "Oceania", "East Asia",
  "Latin America", "Middle East & North Africa", "South Asia", "Sub-Saharan Africa"
)
REGION_TITLE <- stats::setNames(REGION_ORDER, REGION_ORDER)
REGION_TITLE["Middle East & North Africa"] <- "Middle East &\nNorth Africa"
REGION_TITLE["Sub-Saharan Africa"] <- "Sub-Saharan\nAfrica"

# Rows as drawn: the 16 terms of the decomposition merged (summed per run, and for the
# historical diamonds) into biomass (1 row), fossil fuels (1 row), metal ores (5 rows:
# the two recycling terms and the two ore-grade terms merged) and non-metallic minerals
# (4 rows: absorption caps merged into the downcycling row)
TERM_MERGE <- c(
  "Population" = "Population", "GDP per capita" = "GDP per capita",
  "Biomass per GDP" = "Biomass", "Fossil fuels per GDP" = "Fossil fuels",
  "Metal stock per GDP" = "Metal stock per GDP", "Metal lifetime retirement rate" = "Metal lifetime retirement rate",
  "Metal stock growth" = "Metal stock growth",
  "Ferrous recycling" = "Metal recycling", "Non-ferrous recycling" = "Metal recycling",
  "Fe ore grade" = "Metal ore grade", "Non-Fe ore grade" = "Metal ore grade",
  "Mineral stock per GDP" = "Mineral stock per GDP", "Mineral lifetime retirement rate" = "Mineral lifetime retirement rate",
  "Mineral stock growth" = "Mineral stock growth",
  "Mineral downcycling rate" = "Mineral downcycling rate", "Mineral absorption caps" = "Mineral downcycling rate",
  "Total" = "Total"
)
stopifnot(all(dec_reg$term %in% names(TERM_MERGE)), all(hist_reg$term %in% names(TERM_MERGE)))
dec_reg <- dec_reg |>
  dplyr::mutate(term = unname(TERM_MERGE[term])) |>
  dplyr::group_by(run_id, region, term) |>
  dplyr::summarise(pct_yr = sum(pct_yr), .groups = "drop")
hist_reg <- hist_reg |>
  dplyr::mutate(term = unname(TERM_MERGE[term])) |>
  dplyr::group_by(region, term) |>
  dplyr::summarise(hist = sum(hist), .groups = "drop")

TERM_ORDER <- c(
  "Population", "GDP per capita", "Biomass", "Fossil fuels",
  "Metal stock per GDP", "Metal lifetime retirement rate", "Metal stock growth", "Metal recycling", "Metal ore grade",
  "Mineral stock per GDP", "Mineral lifetime retirement rate", "Mineral stock growth", "Mineral downcycling rate"
)
TERM_LABELS <- c(
  "Population" = "Population",
  "GDP per capita" = "GDP per capita",
  "Biomass" = "Biomass",
  "Fossil fuels" = "Fossil fuels",
  "Metal stock per GDP" = "Stock intensity",
  "Mineral stock per GDP" = "Stock intensity",
  "Metal lifetime retirement rate" = "Lifetime retirement rate",
  "Mineral lifetime retirement rate" = "Lifetime retirement rate",
  "Metal stock growth" = "Stock growth",
  "Mineral stock growth" = "Stock growth",
  "Metal recycling" = "Recycling",
  "Mineral downcycling rate" = "Downcycling",
  "Metal ore grade" = "Ore grade",
  "Total" = "Total growth"
)
# Biomass and fossil fuels share one section (one row each, in the material's colour)
TERM_GROUP <- c(
  "Population" = "drivers", "GDP per capita" = "drivers",
  "Biomass" = "flows", "Fossil fuels" = "flows",
  "Metal stock per GDP" = "Metal ores", "Metal lifetime retirement rate" = "Metal ores", "Metal stock growth" = "Metal ores",
  "Metal recycling" = "Metal ores", "Metal ore grade" = "Metal ores",
  "Mineral stock per GDP" = "Non-metallic minerals", "Mineral lifetime retirement rate" = "Non-metallic minerals",
  "Mineral stock growth" = "Non-metallic minerals", "Mineral downcycling rate" = "Non-metallic minerals",
  "Total" = "total"
)
GROUP_HEADER <- c(
  "drivers" = "2024 → 2060", "flows" = "Material intensity",
  "Metal ores" = "Metal ores", "Non-metallic minerals" = "Non-metallic minerals"
)
GROUP_COLS <- c(
  "drivers" = "grey15", "total" = "grey15", "flows" = "grey15",
  PALETTE_MATERIAL_GROUPS[c("Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals")]
)
SIGN_COLS <- c("adds" = "#B2182B", "reduces" = "#1B7837", "total" = "grey25")
HALF <- 0.45 # half-row height: bar above the row line, box below it
HEADER_GAP <- 0.8 # vertical slot above each group holding its header
ROW_CM <- 0.33 # cm per y unit (as Figure 3)


# Row positions (identical in every panel) ------------------------------------------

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
Y_LIM <- c(row_y[["Total"]] - HALF - 0.1, 0.1)

lab_rows <- dplyr::bind_rows(
  tibble::tibble(
    y = row_y, label = TERM_LABELS[names(row_y)],
    col = dplyr::if_else(names(row_y) %in% c("Biomass", "Fossil fuels"), unname(PALETTE_MATERIAL_GROUPS[names(row_y)]), unname(GROUP_COLS[TERM_GROUP[names(row_y)]])),
    face = dplyr::if_else(names(row_y) == "Total", "bold", "plain")
  ),
  tibble::tibble(y = header_y, label = GROUP_HEADER[names(header_y)], col = GROUP_COLS[names(header_y)], face = "bold")
)


# Cascade (mean bars) and run distribution per region ---------------------------------
# `med` holds the MEAN contribution, so each cascade ends on its Total (as Figure 3)

casc_reg <- dec_reg |>
  dplyr::filter(term != "Total") |>
  dplyr::group_by(region, term) |>
  dplyr::summarise(med = mean(pct_yr), .groups = "drop") |>
  dplyr::mutate(term = factor(term, levels = TERM_ORDER)) |>
  dplyr::arrange(region, term) |>
  dplyr::group_by(region) |>
  dplyr::mutate(end = cumsum(med), start = dplyr::lag(end, default = 0)) |>
  dplyr::ungroup() |>
  dplyr::mutate(term = as.character(term), sign = dplyr::if_else(med >= 0, "adds", "reduces"))
casc_reg <- dplyr::bind_rows(
  casc_reg,
  dec_reg |>
    dplyr::filter(term == "Total") |>
    dplyr::group_by(region, term) |>
    dplyr::summarise(med = mean(pct_yr), .groups = "drop") |>
    dplyr::mutate(start = 0, end = med, sign = "total")
) |>
  dplyr::mutate(y = row_y[term]) |>
  dplyr::arrange(region, -y) |>
  dplyr::group_by(region) |>
  dplyr::mutate(next_y = dplyr::lead(y)) |>
  dplyr::ungroup()

rng_reg <- dec_reg |>
  dplyr::group_by(region, term) |>
  dplyr::summarise(mn = min(pct_yr), q25 = stats::quantile(pct_yr, 0.25), md = stats::median(pct_yr), q75 = stats::quantile(pct_yr, 0.75), mx = max(pct_yr), .groups = "drop") |>
  dplyr::inner_join(casc_reg |> dplyr::select(region, term, start, end, y), by = c("region", "term")) |>
  dplyr::mutate(dplyr::across(c(mn, q25, md, q75, mx), \(v) start + v), y_mid = y - HALF / 2)

# Shared x range: whole % limits covering every bar and box; right side padded for
# the value labels; whiskers clamped to the window
X_LIM <- c(
  floor(min(c(0, casc_reg$start, casc_reg$end, rng_reg$q25))),
  ceiling(max(c(casc_reg$start, casc_reg$end, rng_reg$q75)))
)
X_LIM[2] <- ceiling(X_LIM[2] + 0.25 * diff(X_LIM))
rng_reg <- rng_reg |> dplyr::mutate(mn = pmax(mn, X_LIM[1]), mx = pmin(mx, X_LIM[2]))
cat(sprintf("  Shared x range: %+.0f%% to %+.0f%% per year\n", X_LIM[1], X_LIM[2]))

# Historical diamonds (1970-2024), shifted to the bar's start like the box; diamonds
# outside the x window are not drawn
hist_reg <- hist_reg |>
  dplyr::inner_join(casc_reg |> dplyr::select(region, term, start, y), by = c("region", "term")) |>
  dplyr::mutate(x = start + hist, y_mid = y - HALF / 2)
if (any(hist_reg$x < X_LIM[1] | hist_reg$x > X_LIM[2])) {
  cat("  Historical diamonds outside the x window, not drawn:\n")
  print(as.data.frame(hist_reg |> dplyr::filter(x < X_LIM[1] | x > X_LIM[2]) |> dplyr::transmute(region, term, hist = round(hist, 2))))
}
hist_reg_plot <- hist_reg |> dplyr::filter(x >= X_LIM[1], x <= X_LIM[2])


# Panels ------------------------------------------------------------------------------

box_u <- abs(Y_LIM[1]) + Y_LIM[2]
TAG_INSET <- 0.75
p_reg <- list()
for (i in seq_along(REGION_ORDER)) {
  r <- REGION_ORDER[i]
  casc_r <- casc_reg |> dplyr::filter(region == r)
  rng_r <- rng_reg |> dplyr::filter(region == r)
  first_col <- i %in% c(1, 5)

  p <- ggplot() +
    geom_vline(xintercept = 0, linewidth = 0.35, colour = "grey20") +
    geom_hline(yintercept = row_y, colour = "grey85", linewidth = 0.2) +
    geom_hline(yintercept = sep_y, colour = "black", linewidth = 0.3) +
    # cascade connectors: each bar's end is the next bar's start
    geom_segment(
      data = casc_r |> dplyr::filter(!term %in% c(TERM_ORDER[length(TERM_ORDER)], "Total")),
      aes(x = end, xend = end, y = y, yend = next_y + HALF), colour = "grey60", linewidth = 0.25, linetype = "dashed"
    ) +
    # bottom half: min-max line + 25-75% box, median line
    geom_segment(data = rng_r, aes(x = mn, xend = mx, y = y_mid, yend = y_mid), colour = "grey45", linewidth = 0.3) +
    geom_rect(data = rng_r, aes(xmin = q25, xmax = q75, ymin = y_mid - HALF * 0.25, ymax = y_mid + HALF * 0.25), fill = "grey75", colour = "grey35", linewidth = 0.15) +
    geom_segment(data = rng_r, aes(x = md, xend = md, y = y_mid - HALF * 0.25, yend = y_mid + HALF * 0.25), colour = "black", linewidth = 0.4) +
    # historical contribution, 1970-2024
    geom_point(data = hist_reg_plot |> dplyr::filter(region == r), aes(x = x, y = y_mid), shape = 23, size = 1.3, stroke = 0.3, fill = HIST_FILL, colour = "black") +
    # top half: mean contribution bar
    geom_rect(data = casc_r, aes(xmin = pmin(start, end), xmax = pmax(start, end), ymin = y + 0.02, ymax = y + HALF, fill = sign), colour = "black", linewidth = 0.15) +
    geom_segment(data = casc_r, aes(x = end, xend = end, y = y + 0.02, yend = y + HALF), colour = "black", linewidth = 0.4) +
    geom_text(data = casc_r, aes(x = pmax(start, end), y = y + HALF / 2, label = sprintf("%+.2f%%", med), colour = sign), hjust = -0.15, size = pb_annot_size("largeFont", 8), fontface = "bold") +
    scale_fill_manual(values = SIGN_COLS, guide = "none") +
    scale_colour_manual(values = SIGN_COLS, guide = "none") +
    scale_y_continuous(breaks = NULL) +
    # ticks every 1 %/yr, labels every 4 (narrow panels)
    scale_x_continuous(breaks = seq(X_LIM[1], X_LIM[2]), labels = function(x) ifelse(x %% 4 == 0, sprintf("%+.0f%%", x), "")) +
    coord_cartesian(xlim = X_LIM, ylim = Y_LIM, expand = FALSE, clip = "off") +
    labs(
      title = REGION_TITLE[[r]], tag = letters[i], y = NULL,
      x = if (i > 4) "Contribution to growth (%/yr)" else NULL
    ) +
    theme_pb_large() +
    theme(
      axis.ticks.y = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(colour = unname(PALETTE_REGIONS[r]), lineheight = 0.9),
      plot.margin = margin(t = 4, r = 8, b = 4, l = if (first_col) 95 else 6, unit = "pt"), # l: row labels, first column only
      plot.tag.location = "panel",
      plot.tag.position = c(0.92, 1 - TAG_INSET / box_u)
    )

  # Row labels and group headers left of the first column only (same rows in every panel)
  if (first_col) {
    p <- p +
      geom_text(
        data = lab_rows, aes(x = X_LIM[1] - 0.03 * diff(X_LIM), y = y, label = label),
        colour = lab_rows$col, fontface = lab_rows$face, size = pb_annot_size("largeFont", 8), hjust = 1
      )
  }
  # Direct label of the historical diamonds, once: just above East Asia's
  # total-growth diamond (upper half of the row, right of the bar's value label)
  if (r == "East Asia") {
    p <- p +
      geom_text(
        data = hist_reg_plot |> dplyr::filter(region == r, term == "Total"),
        aes(x = x + 1.1, y = y + HALF / 2, label = "1970-2024"),
        colour = HIST_FILL, fontface = "bold", size = pb_annot_size("largeFont", 8), hjust = 0.5
      )
  }
  p_reg[[r]] <- p
}


# Assemble and save -------------------------------------------------------------------

# Row heights: box units + title / tick overhead (bottom row: two-line titles + x-axis title)
h_r1 <- box_u + 4
h_r2 <- box_u + 7
FIG_H_CM <- round(ROW_CM * (h_r1 + h_r2), 1)
# axis_titles = "collect_x": the 4 identical bottom-row x titles merged into one
fig_reg <- patchwork::wrap_plots(p_reg, ncol = 4, heights = c(h_r1, h_r2)) +
  patchwork::plot_layout(axis_titles = "collect_x") &
  theme(plot.tag = element_text(face = "bold"))
ggsave("Figures/Ext-Data-Figures/ExtFig03_DriversByRegion.png", fig_reg, units = "cm", dpi = 600, width = 18, height = FIG_H_CM)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig03_DriversByRegion.svg", fig_reg, units = "cm", width = 18, height = FIG_H_CM)
group_svg_layers("Figures/SVG/Ext-Data-Figures/ExtFig03_DriversByRegion.svg")
cat(sprintf("  Saved: Figures/Ext-Data-Figures/ExtFig03_DriversByRegion.png (18 x %.1f cm)\n", FIG_H_CM))

# Figure data: mean contribution (bar), cascade start / end, run distribution
# (min, p25, median, p75, max) shifted to the bar's start as drawn
dir.create("Figures/Ext-Data-Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(
  casc_reg |>
    dplyr::select(region, term, mean_pct_yr = med, cascade_start = start, cascade_end = end) |>
    dplyr::left_join(rng_reg |> dplyr::select(region, term, min = mn, p25 = q25, median = md, p75 = q75, max = mx), by = c("region", "term")) |>
    dplyr::left_join(hist_reg |> dplyr::select(region, term, historical_1970_2024_pct_yr = hist), by = c("region", "term")),
  "Figures/Ext-Data-Figures/RawData/ExtFig03_DriversByRegion.csv"
)
cat("  Saved: Figures/Ext-Data-Figures/RawData/ExtFig03_DriversByRegion.csv\n")

cat("=== Figure 3 - Region done ===\n")

# EoF
