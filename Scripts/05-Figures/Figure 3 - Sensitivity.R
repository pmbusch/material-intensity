## =============================================================================
## Figure 3 - Sensitivity.R  -> sourced by "Figure 3 - Alt1.R" (ExtFig05); no figure saved here
##                              (main Figure 3 = "Figure 3 - Decomposition.R")
## Loads the data cached by "Figure 3 - Sensitivity - PrepareData.R" and builds
## panel a of ExtFig05. Growth outcome: TOTAL material consumption CAGR,
## 2024-FORECAST_END (2060).
##
## a) Parameter importance (SHAP, LightGBM surrogate of growth rate) stacked
##    by growth-rate bin (<0%, 0-1%, 1-2%, >2%) -- horizontal stacked bars,
##    direct-labelled via a colour-matched text legend in the white space above
##    and between the bars; a thin vertical line joins a label to its segment
##    where the label does not sit only over (under) it.
## Also passed on to "Figure 3 - Alt1.R": scatter_df, density_df, density_lines,
## MAT_LEVELS, GROWTH_REF, dens_pal.
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

pb_set_geom_defaults("largeFont")

cat("=== Figure 3 - Sensitivity ===\n\n")


# STEP 1: Load prepared data -------------------------------------------------------

cat("STEP 1: Load prepared data\n")

plot_df_a <- read_csv("Parameters/Intermediate/Figure5_GrowthImportance.csv", show_col_types = FALSE)
scatter_df <- read_csv("Parameters/Intermediate/Figure5_Scatter.csv", show_col_types = FALSE)
density_df <- read_csv("Parameters/Intermediate/Figure5_Densities.csv", show_col_types = FALSE)
density_lines <- read_csv("Parameters/Intermediate/Figure5_DensityLines.csv", show_col_types = FALSE)

label_order_a <- plot_df_a |> distinct(display_label, stack_order) |> arrange(stack_order) |> pull(display_label)
plot_df_a <- plot_df_a |>
  mutate(
    display_label = factor(display_label, levels = label_order_a),
    growth_bin = factor(growth_bin, levels = c("<0%", "0-1%", "1-2%", ">2%"))
  )
fill_vals_a <- plot_df_a |> distinct(display_label, fill_hex) |> tibble::deframe()


# STEP 2: Panel a -- growth-rate SHAP importance, stacked bars by growth bin -------
# Legend label X = that parameter's own stacked-segment centre, averaged
# across the 4 growth bins (a parameter's segment width varies bin to bin,
# so this is only an approximate "where this colour tends to sit," not any
# one bar's exact geometry) -- two alternating label heights (not a grid)
# keep neighbouring labels from overlapping, in white space reserved above
# the bars equal to exactly one bar's height.

cat("STEP 2: Panel a\n")

# Stack render order: position_stack()'s DEFAULT places the fill factor's
# FIRST level farthest from the origin (x = 0) and its LAST level closest to
# it. display_label_factor's levels are rev(all_labels_ordered) -- level 1 =
# "Other", level last = most-important param -- so "Other" renders farthest
# from x = 0 and the most-important param renders CLOSEST to it. Matching
# that here means accumulating from the HIGHEST stack_order down (descending),
# not ascending -- ascending was the bug that put every label on the wrong
# side of its actual segment.
stack_pos_a <- plot_df_a |>
  dplyr::arrange(growth_bin, dplyr::desc(stack_order)) |>
  dplyr::group_by(growth_bin) |>
  dplyr::mutate(
    cum_right = cumsum(pct),
    cum_left = dplyr::lag(cum_right, default = 0),
    mid_x = (cum_right + cum_left) / 2
  ) |>
  dplyr::ungroup()

seg_pos_a <- stack_pos_a |>
  dplyr::group_by(display_label, fill_hex, stack_order) |>
  dplyr::summarise(x = mean(mid_x), .groups = "drop") |>
  dplyr::arrange(x)

# Legend Y sits ABOVE the tallest bar's rendered top edge (bar width 0.85 ->
# half-width 0.425, so the ">2%" bar's own top edge is at 4.425) -- both
# alternating rows must clear that, or a label lands ON the bar instead of
# in the reserved white space above it.
BAR_WIDTH_A <- 0.55 # bar thickness; the white gaps between bars also hold legend labels

# Label slots: two rows above the top bar, then the white gaps between bars.
# Each slot is paired with an adjacent bar; a label placed there is centred on
# its OWN segment in that bar (not its cross-bin average), so it sits directly
# over/under the segment it names. Greedy placement, most important label
# first: each takes the first (slot, bar) candidate where its estimated text
# extent (pct units, ~2% per character at 6.5 pt bold) does not overlap a label
# already placed in that slot; if none is free, the candidate with the least overlap.
# Only the growth bins that have runs are drawn (the y scale drops the empty ones)
BINS_A <- levels(droplevels(plot_df_a$growth_bin)) # bottom to top
N_BIN_A <- length(BINS_A)
TOP_Y_A <- c(N_BIN_A + BAR_WIDTH_A / 2 + 0.25, N_BIN_A + BAR_WIDTH_A / 2 + 0.52)
SLOT_CAND_A <- tibble::tibble(
  y = c(TOP_Y_A[1], TOP_Y_A[2], rep(rev(seq_len(N_BIN_A - 1)) + 0.5, each = 2)),
  bin = c(BINS_A[N_BIN_A], BINS_A[N_BIN_A], as.vector(rbind(rev(BINS_A)[-N_BIN_A], rev(BINS_A)[-1])))
)
CHAR_PCT_A <- 2.0
GAP_PCT_A <- 1 # minimum gap between neighbouring labels in a slot
legend_df_a <- seg_pos_a |>
  dplyr::left_join(plot_df_a |> dplyr::group_by(display_label) |> dplyr::summarise(imp = sum(pct), .groups = "drop"), by = "display_label") |>
  dplyr::mutate(half_w = nchar(as.character(display_label)) * CHAR_PCT_A / 2, y = NA_real_) |>
  dplyr::arrange(dplyr::desc(imp))
# Manual placement (x in %, y = label slot), set for the current results: each label
# over or under its own segment. These positions are taken first; a label not
# listed is placed around them. lead_x / lead_bin: x of a thin vertical leader line
# from the label to its own segment in the bar lead_bin (NA: the label sits only
# over or under its segment, no line needed)
LABEL_OVERRIDE_A <- tibble::tribble(
  ~display_label, ~x_ovr, ~y_ovr, ~lead_x, ~lead_bin,
  "Population", 5.5, TOP_Y_A[1], 2, "1-2%",
  "M/G: Crops", 34.5, TOP_Y_A[1], NA, NA,
  "Lifetime Residential", 55, TOP_Y_A[1], 52.8, "1-2%",
  "S/G: Infrastructure minerals", 80.5, TOP_Y_A[1], 73.1, "1-2%",
  "Other", 96.5, TOP_Y_A[1], NA, NA,
  "S/G: Buildings minerals", 49.5, TOP_Y_A[2], 44, "1-2%",
  "Lifetime Non-residential", 73, TOP_Y_A[2], 67.3, "1-2%",
  "GDP per capita", 10.5, 2.5, NA, NA,
  "M/G: Coal", 58, 2.5, 58.9, "1-2%",
  "Recovered waste to aggregate %", 78, 2.5, 76.9, "1-2%",
  "M/G: Grazed biomass", 61, 1.5, 56, "0-1%"
)
legend_df_a <- legend_df_a |>
  dplyr::mutate(display_label_chr = as.character(display_label)) |>
  dplyr::left_join(LABEL_OVERRIDE_A, by = c("display_label_chr" = "display_label"))
placed_a <- dplyr::bind_rows(
  tibble::tibble(y = TOP_Y_A[2], lo = -Inf, hi = 4), # top row starts after the "a" tag
  legend_df_a |> dplyr::filter(!is.na(x_ovr)) |> dplyr::transmute(y = y_ovr, lo = x_ovr - half_w, hi = x_ovr + half_w)
)
for (i in which(is.na(legend_df_a$x_ovr))) {
  lbl <- legend_df_a$display_label[i]
  hw <- legend_df_a$half_w[i]
  best_k <- NA_integer_
  best_ov <- Inf
  best_x <- NA_real_
  for (k in seq_len(nrow(SLOT_CAND_A))) {
    x_k <- stack_pos_a$mid_x[stack_pos_a$display_label == lbl & stack_pos_a$growth_bin == SLOT_CAND_A$bin[k]]
    if (length(x_k) == 0) x_k <- legend_df_a$x[i] # no runs in that growth bin: the label's mean position
    x_k <- min(max(x_k, hw), 100 - hw) # keep within 0-100%
    in_slot <- placed_a[placed_a$y == SLOT_CAND_A$y[k], ]
    ov <- sum(pmax(0, pmin(in_slot$hi, x_k + hw) - pmax(in_slot$lo, x_k - hw) + GAP_PCT_A))
    if (ov < best_ov) {
      best_ov <- ov
      best_k <- k
      best_x <- x_k
    }
    if (ov == 0) break
  }
  legend_df_a$x[i] <- best_x
  legend_df_a$y[i] <- SLOT_CAND_A$y[best_k]
  placed_a <- dplyr::bind_rows(placed_a, tibble::tibble(y = SLOT_CAND_A$y[best_k], lo = best_x - hw, hi = best_x + hw))
}

legend_df_a <- legend_df_a |>
  dplyr::mutate(x = dplyr::coalesce(x_ovr, x), y = dplyr::coalesce(y_ovr, y)) |>
  dplyr::select(-display_label_chr, -x_ovr, -y_ovr)

# Leader lines: from the label's edge to the edge of the bar lead_bin, at lead_x
# (checked to fall inside the label's own segment of that bar)
LAB_HALF_A <- 0.11 # half height of a label, in y units
leader_df_a <- legend_df_a |>
  dplyr::filter(!is.na(lead_x)) |>
  dplyr::mutate(
    bar_y = match(lead_bin, BINS_A),
    y_from = dplyr::if_else(y > bar_y, y - LAB_HALF_A, y + LAB_HALF_A),
    y_to = dplyr::if_else(y > bar_y, bar_y + BAR_WIDTH_A / 2, bar_y - BAR_WIDTH_A / 2)
  ) |>
  dplyr::left_join(
    stack_pos_a |> dplyr::transmute(display_label, lead_bin = as.character(growth_bin), cum_left, cum_right),
    by = c("display_label", "lead_bin")
  )
stopifnot(all(leader_df_a$lead_x > leader_df_a$cum_left & leader_df_a$lead_x < leader_df_a$cum_right))

# In-bar value labels: every segment >= 3% of ITS OWN bin's total (each of
# the 4 bars judged independently, unlike the legend's cross-bin average
# position) gets its literal share printed at its own segment's centre,
# black/white chosen per-segment by WCAG relative luminance for contrast
# against that segment's own fill colour.
inbar_df_a <- stack_pos_a |> dplyr::filter(pct >= 3) |> dplyr::mutate(value_label = paste0(round(pct), "%"))
r <- strtoi(substr(inbar_df_a$fill_hex, 2, 3), 16L) / 255
g <- strtoi(substr(inbar_df_a$fill_hex, 4, 5), 16L) / 255
b <- strtoi(substr(inbar_df_a$fill_hex, 6, 7), 16L) / 255
lin_r <- ifelse(r <= 0.04045, r / 12.92, ((r + 0.055) / 1.055)^2.4)
lin_g <- ifelse(g <= 0.04045, g / 12.92, ((g + 0.055) / 1.055)^2.4)
lin_b <- ifelse(b <= 0.04045, b / 12.92, ((b + 0.055) / 1.055)^2.4)
lum <- 0.2126 * lin_r + 0.7152 * lin_g + 0.0722 * lin_b
inbar_df_a$text_col <- ifelse(lum < 0.25, "white", "black")
inbar_df_a$angle <- ifelse(inbar_df_a$pct < 5, 90, 0) # narrow segments: vertical label

p_a <- ggplot(plot_df_a, aes(x = pct, y = growth_bin, fill = display_label)) +
  geom_col(position = "stack", colour = "black", linewidth = 0.15, width = BAR_WIDTH_A) +
  geom_text(
    data = inbar_df_a, aes(x = mid_x, y = growth_bin, label = value_label, colour = text_col, angle = angle),
    inherit.aes = FALSE, fontface = "bold", size = pb_annot_size("largeFont", 6)
  ) +
  geom_segment(
    data = leader_df_a, aes(x = lead_x, xend = lead_x, y = y_from, yend = y_to, colour = fill_hex),
    inherit.aes = FALSE, linewidth = 0.3
  ) +
  geom_text(
    data = legend_df_a, aes(x = x, y = y, label = display_label, colour = fill_hex),
    inherit.aes = FALSE, fontface = "bold", size = pb_annot_size("largeFont", 6.5)
  ) +
  scale_fill_manual(values = fill_vals_a, name = NULL, guide = "none") +
  scale_colour_identity() +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  # no expansion: x = 0-100%, y from the bottom bar's edge to just above the two label rows
  coord_cartesian(xlim = c(0, 100), ylim = c(1 - BAR_WIDTH_A / 2, TOP_Y_A[2] + 0.2), expand = FALSE, clip = "off") +
  labs(
    title = "Variable importance",
    x = "Relative contribution (%)",
    y = "Material consumption growth\n(2024-2060, annual avg.)"
  ) +
  theme_pb_large() +
  theme(plot.margin = margin(t = 4, r = 4, b = 4, l = 4, unit = "pt"), plot.tag.location = "panel")


# STEP 3: Material levels, growth reference and palette for "Figure 3 - Alt1.R" ----

MAT_LEVELS <- c("Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals")
GROWTH_REF <- 0.02 # upper reference line: 2024 level grown at 2%/yr to FORECAST_END

# Low = +60% toward white, High = x0.55 darker, per material
dens_pal <- c()
for (m in MAT_LEVELS) {
  base_rgb <- grDevices::col2rgb(PALETTE_MATERIAL_GROUPS[[m]]) / 255
  light_rgb <- pmin(1, base_rgb + (1 - base_rgb) * 0.6)
  dens_pal[paste(m, "Low")] <- grDevices::rgb(light_rgb[1], light_rgb[2], light_rgb[3])
  dens_pal[paste(m, "High")] <- grDevices::rgb(base_rgb[1] * 0.55, base_rgb[2] * 0.55, base_rgb[3] * 0.55)
}

cat("=== Figure 3 - Sensitivity done ===\n")

# EoF
