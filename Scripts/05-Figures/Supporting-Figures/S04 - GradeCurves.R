## S04 - GradeCurves.R (supporting figure S04)
## Cumulative ore vs ore grade for iron ore, copper and bauxite, one panel each,
## drawn from the saved deposit tables (the S&P exports are local data, see
## 08-IronOre_GradeCurve.R and 09-NonFerrous_GradeCurve.R, which define the
## curves, demand cases and option B grade change). Free x and y per panel.
##
## Inputs:  Parameters/SP/{IronOre,Copper,Bauxite}_deposits.csv
##          Parameters/SP/IronOre_GradeIndex.csv, NonFerrous_GradeIndex.csv
## Outputs: Figures/Supporting-Figures/S04_GradeCurves.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S04_GradeCurves.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
pb_set_geom_defaults("small")
library(patchwork)

DEMAND_START <- 2025L
DEMAND_END <- FORECAST_END
GROWTH_RANGE <- c(0, 3) # %/yr, central and highest demand case (sampling bounds: central and min grade)

# fmt: skip
MATS <- tibble::tribble(
  ~material, ~file,      ~title,     ~unit,     ~palette_key, ~label_inside,
  "IronOre", "IronOre",  "Iron ore", "% Fe",    "Iron",       TRUE,
  "Copper",  "Copper",   "Copper",   "% Cu",    "Copper",     FALSE,
  "Bauxite", "Bauxite",  "Bauxite",  "% Al\u2082O\u2083", "Bauxite", TRUE
)

index_fe <- read_csv("Parameters/SP/IronOre_GradeIndex.csv", show_col_types = FALSE)
index_nonfe <- read_csv("Parameters/SP/NonFerrous_GradeIndex.csv", show_col_types = FALSE)

panels <- list()
curves <- list()


# One panel per material --------------------------------------------------

for (m in seq_len(nrow(MATS))) {
  mat <- MATS$material[m]

  dep_curve <- read_csv(paste0("Parameters/SP/", MATS$file[m], "_deposits.csv"), show_col_types = FALSE)
  if (mat == "IronOre") dep_curve <- dep_curve %>% rename(grade = grade_pct, metal_end_Gt = fe_end_Gt)

  # Cumulative ore per demand case: iron demand is in Fe, so its ore position
  # is read off the curve; non-Fe demand is already in ore
  if (mat == "IronOre") {
    demand <- index_fe %>%
      group_by(growth_pct) %>%
      summarise(fe_Gt = sum(fe_Gt), .groups = "drop") %>%
      mutate(ore_Gt = approx(c(0, dep_curve$metal_end_Gt), c(0, dep_curve$ore_end_Gt), xout = fe_Gt)$y)
    grade_end <- index_fe %>% filter(year == DEMAND_END)
  } else {
    demand <- index_nonfe %>%
      filter(material == mat) %>%
      group_by(growth_pct) %>%
      summarise(ore_Gt = sum(ore_Gt), .groups = "drop")
    grade_end <- index_nonfe %>% filter(material == mat, year == DEMAND_END)
  }

  central <- demand %>% filter(growth_pct == 0)
  band <- demand %>% filter(growth_pct %in% GROWTH_RANGE)
  rel_end <- grade_end$b_rel[grade_end$growth_pct == 0]
  rel_hi <- grade_end$b_rel[grade_end$growth_pct == max(GROWTH_RANGE)]
  rel_lab <- if_else(is.na(c(rel_end, rel_hi)), "beyond resources", sprintf("%.0f%%", (c(rel_end, rel_hi) - 1) * 100))

  # Y top from the grade of the top 0.5% of ore, so a few tiny very-high-grade
  # deposits do not flatten the curve (headroom holds the demand label)
  ore_known_Gt <- max(dep_curve$ore_end_Gt)
  y_top <- approx(c(0, dep_curve$ore_end_Gt), c(dep_curve$grade[1], dep_curve$grade), xout = 0.005 * ore_known_Gt, method = "constant", f = 1)$y * 1.6
  x_end <- max(ore_known_Gt, max(demand$ore_Gt, na.rm = TRUE)) * 1.02
  # Band edge labels start above the highest curve point within 8% of the x range around the band
  band_lab_y <- max(dep_curve$grade[dep_curve$ore_end_Gt > min(band$ore_Gt) - 0.08 * x_end & dep_curve$ore_start_Gt < max(band$ore_Gt) + 0.08 * x_end]) + 0.03 * y_top

  group_lab <- dep_curve %>%
    group_by(group) %>%
    summarise(
      x = (min(ore_start_Gt) + max(ore_end_Gt)) / 2,
      y = max(grade[ore_start_Gt >= min(ore_start_Gt) + 0.05 * (max(ore_end_Gt) - min(ore_start_Gt))]) + 0.05 * y_top,
      n = n(), .groups = "drop"
    ) %>%
    mutate(
      label = paste0(sub(" or ", " or\n", group), "\n(", comma(n), " deposits)"),
      # Iron and bauxite curves are tall enough to hold the labels inside the
      # areas, clear of the demand band; copper's are too low, so it stays above
      y = if (MATS$label_inside[m]) 0.04 * y_top else y,
      label_col = if_else(MATS$label_inside[m] & group == "Producing or in construction", "white", "grey15")
    )
  # Copper: group labels sit above the curve, so band edge labels go above them
  if (!MATS$label_inside[m]) band_lab_y <- max(band_lab_y, max(group_lab$y) + 0.15 * y_top)

  panels[[mat]] <- ggplot(dep_curve) +
    annotate("rect", xmin = min(band$ore_Gt, na.rm = TRUE), xmax = max(band$ore_Gt, na.rm = TRUE), ymin = 0, ymax = Inf, fill = "grey85") +
    geom_rect(aes(xmin = ore_start_Gt, xmax = ore_end_Gt, ymin = 0, ymax = grade, fill = group)) +
    geom_step(
      data = bind_rows(dep_curve, tail(dep_curve, 1) %>% mutate(ore_start_Gt = ore_end_Gt)),
      aes(x = ore_start_Gt, y = grade), direction = "hv", linewidth = 0.2, colour = "black"
    ) +
    geom_vline(xintercept = central$ore_Gt, linetype = "dashed", linewidth = 0.4) +
    annotate(
      "label", x = x_end * 0.98, y = y_top * 0.98, hjust = 1, vjust = 1, border.colour = NA,
      fill = if (MATS$label_inside[m]) NA else "white", # copper: box hides its tall deposit spike
      label = paste0(
        "Grade ", DEMAND_END, " vs 2024:\n",
        "Central (0%/yr): ", rel_lab[1], "\n",
        "+3%/yr: ", rel_lab[2]
      ),
      size = pb_annot_size("small")
    ) +
    # Band edge labels, vertical, just outside the band and above the curve
    annotate(
      "text", x = c(min(band$ore_Gt), max(band$ore_Gt)), y = c(0.97 * y_top, band_lab_y), label = c("0%/yr extraction growth", "+3%/yr"),
      angle = 90, hjust = c(1, 0), vjust = c(-0.3, 1.3), colour = "grey40", size = pb_annot_size("small")
    ) +
    geom_text(data = group_lab, aes(x = x, y = y, label = label, colour = label_col), vjust = 0, lineheight = 0.9) +
    scale_colour_identity() +
    scale_fill_manual(
      values = c(
        "Producing or in construction" = unname(PALETTE_METAL_ORES[MATS$palette_key[m]]),
        "Other stages" = colorspace::lighten(unname(PALETTE_METAL_ORES[MATS$palette_key[m]]), 0.4)
      ),
      guide = "none"
    ) +
    scale_x_continuous(labels = comma, expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    coord_cartesian(xlim = c(0, x_end), ylim = c(0, y_top)) +
    labs(title = MATS$title[m], x = "Cumulative ore (Gt)", y = paste0("Ore grade (", MATS$unit[m], ")")) +
    theme_pb_small()

  curves[[mat]] <- dep_curve %>% transmute(material = MATS$title[m], group, ore_start_Gt, ore_end_Gt, grade, unit = MATS$unit[m])
}


# Save --------------------------------------------------------------------

wrap_plots(panels, nrow = 1) + plot_annotation(tag_levels = "a")
dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S04_GradeCurves.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17.4, height = 8.7)
ggsave("Figures/SVG/Supporting-Figures/S04_GradeCurves.svg", ggplot2::last_plot(), units = "cm", width = 17.4, height = 8.7)
clean_svg("Figures/SVG/Supporting-Figures/S04_GradeCurves.svg")
write_csv(bind_rows(curves), "Figures/Supporting-Figures/RawData/S04_GradeCurves.csv")

# EoF
