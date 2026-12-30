## ExtFig01 - StockTrajectory.R -> Figures/Ext-Data-Figures/ExtFig01_StockTrajectory.png
## Extended Data Figure 1: historical in-use stock, metals (left column) and
## non-metallic minerals (right column).
##   (a, b) In-use stock by region, 1900-2024: calibrated stock model (solid lines,
##          from 1970) against the MISO2 stock estimates (open dots). The three
##          largest regions are labelled on their lines in both panels; the other
##          five inside one of the two panels, above their line (labels_above) or
##          below it in a strip under zero (labels_below).
##   The four panels are squares of the same size, aligned in a 2 x 2 grid.
##   (c, d) In-use stock per capita (all end uses) against GDP per capita,
##          1970-2024, in the style of Figure 1c: GDP per capita on the y axis (log
##          scale, same labels and range as Figure 1), one path per region with an
##          arrow at 2024 and a point every 10 years, the world as a thicker black
##          path with its 1970 and 2024 ends labelled (labels_vs: hand-set label
##          positions). Both axes smoothed over the years with LOESS, as Figure 1
##          panels c and d.
## Metals are metal mass in use, not ore (the stock model is calibrated to the MISO2
## metal stock; "Metal ores" is only the label of the material in the input files).
##
## Inputs:  Parameters/Intermediate/stock_trajectory_calibration.csv (05-UNEP_stock_flow_model.R)
##          Parameters/Intermediate/stock_trajectory_1970_2024.csv
##          Parameters/UN-Population/population_region_historical.csv
##          Parameters/Worldbank-GDP/gdp_region.csv
## Outputs: Figures/Ext-Data-Figures/ExtFig01_StockTrajectory.png (+ SVG)
##          Figures/Ext-Data-Figures/RawData/ExtFig01ab_StockTrajectory.csv
##          Figures/Ext-Data-Figures/RawData/ExtFig01cd_StockPerCapita_vs_GDPpc.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(geomtextpath)
pb_set_geom_defaults("largeFont")

MATERIALS <- c("Metal ores", "Non-metallic minerals") # left column, right column
PANEL_TITLES <- c("Metal ores" = "Metals", "Non-metallic minerals" = "Non-metallic minerals")
TAGS_TRAJ <- c("Metal ores" = "a", "Non-metallic minerals" = "b")
TAGS_VS <- c("Metal ores" = "c", "Non-metallic minerals" = "d")
Y_TITLES_TRAJ <- c("Metal ores" = "In-use stock (Gt metal)", "Non-metallic minerals" = "In-use stock (Gt)")
X_TITLES <- c(
  "Metal ores" = "Stock per capita (t metal/person)",
  "Non-metallic minerals" = "Stock per capita (t/person)"
)
X_LIMS <- list("Metal ores" = c(0, 16), "Non-metallic minerals" = c(0, 450))
X_BREAKS <- list("Metal ores" = seq(0, 16, 4), "Non-metallic minerals" = seq(0, 400, 100))
Y_LIM <- c(600, 1e5) # GDP per capita, as Figure 1 panels c and d
LOESS_SPAN <- 0.18181818 # as smooth_lowess() of Figure 1
TXT <- pb_annot_size("largeFont", 8)
REGIONS_ON_LINE <- c("East Asia", "Europe & Russia", "North America") # labelled along their lines in panels a and b


# Panels a, b: stock trajectory, calibrated model vs MISO2 ---------------------

traj <- read_csv("Parameters/Intermediate/stock_trajectory_calibration.csv", show_col_types = FALSE)
traj_calib <- traj |> filter(source == "Calibrated DSM")
traj_miso <- traj |> filter(source == "MISO2")

# Top of each panel (Gt): labels are placed as shares of it
y_top_traj <- traj |>
  group_by(material) |>
  summarise(y_top = max(stock_Mt) / 1e3, .groups = "drop")

# Anchor of the "Calibrated stock" label: Europe & Russia's calibrated stock in 1985
calib_label <- traj_calib |>
  filter(Region == "Europe & Russia", year == 1985) |>
  transmute(material, year, stock_Gt = stock_Mt / 1e3)

# "MISO2" label: lower-left corner, above the dots of the early years
miso_label <- y_top_traj |>
  transmute(material, year = 1905, stock_Gt = 0.20 * y_top, label = "MISO2\nstock estimates\n(dots)")

# Labels of the five smaller regions, inside the panels, each one in one panel only
# (half in panel a, half in panel b; the colours are the same in both panels):
#   above the line, along it, where the line is the highest of the five
#     (labels_above: one row per text line; offset_pt = distance above the line)
#   below the line otherwise, in a strip under zero (SHELF, share of the panel top),
#     with a thin leader up to the line (labels_below: label ends at x_lab, leader
#     from x_from at the label to the line in year_to)
SHELF <- 0.10
labels_above <- tibble::tribble(
  ~material, ~Region, ~label, ~hjust, ~offset_pt,
  "Metal ores", "Latin America", "Latin America", 0.5, 3,
  "Non-metallic minerals", "South Asia", "South Asia", 0.99, 3
)
labels_below <- tibble::tribble(
  ~material, ~Region, ~x_lab, ~x_from, ~year_to,
  "Metal ores", "Middle East & North Africa", 2023, 2010, 2010,
  "Non-metallic minerals", "Sub-Saharan Africa", 1992, 1993.5, 2016,
  "Non-metallic minerals", "Oceania", 2022.5, 2013, 2013
) |>
  left_join(traj_calib |> transmute(material, Region, year_to = year, stock_to_Gt = stock_Mt / 1e3), by = c("material", "Region", "year_to")) |>
  left_join(y_top_traj, by = "material") |>
  mutate(
    y_lab = -0.055 * y_top, # label row, in the strip under zero
    y_from = dplyr::if_else(x_from == year_to, -0.028 * y_top, y_lab) # leader from the label's top (vertical) or from its right end
  )
stopifnot(!anyNA(labels_below$stock_to_Gt))

# One plot per material (patchwork), so every panel carries its own y axis title
plots_traj <- list()
for (m in MATERIALS) {
  y_top_m <- y_top_traj$y_top[y_top_traj$material == m]
  # Labels above their line: one text layer per row of labels_above
  above_m <- labels_above |> filter(material == m)
  layers_above <- list()
  for (i in seq_len(nrow(above_m))) {
    layers_above[[i]] <- geom_textline(
      data = traj_calib |> filter(material == m, Region == above_m$Region[i]),
      label = above_m$label[i], hjust = above_m$hjust[i], offset = unit(above_m$offset_pt[i], "pt"),
      linewidth = 0, size = TXT, fontface = "bold", text_smoothing = 50, show.legend = FALSE
    )
  }
  plots_traj[[m]] <- ggplot(traj_calib |> filter(material == m), aes(x = year, y = stock_Mt / 1e3, colour = Region)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.2) +
    geom_line(linewidth = 0.4) +
    geom_point(data = traj_miso |> filter(material == m), shape = 1, size = 0.5) +
    geom_textline(
      data = traj_calib |> filter(material == m, Region %in% REGIONS_ON_LINE),
      aes(label = Region),
      linewidth = 0, size = TXT, fontface = "bold", hjust = 0.95, offset = unit(3, "pt"), text_smoothing = 50, show.legend = FALSE
    ) +
    layers_above +
    geom_segment(
      data = labels_below |> filter(material == m),
      aes(x = x_from, xend = year_to, y = y_from, yend = stock_to_Gt),
      linewidth = 0.2, show.legend = FALSE
    ) +
    geom_text(
      data = labels_below |> filter(material == m),
      aes(x = x_lab, y = y_lab, label = Region),
      size = TXT, fontface = "bold", hjust = 1, show.legend = FALSE
    ) +
    geom_text(
      data = miso_label |> filter(material == m),
      aes(x = year, y = stock_Gt, label = label),
      inherit.aes = FALSE, colour = "black", size = TXT, hjust = 0, lineheight = 0.9, fontface = "bold"
    ) +
    # Label of the solid lines, above the Europe & Russia line with a thin leader to it
    geom_segment(
      data = calib_label |> filter(material == m),
      aes(x = 1978.5, y = stock_Gt * 1.27, xend = year, yend = stock_Gt),
      inherit.aes = FALSE, colour = "black", linewidth = 0.2
    ) +
    geom_text(
      data = calib_label |> filter(material == m),
      aes(x = 1978, y = stock_Gt * 1.25, label = "Calibrated stock\n(solid line)"),
      inherit.aes = FALSE, colour = "black", size = TXT, hjust = 1, vjust = 0, lineheight = 0.9, fontface = "bold"
    ) +
    annotate("text", x = -Inf, y = Inf, label = TAGS_TRAJ[[m]], hjust = -0.8, vjust = 1.4, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
    scale_colour_manual(values = PALETTE_REGIONS, na.value = "#999999", guide = "none") +
    scale_x_continuous(breaks = seq(1900, 2000, 25)) +
    scale_y_continuous(breaks = \(l) scales::extended_breaks()(l)[scales::extended_breaks()(l) >= 0], labels = scales::label_comma()) +
    # y axis from the strip under zero (labels below the lines) to the highest stock
    coord_cartesian(xlim = c(1900, 2024), ylim = c(-SHELF * y_top_m, y_top_m), expand = FALSE, clip = "off") +
    labs(title = PANEL_TITLES[[m]], x = NULL, y = Y_TITLES_TRAJ[[m]]) +
    theme_pb_large() +
    theme(legend.position = "none", aspect.ratio = 1) # square, as panels c and d
}


# Panels c, d: stock per capita against GDP per capita ---------------------------

population_region <- read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE)
gdp_region <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE)

# In-use stock, all end uses, by region
stock_region <- read_csv("Parameters/Intermediate/stock_trajectory_1970_2024.csv", show_col_types = FALSE) |>
  group_by(Region, material, year) |>
  summarise(stock_Mt = sum(stock_Mt), .groups = "drop") |>
  left_join(population_region, by = c("Region", "year")) |>
  left_join(gdp_region |> dplyr::select(Region, year, GDP_PPP2021USD), by = c("Region", "year")) |>
  filter(!is.na(population), !is.na(GDP_PPP2021USD))

# World = sum of the regions (stock, population and GDP)
stock_world <- stock_region |>
  group_by(material, year) |>
  summarise(stock_Mt = sum(stock_Mt), population = sum(population), GDP_PPP2021USD = sum(GDP_PPP2021USD), .groups = "drop") |>
  mutate(Region = "World")

# Mt x 1e6 t/Mt / persons = t per person; GDP per capita in 2021 $ PPP
vs_gdp <- bind_rows(stock_region, stock_world) |>
  mutate(t_cap = stock_Mt * 1e6 / population, gdp_pc = GDP_PPP2021USD / population) |>
  arrange(material, Region, year)

# LOESS smoothing over the years of both axes, per material and region (world
# included), as Figure 1 panels c and d (same span); annual values kept as *_raw
vs_gdp <- vs_gdp |>
  group_by(material, Region) |>
  mutate(
    t_cap_raw = t_cap,
    gdp_pc_raw = gdp_pc,
    t_cap = predict(loess(t_cap_raw ~ year, span = LOESS_SPAN)),
    gdp_pc = predict(loess(gdp_pc_raw ~ year, span = LOESS_SPAN))
  ) |>
  ungroup()

# Direct labels (hand-set next to each path: stock per capita, GDP per capita)
labels_vs <- tibble::tribble(
  ~material, ~Region, ~label, ~x, ~y, ~hjust, ~angle, ~face,
  "Non-metallic minerals", "North America", "North America", 395, 80000, 1, 0, "plain",
  "Non-metallic minerals", "Europe & Russia", "Europe & Russia", 290, 30500, 0, 0, "plain",
  "Non-metallic minerals", "Oceania", "Oceania", 150, 55000, 1, 0, "plain",
  "Non-metallic minerals", "East Asia", "East Asia", 215, 15000, 0, 0, "plain",
  "Non-metallic minerals", "Latin America", "Latin\nAmerica", 9, 29500, 0, 0, "plain",
  "Non-metallic minerals", "Middle East & North Africa", "Middle East &\nNorth Africa", 140, 8800, 0, 0, "plain",
  "Non-metallic minerals", "South Asia", "South Asia", 32, 2100, 0, 0, "plain",
  "Non-metallic minerals", "Sub-Saharan Africa", "Sub-Saharan Africa", 60, 3900, 0, 0, "plain",
  "Non-metallic minerals", "World", "World\n1970", 80, 5700, 0, 0, "bold",
  "Non-metallic minerals", "World", "2024", 178, 23900, 0, 0, "bold",
  "Metal ores", "North America", "North America", 14.0, 85000, 1, 0, "plain",
  "Metal ores", "Europe & Russia", "Europe & Russia", 11.0, 56000, 1, 0, "plain",
  "Metal ores", "Oceania", "Oceania", 7.9, 36000, 1, 0, "plain",
  "Metal ores", "East Asia", "East Asia", 6.3, 15500, 0, 0, "plain",
  "Metal ores", "Latin America", "Latin\nAmerica", 0.3, 27500, 0, 0, "plain",
  "Metal ores", "Middle East & North Africa", "Middle East &\nNorth Africa", 4.6, 9800, 0, 0, "plain",
  "Metal ores", "South Asia", "South Asia", 0.75, 2100, 0, 0, "plain",
  "Metal ores", "Sub-Saharan Africa", "Sub-Saharan Africa", 1.9, 4000, 0, 0, "plain",
  "Metal ores", "World", "World\n1970", 2.9, 6300, 0, 0, "bold",
  "Metal ores", "World", "2024", 4.9, 27000, 0.5, 0, "bold"
)
# Thin leaders from a label to its path where the label cannot sit next to it
leaders_vs <- tibble::tribble(
  ~material, ~Region, ~x, ~y, ~xend, ~yend,
  "Non-metallic minerals", "Latin America", 24, 22500, 33, 14500,
  "Non-metallic minerals", "World", 78, 6500, 46, 8000,
  "Metal ores", "World", 2.85, 7000, 2.15, 8100
)

# One plot per material (patchwork): own x axis (stock per capita), shared y range
plots_vs <- list()
for (m in MATERIALS) {
  region_m <- vs_gdp |> filter(material == m, Region != "World")
  world_m <- vs_gdp |> filter(material == m, Region == "World")
  plots_vs[[m]] <- ggplot(region_m, aes(x = t_cap, y = gdp_pc, colour = Region)) +
    geom_path(
      aes(group = Region),
      arrow = arrow(length = unit(0.16, "cm"), type = "closed", ends = "last"),
      linewidth = 0.45
    ) +
    geom_path(
      data = world_m,
      arrow = arrow(length = unit(0.2, "cm"), type = "closed", ends = "last"),
      linewidth = 0.9
    ) +
    geom_point(data = world_m |> filter(year %in% seq(1970, 2010, by = 10)), aes(alpha = year), shape = 16, size = 1.9) +
    geom_point(data = region_m |> filter(year %in% seq(1970, 2020, by = 10)), shape = 16, size = 1.6, colour = "white", alpha = 1) +
    geom_point(data = region_m |> filter(year %in% seq(1970, 2020, by = 10)), aes(alpha = year), shape = 16, size = 1.4) +
    geom_text(
      data = labels_vs |> filter(material == m),
      aes(x = x, y = y, label = label, hjust = hjust, angle = angle, fontface = face),
      size = TXT, lineheight = 0.9, show.legend = FALSE
    ) +
    geom_segment(
      data = leaders_vs |> filter(material == m),
      aes(x = x, y = y, xend = xend, yend = yend), linewidth = 0.18, show.legend = FALSE
    ) +
    annotate("text", x = -Inf, y = Inf, label = TAGS_VS[[m]], hjust = -0.8, vjust = 1.4, fontface = "bold", size = pb_annot_size("largeFont", 11)) +
    scale_colour_manual(values = c(PALETTE_REGIONS, "World" = "black"), guide = "none") +
    scale_alpha_continuous(range = c(0.4, 1), guide = "none") +
    scale_x_continuous(breaks = X_BREAKS[[m]]) +
    scale_y_log10(labels = scales::label_dollar(accuracy = 1)) +
    annotation_logticks(sides = "l", linewidth = 0.4, colour = "grey20") +
    coord_cartesian(clip = "off", expand = FALSE, xlim = X_LIMS[[m]], ylim = Y_LIM) +
    labs(title = PANEL_TITLES[[m]], x = X_TITLES[[m]], y = "GDP per Capita ($/p)") +
    theme_pb_large() +
    theme(legend.position = "none", aspect.ratio = 1)
}


# Extended Data Figure 1: a, b above c, d ------------------------------------------

# Four square panels of the same size, aligned in a 2 x 2 grid
patchwork::wrap_plots(plots_traj[[1]], plots_traj[[2]], plots_vs[[1]], plots_vs[[2]], ncol = 2)

dir.create("Figures/Ext-Data-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Ext-Data-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Ext-Data-Figures/ExtFig01_StockTrajectory.png", ggplot2::last_plot(), units = "cm", dpi = 600, width = 17.4, height = 16.5)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig01_StockTrajectory.svg", ggplot2::last_plot(), units = "cm", width = 17.4, height = 16.5)
clean_svg("Figures/SVG/Ext-Data-Figures/ExtFig01_StockTrajectory.svg")
write_csv(traj, "Figures/Ext-Data-Figures/RawData/ExtFig01ab_StockTrajectory.csv")
write_csv(
  vs_gdp |> dplyr::select(material, Region, year, stock_Mt, population, GDP_PPP2021USD, t_cap, gdp_pc, t_cap_raw, gdp_pc_raw),
  "Figures/Ext-Data-Figures/RawData/ExtFig01cd_StockPerCapita_vs_GDPpc.csv"
)
cat("  Saved: Figures/Ext-Data-Figures/ExtFig01_StockTrajectory.png\n")

# EoF
