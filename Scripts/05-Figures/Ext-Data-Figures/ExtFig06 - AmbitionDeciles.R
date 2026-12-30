## ExtFig06 - AmbitionDeciles.R -> Figures/Ext-Data-Figures/ExtFig06_AmbitionDeciles.png
## Growth of primary material consumption 2024-2060 across the ten deciles of the
## sampled inputs of 03b-RunGroupSimulations.R. The deciles refer to the sampling
## of the inputs, not to the results: in decile d every parameter is drawn inside
## [(d-1)/10, d/10] of its range, on the scale where low = favourable for material
## use; GDP and population draws are shared by all deciles.
##   a) biomass; b) fossil fuels; c) metal ores (gold ore included);
##   d) non-metallic minerals.
## x = world GDP annual growth 2024-2060, y = decile of the sampled inputs, fill and
## contours = annual growth of the material 2024-2060 (GAM surface and design as in
## Figure 4); 0% isoline thick. 2024 = base year, the same in every run.
## One colourbar for the four panels (same fill scale), on the right.
## Needs:  Scripts/04-Simulation/03b-RunGroupSimulations.R (not in 00-RunAll.R)
## Reads:  Results/MC_Ambition/mc_results.parquet (2060), Results/MC_Ambition/mc_state_2024.csv (2024),
##         Results/MC_Ambition/mc_ambition_run_map.csv,
##         Parameters/IIASA-Trajectories/ssp_drivers.csv, Parameters/Worldbank-GDP/gdp_region.csv
## Writes: Figures/Ext-Data-Figures/ExtFig06_AmbitionDeciles.png (+ SVG)
##         Figures/Ext-Data-Figures/RawData/ExtFig06_AmbitionDeciles.csv (one row per run x material)

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

pb_set_geom_defaults("largeFont")

# Parameters ------------------------------------------------------------

FIG_START <- 2024L # base year: mc_state_2024.csv, GDP of 2024
FIG_END <- FORECAST_END # 2060 (Scripts/00-CommonParameters.R)
AMBITION_DIR <- "Results/MC_Ambition"
PANELS <- c("a" = "Biomass", "b" = "Fossil fuels", "c" = "Metal ores", "d" = "Non-metallic minerals")
GAM_K <- 5 # basis size per axis of the fitted surface (lower = smoother)
# Common fill scale, as Figure 4: -5% to +5% per year, white at 0
FILL_LIMITS <- c(-0.05, 0.05)
FILL_LOW <- grDevices::rgb(t(0.49 * grDevices::col2rgb("#1B7837") + 0.51 * 255), maxColorValue = 255)
FILL_HIGH <- grDevices::rgb(t(0.82 * grDevices::col2rgb("#B2182B") + 0.18 * 255), maxColorValue = 255)
# Isolines, as Figure 4: thin lines, 0% slightly bolder, none below -4%
CONTOUR_LINEWIDTH <- 0.18
CONTOUR_LINEWIDTH_ZERO <- 0.4
CONTOUR_MIN <- -0.04
# Panel tags inside the panels, hand-set clear of the isolines and their labels
# (b, c: share of the panel width and height)
TAG_POS <- list("a" = "topleft", "b" = c(0.59, 0.08), "c" = c(0.93, 0.7), "d" = "topleft")

# Load data ---------------------------------------------------------------

results <- arrow::open_dataset(file.path(AMBITION_DIR, "mc_results.parquet")) |>
  dplyr::filter(year == FIG_END) |>
  dplyr::select(run_id, region, material_group, year, primary_consumption_Mt, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::collect()
state_2024 <- readr::read_csv(file.path(AMBITION_DIR, "mc_state_2024.csv"), show_col_types = FALSE)
run_map <- readr::read_csv(file.path(AMBITION_DIR, "mc_ambition_run_map.csv"), show_col_types = FALSE)
ssp_drivers <- readr::read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)

# Growth rates per run --------------------------------------------------------

# World GDP per run and year from the run's SSP blend:
# regional GDP = GDP_2024 x population index x GDP-per-capita index (as 05-Decoupling.R)
base_2024 <- readr::read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == 2024L) |>
  dplyr::select(region = Region, gdp_2024 = GDP_PPP2021USD)

ssp_idx <- ssp_drivers |>
  dplyr::filter(variable %in% c("Population", "GDP|PPP [per capita]"), year == FIG_END) |>
  dplyr::select(scenario, region, year, variable, index)

world_gdp <- results |>
  dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_lo = scenario, idx_lo = index), by = "ssp_lo", relationship = "many-to-many") |>
  dplyr::left_join(ssp_idx |> dplyr::rename(ssp_hi = scenario, idx_hi = index), by = c("ssp_hi", "region", "year", "variable")) |>
  dplyr::mutate(idx = ssp_share_lo * idx_lo + (1 - ssp_share_lo) * idx_hi) |>
  dplyr::select(run_id, region, year, variable, idx) |>
  tidyr::pivot_wider(names_from = variable, values_from = idx) |>
  dplyr::left_join(base_2024, by = "region") |>
  dplyr::group_by(run_id, year) |>
  dplyr::summarise(world_gdp = sum(gdp_2024 * Population * `GDP|PPP [per capita]`), .groups = "drop")

# Growth from the 2024 world GDP (the same in every run)
gdp_growth <- world_gdp |>
  dplyr::transmute(run_id, gdp_cagr = (world_gdp / sum(base_2024$gdp_2024))^(1 / (FIG_END - FIG_START)) - 1)

# World primary consumption by material group (all metals and gold ore = "Metal ores"):
# FIG_END per run, 2024 from the base-year state (the same in every run)
world_mf <- results |>
  dplyr::mutate(
    material = dplyr::case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% METAL_GROUPS_ALL ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    )
  ) |>
  dplyr::group_by(run_id, material) |>
  dplyr::summarise(mf_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
world_mf_2024 <- state_2024 |>
  dplyr::mutate(
    material = dplyr::case_when(
      material_group == "biomass" ~ "Biomass",
      material_group == "fossil_fuels" ~ "Fossil fuels",
      material_group %in% METAL_GROUPS_ALL ~ "Metal ores",
      material_group == "nonmetallic_minerals" ~ "Non-metallic minerals"
    )
  ) |>
  dplyr::group_by(material) |>
  dplyr::summarise(mf_2024_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
stopifnot(!anyNA(world_mf$material), !anyNA(world_mf_2024$material))

# Annual growth FIG_START -> FIG_END, one row per run x material
decile_df <- world_mf |>
  dplyr::inner_join(world_mf_2024, by = "material") |>
  dplyr::transmute(run_id, material, mat_cagr = (mf_Mt / mf_2024_Mt)^(1 / (FIG_END - FIG_START)) - 1) |>
  dplyr::inner_join(gdp_growth, by = "run_id") |>
  dplyr::inner_join(run_map, by = "run_id") |>
  dplyr::mutate(material = factor(material, levels = unname(PANELS)))
stopifnot(nrow(decile_df) == nrow(run_map) * length(PANELS), !anyNA(decile_df$mat_cagr), !anyNA(decile_df$gdp_cagr))

# Per decile: share of runs with negative growth and median growth
cat("  Share of runs with negative growth 2024-2060 (%), by decile and material:\n")
print(
  decile_df |>
    dplyr::group_by(decile, material) |>
    dplyr::summarise(share_negative = round(100 * mean(mat_cagr < 0), 1), .groups = "drop") |>
    tidyr::pivot_wider(names_from = material, values_from = share_negative) |>
    as.data.frame()
)
cat("  Median annual growth 2024-2060 (% per year), by decile and material:\n")
print(
  decile_df |>
    dplyr::group_by(decile, material) |>
    dplyr::summarise(median_growth = round(100 * median(mat_cagr), 2), .groups = "drop") |>
    tidyr::pivot_wider(names_from = material, values_from = median_growth) |>
    as.data.frame()
)

# Panels ---------------------------------------------------------------------

GDP_LIM <- range(decile_df$gdp_cagr)
# Colourbar as Figure 4: ticks every 1%, labels at -4/-2/0/2/4%
fill_breaks <- seq(FILL_LIMITS[1], FILL_LIMITS[2], by = 0.01)
FILL_SCALE <- scale_fill_gradientn(
  colours = c(FILL_LOW, "white", FILL_HIGH),
  values = scales::rescale(c(FILL_LIMITS[1], 0, FILL_LIMITS[2])),
  limits = FILL_LIMITS,
  oob = scales::squish,
  breaks = fill_breaks,
  labels = ifelse(round(fill_breaks * 100) %in% c(-4, -2, 0, 2, 4), paste0(round(fill_breaks * 100), "%"), ""),
  name = paste0("Primary material consumption\nannual growth rate (", FIG_START, "-", FIG_END, ")")
)

panel_plots <- list()
for (tag in names(PANELS)) {
  panel_df <- decile_df |> dplyr::filter(material == PANELS[[tag]])

  # Smooth surface of growth over (GDP growth, decile): tensor-product spline, as
  # Figure 4; predictions clipped to the observed range of the panel
  gam_p <- mgcv::gam(mat_cagr ~ te(gdp_cagr, decile, k = GAM_K), data = panel_df)
  grid_p <- expand.grid(gdp_cagr = seq(GDP_LIM[1], GDP_LIM[2], length.out = 100), decile = seq(0.5, 10.5, length.out = 101))
  grid_p$mat_cagr <- as.numeric(predict(gam_p, newdata = grid_p))
  grid_p$mat_cagr <- pmin(pmax(grid_p$mat_cagr, min(panel_df$mat_cagr)), max(panel_df$mat_cagr))

  # One isoline per percentage point of growth, 0% always included, none below CONTOUR_MIN
  brks_p <- seq(floor(min(grid_p$mat_cagr) * 100), ceiling(max(grid_p$mat_cagr) * 100)) / 100
  brks_p <- brks_p[brks_p >= CONTOUR_MIN - 1e-9]

  panel_plots[[tag]] <- ggplot(grid_p, aes(x = gdp_cagr, y = decile)) +
    geom_raster(aes(fill = mat_cagr)) +
    geomtextpath::geom_textcontour(
      aes(
        z = mat_cagr,
        label = after_stat(ifelse(level < 0, paste0("−", sprintf("%.1f%%", abs(level * 100))), paste0("+", sprintf("%.1f%%", level * 100)))),
        linewidth = after_stat(ifelse(level == 0, CONTOUR_LINEWIDTH_ZERO, CONTOUR_LINEWIDTH))
      ),
      breaks = brks_p, straight = TRUE, colour = "black", size = pb_annot_size("largeFont", 8), fontface = "bold",
      hjust = 0.5, show.legend = FALSE
    ) +
    scale_linewidth_identity() +
    FILL_SCALE +
    scale_x_continuous(
      breaks = seq(0.01, 0.05, by = 0.0025),
      labels = function(b) ifelse(abs(b * 200 - round(b * 200)) < 1e-9, scales::percent(b, accuracy = 0.1), "")
    ) +
    scale_y_continuous(breaks = 1:10) +
    coord_cartesian(xlim = GDP_LIM, ylim = c(0.5, 10.5), expand = FALSE) +
    labs(
      tag = tag, title = PANELS[[tag]],
      x = paste0("GDP annual growth rate (", FIG_START, "-", FIG_END, ")"),
      y = "Decile of sampled inputs\n(1 = lowest material use)"
    ) +
    theme_pb_large() +
    theme(
      plot.tag = element_text(face = "bold"),
      plot.tag.location = "panel",
      plot.tag.position = TAG_POS[[tag]],
      plot.title = element_text(colour = unname(PALETTE_MATERIAL_GROUPS[PANELS[[tag]]]))
    )
}

# Assemble and save ------------------------------------------------------------

# Layout as the main Figure 4: square panels and one shared colourbar on the right
# (all panels use FILL_SCALE, so the collected guides are identical), stretched
# to the height of the two rows
fig <- patchwork::wrap_plots(panel_plots, ncol = 2, byrow = TRUE, guides = "collect") &
  guides(fill = guide_colourbar(
    title.position = "right",
    title.theme = element_text(angle = -90, hjust = 0.5),
    frame.colour = "black", frame.linewidth = 0.3, ticks.colour = "black", ticks.linewidth = 0.4,
    theme = theme(legend.key.height = unit(1, "null"), legend.key.width = unit(0.3, "cm"), legend.ticks.length = unit(c(-0.12, 0), "cm"))
  )) &
  theme(
    legend.position = "right",
    aspect.ratio = 1,
    axis.title = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 5.5, unit = "pt"),
    plot.tag = element_text(size = 12, face = "bold", margin = margin(t = 6, r = 6, b = 6, l = 6, unit = "pt"))
  )

dir.create("Figures/Ext-Data-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Ext-Data-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Ext-Data-Figures/ExtFig06_AmbitionDeciles.png", fig, units = "cm", dpi = 600, width = 17.4, height = 15.1)
ggsave("Figures/SVG/Ext-Data-Figures/ExtFig06_AmbitionDeciles.svg", fig, units = "cm", width = 17.4, height = 15.1)
clean_svg("Figures/SVG/Ext-Data-Figures/ExtFig06_AmbitionDeciles.svg")
readr::write_csv(decile_df, "Figures/Ext-Data-Figures/RawData/ExtFig06_AmbitionDeciles.csv")

cat("  Saved: Figures/Ext-Data-Figures/ExtFig06_AmbitionDeciles.png (+ SVG, CSV)\n")

# EoF
