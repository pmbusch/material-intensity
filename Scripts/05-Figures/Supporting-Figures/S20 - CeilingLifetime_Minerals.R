## S20 - CeilingLifetime_Minerals.R -> Figures/Supporting-Figures/S20_CeilingLifetime_Minerals.png
## Non-metallic minerals: annual growth rate of primary consumption, 2024-2060,
## against two sampled parameters of each run, in the style of Figure 3 (no new runs):
##   x = per-capita ceiling on construction stock (STOCK_PC_CAP_CONSTRUCTION, t/person)
##   y = mean lifetime of residential buildings (years)
##   colour and contours = compound annual growth rate, 2024 to 2060
## Panels: (a) World, (b) East Asia. Surface as in Figure 3: mgcv::gam(z ~ te(x, y,
## k = 8)) on a 100 x 100 grid, clipped to the observed range; colour scale = Figure
## 3's common scale (-5% to +5% per year, green - white at 0% - red).
## Also prints the median 2060 / 2024 ratio and growth rate of the runs in the four
## corners (low / high ceiling x short / long lifetime).
##
## Inputs:  Results/MC/mc_results.parquet (2060), Results/MC/mc_state_2024.csv (2024)
##          Parameters/Simulation/mc_input_matrix.csv (draws in [0, 1])
##          Inputs/MC_Assumptions.xlsx (sheets Parameters and Lifetimes; via 00-Parameters.R)
## Outputs: Figures/Supporting-Figures/S20_CeilingLifetime_Minerals.png (+ SVG)
##          Figures/Supporting-Figures/RawData/S20_CeilingLifetime_runs.csv
##          Figures/Supporting-Figures/RawData/S20_CeilingLifetime_corners.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8") # MC_PARAMS, LIFETIME_SAMPLE_PARAMS, LIFETIME_MIN

library(patchwork)
pb_set_geom_defaults("largeFont")

PANEL_REGIONS <- c("World", "East Asia")
GAM_SMOOTH_K <- 8L # as Figure 3 (GAM_SMOOTH_K_DEFAULT)
CORNER_SHARE <- 1 / 3 # corner = runs in the lowest / highest third of each draw
# Figure 3's common palette (COMMON_FILL_LOW / COMMON_FILL_HIGH)
FILL_LOW <- grDevices::rgb(t(0.49 * grDevices::col2rgb("#1B7837") + 0.51 * 255), maxColorValue = 255)
FILL_HIGH <- grDevices::rgb(t(0.82 * grDevices::col2rgb("#B2182B") + 0.18 * 255), maxColorValue = 255)


# Data --------------------------------------------------------------------

# Draws -> real units, as in 03-RunSimulations.R: ceiling semi-uniform around the
# central value; lifetime uniform between its minimum and maximum
cap_row <- MC_PARAMS |> dplyr::filter(col == "stock_pc_cap_construction")
life_row <- LIFETIME_SAMPLE_PARAMS |> dplyr::filter(sub_use == "residential")
draws <- readr::read_csv("Parameters/Simulation/mc_input_matrix.csv", show_col_types = FALSE) |>
  dplyr::transmute(
    run_id,
    u_cap = stock_pc_cap_construction,
    u_life = lifetime_mean_residential,
    x_var = dplyr::if_else(
      u_cap < 0.5,
      cap_row$min + 2 * u_cap * (cap_row$central - cap_row$min),
      cap_row$central + 2 * (u_cap - 0.5) * (cap_row$max - cap_row$central)
    ),
    y_var = pmax(LIFETIME_MIN, life_row$mean_life_min + u_life * (life_row$mean_life_max - life_row$mean_life_min))
  )

# Primary consumption of non-metallic minerals: 2060 by run, 2024 base year (same in every run)
m_2060 <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(year == FORECAST_END, material_group == "nonmetallic_minerals") |>
  dplyr::group_by(run_id, region) |>
  dplyr::summarise(M_2060 = sum(primary_consumption_Mt, na.rm = TRUE)) |>
  dplyr::collect() |>
  dplyr::ungroup()
m_2060 <- dplyr::bind_rows(
  m_2060,
  m_2060 |> dplyr::group_by(run_id) |> dplyr::summarise(M_2060 = sum(M_2060), .groups = "drop") |> dplyr::mutate(region = "World")
)
m_2024 <- readr::read_csv("Results/MC/mc_state_2024.csv", show_col_types = FALSE) |>
  dplyr::filter(material_group == "nonmetallic_minerals") |>
  dplyr::group_by(region) |>
  dplyr::summarise(M_2024 = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop")
m_2024 <- dplyr::bind_rows(m_2024, m_2024 |> dplyr::summarise(M_2024 = sum(M_2024)) |> dplyr::mutate(region = "World"))

runs <- m_2060 |>
  dplyr::filter(region %in% PANEL_REGIONS) |>
  dplyr::left_join(m_2024, by = "region") |>
  dplyr::left_join(draws, by = "run_id") |>
  dplyr::mutate(
    ratio = M_2060 / M_2024,
    z_var = ratio^(1 / (FORECAST_END - 2024L)) - 1, # compound annual growth rate
    region = factor(region, levels = PANEL_REGIONS)
  )


# Corners -------------------------------------------------------------------

# Median ratio of the runs in the lowest / highest third of both draws
corners <- runs |>
  dplyr::mutate(
    ceiling = dplyr::case_when(u_cap < CORNER_SHARE ~ "Low ceiling", u_cap > 1 - CORNER_SHARE ~ "High ceiling"),
    lifetime = dplyr::case_when(u_life < CORNER_SHARE ~ "Short lifetime", u_life > 1 - CORNER_SHARE ~ "Long lifetime")
  ) |>
  dplyr::filter(!is.na(ceiling), !is.na(lifetime)) |>
  dplyr::group_by(region, ceiling, lifetime) |>
  dplyr::summarise(
    n_runs = dplyr::n(),
    ceiling_t_person = paste(round(range(x_var), 0), collapse = "-"),
    lifetime_years = paste(round(range(y_var), 0), collapse = "-"),
    median_ratio = stats::median(ratio),
    median_growth_pct_yr = 100 * stats::median(z_var),
    .groups = "drop"
  )
cat("Non-metallic minerals, consumption 2060 / 2024 and annual growth rate, median of the runs in each corner:\n")
print(corners |> dplyr::mutate(dplyr::across(c(median_ratio, median_growth_pct_yr), \(v) round(v, 2))) |> as.data.frame())


# Surface: scattered runs -> smooth grid (as Figure 3) -------------------------

# Grid padded 5% beyond the data range; prediction clipped to the observed range
grid <- list()
for (r in PANEL_REGIONS) {
  runs_r <- runs |> dplyr::filter(region == r)
  gam_r <- mgcv::gam(z_var ~ te(x_var, y_var, k = GAM_SMOOTH_K), data = runs_r)
  x_rng <- range(runs_r$x_var)
  y_rng <- range(runs_r$y_var)
  grid_r <- expand.grid(
    x_var = seq(x_rng[1] - 0.05 * diff(x_rng), x_rng[2] + 0.05 * diff(x_rng), length.out = 100),
    y_var = seq(y_rng[1] - 0.05 * diff(y_rng), y_rng[2] + 0.05 * diff(y_rng), length.out = 100)
  )
  grid_r$z_var <- predict(gam_r, newdata = grid_r)
  grid_r$z_var <- pmin(pmax(grid_r$z_var, min(runs_r$z_var)), max(runs_r$z_var))
  grid_r$region <- r
  grid[[r]] <- grid_r
}
grid <- dplyr::bind_rows(grid)


# Figure ----------------------------------------------------------------------

# Colour scale of Figure 3 (FILL_SCALE_COMMON): -5% to +5% per year, white at 0%,
# ticks every 1%, labels at -4 / -2 / 0 / 2 / 4%
FILL_LIMITS <- c(-0.05, 0.05)

plots <- list()
for (r in PANEL_REGIONS) {
  grid_r <- grid |> dplyr::filter(region == r)
  # Contour levels over the panel's own range; 0% always among them
  brks <- sort(unique(c(scales::extended_breaks(n = 6)(range(grid_r$z_var)), 0)))
  plots[[r]] <- ggplot(grid_r, aes(x = x_var, y = y_var)) +
    geom_raster(aes(fill = z_var)) +
    geomtextpath::geom_textcontour(
      aes(
        z = z_var,
        label = after_stat(ifelse(
          level < 0,
          paste0("−", sprintf("%.1f%%", abs(level * 100))),
          paste0("+", sprintf("%.1f%%", level * 100))
        )),
        linewidth = after_stat(ifelse(level == 0, 0.4, 0.18))
      ),
      breaks = brks,
      straight = TRUE,
      colour = "black",
      size = pb_annot_size("largeFont", 8),
      fontface = "bold",
      hjust = 0.5,
      show.legend = FALSE
    ) +
    scale_linewidth_identity() +
    scale_fill_gradientn(
      colours = c(FILL_LOW, "white", FILL_HIGH),
      values = scales::rescale(c(FILL_LIMITS[1], 0, FILL_LIMITS[2])),
      limits = FILL_LIMITS,
      oob = scales::squish,
      breaks = seq(FILL_LIMITS[1], FILL_LIMITS[2], by = 0.01),
      labels = function(b) ifelse(round(b * 100) %in% c(-4, -2, 0, 2, 4), paste0(round(b * 100), "%"), ""),
      name = "Non-metallic minerals primary consumption\nannual growth rate (2024-2060)"
    ) +
    labs(
      tag = letters[match(r, PANEL_REGIONS)], title = r,
      x = "Per-capita ceiling on\nconstruction stock (t/person)",
      y = if (r == PANEL_REGIONS[1]) "Mean lifetime of residential buildings (years)" # left panel only
    ) +
    coord_cartesian(
      xlim = c(cap_row$min, cap_row$max),
      ylim = c(life_row$mean_life_min, life_row$mean_life_max),
      expand = FALSE
    ) +
    theme_pb_large() +
    theme(plot.tag = element_text(face = "bold"), plot.tag.location = "panel")
}

# Two square panels, one shared colourbar on the right (as Figure 3's shared-legend version)
fig <- (plots[[1]] + plots[[2]]) +
  patchwork::plot_layout(ncol = 2, guides = "collect") &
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


# Save ------------------------------------------------------------------------

dir.create("Figures/Supporting-Figures/RawData", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures/SVG/Supporting-Figures", showWarnings = FALSE, recursive = TRUE)
ggsave("Figures/Supporting-Figures/S20_CeilingLifetime_Minerals.png", fig, units = "cm", dpi = 600, width = 17.4, height = 8.7)
ggsave("Figures/SVG/Supporting-Figures/S20_CeilingLifetime_Minerals.svg", fig, units = "cm", width = 17.4, height = 8.7)
clean_svg("Figures/SVG/Supporting-Figures/S20_CeilingLifetime_Minerals.svg")
readr::write_csv(
  runs |> dplyr::select(run_id, region, ceiling_t_person = x_var, lifetime_residential_yr = y_var, M_2024, M_2060, ratio_2060_2024 = ratio, growth_rate_2024_2060 = z_var),
  "Figures/Supporting-Figures/RawData/S20_CeilingLifetime_runs.csv"
)
readr::write_csv(corners, "Figures/Supporting-Figures/RawData/S20_CeilingLifetime_corners.csv")

# EoF
