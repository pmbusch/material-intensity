## =============================================================================
## PhaseSpaceProjection.R  -> Figures/Other/PhaseSpace_Projection.png, PhaseSpace_WithHistory.png (not in SI)
## SI extension of Figure 1c/d to FORECAST_END: Material Intensity vs GDP per
## capita, 2025-2060, at the 20th / 50th / 80th percentile of total material
## growth (3 rows x 2 columns: regions; region groups x material groups).
##   S32:  projection only (2025-FORECAST_END), axes fitted to the projection.
##   S32b: same + faded 1970-2024 history (Figure 1 axes, extended on top).
## Percentile trajectory: runs within +-BAND_HALF percentile points of the
## target rank of mf_total_cagr, pooled (sum of material / sum of GDP / sum of
## population across those runs), so each path is not one run's parameter draws.
## Projection is not spliced onto history: the MC 2025 level differs from UNEP
## 2024 by region, so the projection starts at its own 2025 point.
## Panel d material definition matches Figure 1d: named biomass and fossil
## categories only; metals include gold (part of UNEP non-ferrous ores).
## Reads mc_results.parquet, mc_decoupling.parquet, ssp_drivers.csv and
## Figures/RawData/fig1c.csv, fig1d.csv (Figure 1 - HistoricalTimeseries.R).
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
library(patchwork)

pb_set_geom_defaults("largeFont")

cat("=== Phase-space projection ===\n\n")

# Parameters --------

HIST_END <- 2024L
PROJ_START <- 2025L
PROJ_END <- FORECAST_END
FIG_VARIANT_ID <- "window_2024_2060" # growth ranking: base year 2024 to PROJ_END
PCTS <- c("20th percentile" = 0.2, "Median" = 0.5, "80th percentile" = 0.8)
BAND_HALF <- 0.025 # +-2.5 percentile points around each target rank

REGION_GROUP3 <- c(
  "Europe & Russia" = "Advanced Economies",
  "North America" = "Advanced Economies",
  "Oceania" = "Advanced Economies",
  "East Asia" = "Rest of World",
  "South Asia" = "Rest of World",
  "Latin America" = "Rest of World",
  "Sub-Saharan Africa" = "Rest of World",
  "Middle East & North Africa" = "Rest of World"
)
REGION_GROUP3_LEVELS <- c("Advanced Economies", "Rest of World")
REGION_GROUP3_LINEWIDTHS <- c("Advanced Economies" = 0.9, "Rest of World" = 0.4)
MATERIAL_MAP <- c(
  "biomass" = "Biomass", "fossil_fuels" = "Fossil fuels", "metal_fe" = "Metal ores",
  "metal_cu" = "Metal ores", "metal_al" = "Metal ores", "metal_othernonfe" = "Metal ores", "metal_gold" = "Metal ores",
  "nonmetallic_minerals" = "Non-metallic minerals"
)
UNNAMED_KEYS <- c("Other biomass", "Other fossil fuels") # not in Figure 1d's material definition

TXT_CD <- pb_annot_size("largeFont", 8)
TXT_TAG <- pb_annot_size("largeFont", 11.2)
LOGTICK_LW <- 0.4
LOGTICK_COL <- "grey20"
HIST_ALPHA <- 0.35 # faded history, S32b
HIST_LW_C <- 0.3

# Run percentile bands --------

growth <- arrow::read_parquet("Results/MC/mc_decoupling.parquet") |>
  dplyr::filter(variant_id == FIG_VARIANT_ID, material_group == "Total") |>
  dplyr::transmute(run_id, mat_cagr = mf_total_cagr) |>
  tidyr::drop_na(mat_cagr) |>
  dplyr::mutate(rank_pct = dplyr::percent_rank(mat_cagr))

band_rows <- list()
for (b in names(PCTS)) {
  band_rows[[b]] <- growth |>
    dplyr::filter(abs(rank_pct - PCTS[[b]]) <= BAND_HALF) |>
    dplyr::mutate(band = b)
}
band_runs <- dplyr::bind_rows(band_rows) |> dplyr::mutate(band = factor(band, levels = names(PCTS)))
band_stats <- band_runs |>
  dplyr::group_by(band) |>
  dplyr::summarise(n_runs = dplyr::n(), cagr = median(mat_cagr), .groups = "drop")
print(band_stats)
band_ids <- band_runs$run_id

# Load MC results for the selected runs --------

mc <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(run_id %in% !!band_ids) |>
  dplyr::group_by(run_id, region, year, material_group, material_key) |>
  dplyr::summarise(primary_Mt = sum(primary_consumption_Mt, na.rm = TRUE), .groups = "drop") |>
  dplyr::collect()

run_ssp <- arrow::open_dataset("Results/MC/mc_results.parquet") |>
  dplyr::filter(run_id %in% !!band_ids) |>
  dplyr::distinct(run_id, ssp_lo, ssp_hi, ssp_share_lo) |>
  dplyr::collect()

# Per-run regional GDP and population from the continuous SSP blend --------
# Same reconstruction as Figure 2 - Assumptions.R, SECTION C2

ssp_drivers <- read_csv("Parameters/IIASA-Trajectories/ssp_drivers.csv", show_col_types = FALSE)
gdp_2024 <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year == HIST_END) |>
  dplyr::transmute(region = Region, gdp_2024 = GDP_PPP2021USD)
pop_2024 <- read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
  dplyr::filter(year == HIST_END) |>
  dplyr::transmute(region = Region, pop_2024 = population)

pop_idx <- ssp_drivers |>
  dplyr::filter(variable == "Population", year >= PROJ_START, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, idx = index)
gdppc_idx <- ssp_drivers |>
  dplyr::filter(variable == "GDP|PPP [per capita]", year >= PROJ_START, year <= PROJ_END) |>
  dplyr::select(scenario, region, year, idx = index)

pop_blend <- run_ssp |>
  dplyr::left_join(pop_idx |> dplyr::rename(ssp_lo = scenario, idx_lo = idx), by = "ssp_lo", relationship = "many-to-many") |>
  dplyr::left_join(pop_idx |> dplyr::rename(ssp_hi = scenario, idx_hi = idx), by = c("ssp_hi", "region", "year")) |>
  dplyr::mutate(pop_idx = ssp_share_lo * idx_lo + (1 - ssp_share_lo) * idx_hi) |>
  dplyr::select(run_id, region, year, pop_idx)
gdppc_blend <- run_ssp |>
  dplyr::left_join(gdppc_idx |> dplyr::rename(ssp_lo = scenario, idx_lo = idx), by = "ssp_lo", relationship = "many-to-many") |>
  dplyr::left_join(gdppc_idx |> dplyr::rename(ssp_hi = scenario, idx_hi = idx), by = c("ssp_hi", "region", "year")) |>
  dplyr::mutate(gdppc_idx = ssp_share_lo * idx_lo + (1 - ssp_share_lo) * idx_hi) |>
  dplyr::select(run_id, region, year, gdppc_idx)

econ_run <- pop_blend |>
  dplyr::left_join(gdppc_blend, by = c("run_id", "region", "year")) |>
  dplyr::left_join(gdp_2024, by = "region") |>
  dplyr::left_join(pop_2024, by = "region") |>
  dplyr::transmute(run_id, region, year, pop = pop_2024 * pop_idx, GDP = gdp_2024 * pop_idx * gdppc_idx) |>
  dplyr::inner_join(band_runs |> dplyr::select(run_id, band), by = "run_id") |>
  dplyr::mutate(region_group = unname(REGION_GROUP3[region]))

# Pooled projection paths per percentile band --------

mc_b <- mc |>
  dplyr::inner_join(band_runs |> dplyr::select(run_id, band), by = "run_id") |>
  dplyr::mutate(region_group = unname(REGION_GROUP3[region]), material = unname(MATERIAL_MAP[material_group]))
stopifnot(!anyNA(mc_b$region_group), !anyNA(mc_b$material))

econ_region <- econ_run |>
  dplyr::group_by(band, region, year) |>
  dplyr::summarise(GDP = sum(GDP), pop = sum(pop), .groups = "drop")
proj_c <- mc_b |>
  dplyr::group_by(band, region, year) |>
  dplyr::summarise(DMC_kg = sum(primary_Mt) * 1e9, .groups = "drop") |>
  dplyr::left_join(econ_region, by = c("band", "region", "year")) |>
  dplyr::mutate(mat_gdp = DMC_kg / GDP, gdp_pc = GDP / pop)

econ_world <- econ_run |>
  dplyr::group_by(band, year) |>
  dplyr::summarise(GDP = sum(GDP), pop = sum(pop), .groups = "drop")
proj_world <- mc_b |>
  dplyr::group_by(band, year) |>
  dplyr::summarise(DMC_kg = sum(primary_Mt) * 1e9, .groups = "drop") |>
  dplyr::left_join(econ_world, by = c("band", "year")) |>
  dplyr::mutate(mat_gdp = DMC_kg / GDP, gdp_pc = GDP / pop)

econ_group <- econ_run |>
  dplyr::group_by(band, region_group, year) |>
  dplyr::summarise(GDP = sum(GDP), pop = sum(pop), .groups = "drop")
proj_d <- mc_b |>
  dplyr::filter(!material_key %in% UNNAMED_KEYS) |>
  dplyr::group_by(band, region_group, material, year) |>
  dplyr::summarise(DMC_kg = sum(primary_Mt) * 1e9, .groups = "drop") |>
  dplyr::left_join(econ_group, by = c("band", "region_group", "year")) |>
  dplyr::mutate(
    mat_gdp = DMC_kg / GDP, gdp_pc = GDP / pop,
    region_group = factor(region_group, levels = REGION_GROUP3_LEVELS)
  )

# Historical paths --------
# Smoothed regional and material paths as plotted in Figure 1; the world path is
# not in its raw data, so it is rebuilt here with the same LOESS span

hist_c <- read_csv("Figures/RawData/fig1c.csv", show_col_types = FALSE)
hist_d <- read_csv("Figures/RawData/fig1d.csv", show_col_types = FALSE) |>
  dplyr::mutate(region_group = factor(region_group, levels = REGION_GROUP3_LEVELS))

hist_world <- read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE) |>
  dplyr::filter(abs(DMC_Mt) > 0.1, year >= 1970, year <= HIST_END) |>
  dplyr::group_by(year) |>
  dplyr::summarise(DMC_kg = sum(DMC_Mt * 1e9, na.rm = TRUE), .groups = "drop") |>
  dplyr::left_join(
    hist_c |> dplyr::group_by(year) |> dplyr::summarise(GDP = sum(GDP), pop = sum(pop), .groups = "drop"),
    by = "year"
  ) |>
  dplyr::mutate(mat_gdp = DMC_kg / GDP, gdp_pc = GDP / pop)
for (v in c("mat_gdp", "gdp_pc")) {
  hist_world[[v]] <- unname(predict(loess(hist_world[[v]] ~ hist_world$year, span = 0.18181818)))
}

cat(
  "  Ranges, projection -- panel c x:", paste(round(range(proj_c$mat_gdp, proj_world$mat_gdp), 2), collapse = "-"),
  "| panel d x:", paste(round(range(proj_d$mat_gdp), 3), collapse = "-"),
  "| y c:", paste(round(range(proj_c$gdp_pc)), collapse = "-"),
  "| y d:", paste(round(range(proj_d$gdp_pc)), collapse = "-"), "\n"
)

# Plot: both versions --------

for (ver in c("proj", "hist")) {
  with_hist <- ver == "hist"

  # Identical axes across rows; S32 fitted to the projection, S32b as Figure 1
  x_lim_c <- if (with_hist) c(0, 2.5) else c(0, 1.75)
  x_lim_d <- if (with_hist) c(0, 1) else c(0, 0.6)
  y_lim <- if (with_hist) c(600, 1.5e5) else c(3000, 1.5e5)
  x_break_c <- seq(0, x_lim_c[2], 0.25)
  dot_years <- seq(2030, 2050, 10)
  alpha_lims <- c(PROJ_START, PROJ_END)
  key_lab <- paste0("Open dot: ", PROJ_START, "\nDots: every 10 yr\nArrow: ", PROJ_END, if (with_hist) "\nFaded: 1970–2024" else "")

  # Iso-lines of material use per capita: Mat/GDP x GDP/cap = constant
  iso_x_c <- 10^seq(log10(1e-3), log10(x_lim_c[2]), length.out = 200)
  iso_x_d <- 10^seq(log10(1e-3), log10(x_lim_d[2]), length.out = 200)
  iso_c <- expand.grid(iso_t = c(1, 5, 10, 20, 30, 40), x = iso_x_c) |>
    dplyr::mutate(y = iso_t * 1e3 / x, iso_label = paste0(iso_t, " t/cap")) |>
    dplyr::filter(y >= y_lim[1], y <= y_lim[2])
  iso_d <- expand.grid(iso_t = c(0.1, 0.5, 1, 2, 5, 10, 20), x = iso_x_d) |>
    dplyr::mutate(y = iso_t * 1e3 / x, iso_label = paste0(iso_t, " t/cap")) |>
    dplyr::filter(y >= y_lim[1], y <= y_lim[2])

  panels <- list()
  for (i in seq_along(PCTS)) {
    b <- names(PCTS)[i]
    st <- band_stats |> dplyr::filter(band == b)
    title_i <- paste0(b, if (b == "Median") " total" else " of total", " material growth ", HIST_END, "–", PROJ_END, " (", sprintf("%+.1f", st$cagr * 100), "%/yr)")
    pc_b <- proj_c |> dplyr::filter(band == b)
    pw_b <- proj_world |> dplyr::filter(band == b)
    pd_b <- proj_d |> dplyr::filter(band == b)

    # Panel c: regions --------
    panels[[length(panels) + 1]] <- ggplot() +
      geomtextpath::geom_textline(
        data = iso_c, aes(x = x, y = y, group = iso_label, label = iso_label),
        colour = "grey60", linetype = "dashed", linewidth = 0.22, size = TXT_CD, hjust = if (with_hist) 0.93 else 0.98
      ) +
      {
        if (with_hist) {
          list(
            geom_path(data = hist_c, aes(x = mat_gdp, y = gdp_pc, colour = region, group = region), linewidth = HIST_LW_C, alpha = HIST_ALPHA),
            geom_path(data = hist_world, aes(x = mat_gdp, y = gdp_pc), colour = "black", linewidth = HIST_LW_C * 1.5, alpha = HIST_ALPHA)
          )
        }
      } +
      geom_path(
        data = pc_b, aes(x = mat_gdp, y = gdp_pc, colour = region, group = region),
        arrow = arrow(length = unit(0.16, "cm"), type = "closed", ends = "last"), linewidth = 0.45
      ) +
      geom_path(
        data = pw_b, aes(x = mat_gdp, y = gdp_pc), colour = "black", linewidth = 0.9,
        arrow = arrow(length = unit(0.2, "cm"), type = "closed", ends = "last")
      ) +
      geom_point(data = pc_b |> dplyr::filter(year %in% dot_years), aes(x = mat_gdp, y = gdp_pc, colour = region, alpha = year), shape = 16, size = 1.4) +
      geom_point(data = pc_b |> dplyr::filter(year == PROJ_START), aes(x = mat_gdp, y = gdp_pc, colour = region), shape = 21, fill = "white", size = 1.4, stroke = 0.4) +
      geom_point(data = pw_b |> dplyr::filter(year %in% dot_years), aes(x = mat_gdp, y = gdp_pc, alpha = year), colour = "black", shape = 16, size = 1.9) +
      geom_point(data = pw_b |> dplyr::filter(year == PROJ_START), aes(x = mat_gdp, y = gdp_pc), colour = "black", shape = 21, fill = "white", size = 1.9, stroke = 0.5) +
      ggrepel::geom_text_repel(
        data = pc_b |> dplyr::filter(year == PROJ_START) |>
          dplyr::mutate(label = dplyr::case_when(
            region == "Middle East & North Africa" ~ "Middle East &\nNorth Africa",
            region == "Sub-Saharan Africa" ~ "Sub-Saharan\nAfrica",
            TRUE ~ region
          )),
        aes(x = mat_gdp, y = gdp_pc, colour = region, label = label),
        size = TXT_CD, lineheight = 0.8, direction = "y", nudge_x = 0.091, hjust = 0, segment.size = 0.15, min.segment.length = 0.3, seed = 1,
        bg.colour = "white", bg.r = 0.12
      ) +
      ggrepel::geom_text_repel(
        data = pw_b |> dplyr::filter(year == PROJ_START), aes(x = mat_gdp, y = gdp_pc, label = "World"),
        size = TXT_CD, fontface = "bold", nudge_x = -0.054, nudge_y = -0.1, segment.size = 0.15, min.segment.length = 0.3, seed = 1,
        bg.colour = "white", bg.r = 0.12
      ) +
      {
        if (i == 1) annotate("text", x = x_lim_c[2] * 0.97, y = y_lim[2] * 0.62, label = key_lab, hjust = 1, vjust = 1, lineheight = 0.9, size = TXT_CD, colour = "grey30")
      } +
      annotate("text", x = Inf, y = Inf, label = letters[2 * i - 1], hjust = 1.5, vjust = 1.2, fontface = "bold", size = TXT_TAG) +
      scale_colour_manual(values = PALETTE_REGIONS, guide = "none") +
      scale_alpha_continuous(range = c(0.4, 1), limits = alpha_lims, guide = "none") +
      scale_x_continuous(breaks = x_break_c, labels = function(x) ifelse(abs(x / 0.5 - round(x / 0.5)) < 1e-9, sprintf("%g", x), "")) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      annotation_logticks(sides = "l", linewidth = LOGTICK_LW, colour = LOGTICK_COL) +
      coord_cartesian(clip = "off", expand = FALSE, xlim = x_lim_c, ylim = y_lim) +
      theme_pb_large() +
      labs(title = title_i, x = "Material Intensity (kg/$)", y = "GDP per Capita ($/p)") +
      theme(legend.position = "none", aspect.ratio = 1, plot.title = element_text(hjust = 0), plot.margin = margin(t = 2, r = 6, b = 2, l = 2, unit = "pt"))

    # Panel d: region groups x material groups --------
    panels[[length(panels) + 1]] <- ggplot() +
      geomtextpath::geom_textline(
        data = iso_d, aes(x = x, y = y, group = iso_label, label = iso_label),
        colour = "grey60", linetype = "dashed", linewidth = 0.2, size = TXT_CD, hjust = 0.82
      ) +
      {
        if (with_hist) {
          geom_path(
            data = hist_d,
            aes(x = mat_gdp, y = gdp_pc, colour = material_group, group = interaction(material_group, region_group), linewidth = region_group),
            alpha = HIST_ALPHA
          )
        }
      } +
      geom_path(
        data = pd_b, aes(x = mat_gdp, y = gdp_pc, colour = material, linewidth = region_group, group = interaction(material, region_group)),
        arrow = arrow(length = unit(0.16, "cm"), type = "closed", ends = "last")
      ) +
      geom_point(data = pd_b |> dplyr::filter(year %in% dot_years), aes(x = mat_gdp, y = gdp_pc, colour = material, alpha = year), shape = 16, size = 1.4) +
      geom_point(data = pd_b |> dplyr::filter(year == PROJ_START), aes(x = mat_gdp, y = gdp_pc, colour = material), shape = 21, fill = "white", size = 1.4, stroke = 0.4) +
      ggrepel::geom_text_repel(
        data = pd_b |> dplyr::filter(year == PROJ_START, region_group == "Rest of World"),
        aes(x = mat_gdp, y = gdp_pc, colour = material, label = stringr::str_replace(material, "Non-metallic ", "Non-metallic\n")),
        size = TXT_CD, lineheight = 0.8, nudge_x = 0.027, hjust = 0, direction = "y", segment.size = 0.15, min.segment.length = 0.3, seed = 1,
        bg.colour = "white", bg.r = 0.12
      ) +
      # Region groups labelled beside their (thick / thin) line bundles, as in Figure 1d
      # (force = 0: the repel geom is used only for its white halo over the iso-line labels)
      ggrepel::geom_text_repel(
        data = tibble::tibble(
          x = x_lim_d[2] * 0.97,
          y = c(max(pd_b$gdp_pc) * 0.95, max(pd_b$gdp_pc[pd_b$region_group == "Rest of World"]) * 1.25),
          lab = c("North America,\nEurope & Oceania", "Rest of world")
        ),
        aes(x = x, y = y, label = lab),
        hjust = 1, lineheight = 0.9, fontface = "bold", size = TXT_CD, force = 0, force_pull = 0,
        segment.colour = NA, bg.colour = "white", bg.r = 0.15, seed = 1
      ) +
      annotate("text", x = Inf, y = Inf, label = letters[2 * i], hjust = 1.5, vjust = 1.2, fontface = "bold", size = TXT_TAG) +
      scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
      scale_linewidth_manual(values = REGION_GROUP3_LINEWIDTHS, guide = "none") +
      scale_alpha_continuous(range = c(0.4, 1), limits = alpha_lims, guide = "none") +
      scale_x_continuous(
        breaks = seq(0, x_lim_d[2], 0.1),
        labels = function(x) ifelse(abs(x / 0.2 - round(x / 0.2)) < 1e-9, sprintf("%g", round(x, 1)), "")
      ) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      annotation_logticks(sides = "l", linewidth = LOGTICK_LW, colour = LOGTICK_COL) +
      coord_cartesian(clip = "off", expand = FALSE, xlim = x_lim_d, ylim = y_lim) +
      theme_pb_large() +
      labs(title = " ", x = "Material Intensity (kg/$)", y = "GDP per Capita ($/p)") +
      theme(legend.position = "none", aspect.ratio = 1, plot.margin = margin(t = 2, r = 4, b = 2, l = 2, unit = "pt"))
  }

  # Save --------
  fig_name <- if (with_hist) "PhaseSpace_WithHistory" else "PhaseSpace_Projection"
  fig <- patchwork::wrap_plots(panels, ncol = 2)
  ggsave(paste0("Figures/Other/", fig_name, ".png"), fig, units = "cm", dpi = 600, width = 17.4, height = 24.6, bg = "white")
  ggsave(paste0("Figures/SVG/Other/", fig_name, ".svg"), fig, units = "cm", width = 17.4, height = 24.6, bg = "transparent")
  group_svg_layers(paste0("Figures/SVG/Other/", fig_name, ".svg"))
}

# Save figure data --------

dir.create("Figures/Other/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(band_runs, "Figures/Other/RawData/PhaseSpace_band_runs.csv")
readr::write_csv(
  dplyr::bind_rows(
    proj_c |> dplyr::mutate(series = "projection"),
    proj_world |> dplyr::mutate(region = "World", series = "projection"),
    hist_c |> dplyr::mutate(series = "historical"),
    hist_world |> dplyr::mutate(region = "World", series = "historical")
  ) |>
    dplyr::select(series, band, region, year, GDP, pop, mat_gdp, gdp_pc),
  "Figures/Other/RawData/PhaseSpace_regions.csv"
)
readr::write_csv(
  dplyr::bind_rows(
    proj_d |> dplyr::mutate(series = "projection", material_group = material),
    hist_d |> dplyr::mutate(series = "historical")
  ) |>
    dplyr::select(series, band, region_group, material_group, year, GDP, pop, mat_gdp, gdp_pc),
  "Figures/Other/RawData/PhaseSpace_material_groups.csv"
)

cat("  Saved: Figures/Other/PhaseSpace_Projection.png, PhaseSpace_WithHistory.png (+ SVG)\n")

# EoF
