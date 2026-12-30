## =============================================================================
## Figure 3 - Decomposition.R  -> Figures/Fig3 - Decomposition.png (MAIN Figure 3)
## a = drivers of growth for all materials, b = material shares in 2024 and
## FORECAST_END, c-f = drivers of intensity change within each material group
## (c biomass, d fossil fuels, e metal ores, f non-metallic minerals).
## Panels a, c-f, one row per term, each row split in two halves:
##   top    bar = the term's MEAN contribution across runs, stacked as a cascade
##          (each bar starts where the previous one ends); last row = total
##   bottom the term's distribution across runs (min-max line, P25-P75 box,
##          median line), shifted to the bar's start
##   diamond = historical contribution, 1970-2024, shifted like the box
##   colour: adds to growth (mean > 0) vs reduces growth (mean < 0)
## Unit: contribution to the 2024-2060 annual growth rate, in % per year.
## Plotting only. Reads (Parameters/Intermediate/):
##   Figure5_Alt1_Decomposition.csv, FigureS25_DecompositionByMaterial.csv
##     ("Figure 3 - Alt1 - PrepareData.R"),
##   Figure5_Densities.csv ("Figure 3 - Sensitivity - PrepareData.R"),
##   Figure5_Historical_World.csv ("Figure 3 - Historical - PrepareData.R")
## Writes: Figures/Fig3 - Decomposition.png, Figures/SVG/Fig3 - Decomposition.svg,
##   Figures/RawData/fig3{a..f}.csv
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

library(patchwork)

pb_set_geom_defaults("largeFont")

cat("=== Figure 3 - Decomposition ===\n\n")

dec <- read_csv("Parameters/Intermediate/Figure5_Alt1_Decomposition.csv", show_col_types = FALSE)
density_df <- read_csv("Parameters/Intermediate/Figure5_Densities.csv", show_col_types = FALSE)
hist_world <- read_csv("Parameters/Intermediate/Figure5_Historical_World.csv", show_col_types = FALSE)

# Historical diamonds: years, all-materials panel terms, material panel terms
HIST_A <- hist_world$year_a[1]
HIST_B <- hist_world$year_b[1]
hist_terms_all <- hist_world |> dplyr::filter(panel == "All materials") |> dplyr::select(term, hist)
hist_terms <- hist_world |> dplyr::filter(panel != "All materials") |> dplyr::select(material = panel, term, hist)

MAT_LEVELS <- c("Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals")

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
SIGN_COLS <- c("adds" = "#B2182B", "reduces" = "#1B7837", "total" = "grey25", "zero" = "grey45") # zero: value labels that round to 0.00%
HALF <- 0.45 # half-row height: bar above the row line, density below it
HEADER_GAP <- 0.8 # vertical slot above each group holding its header

# SI S25 -- drivers of growth within each material group ---------------------------
# Same cascade + range / IQR box as panel b, one panel per material group, from
# FigureS25_DecompositionByMaterial.csv (Alt1 PrepareData STEP 1b); each cascade
# ends at that material's own median total growth. Intensity is split by
# sub-material (M/G: biomass, fossil fuels) or by end use (S/G: metals, minerals).
# Shared x range across the 4 panels so contributions compare fairly.

s25 <- read_csv("Parameters/Intermediate/FigureS25_DecompositionByMaterial.csv", show_col_types = FALSE)

# Intensity basis: the shared drivers (population, GDP per capita) are dropped and
# each material's total becomes the change in its own intensity (M/G). Per run and
# material: terms back to log rates (CSV terms = log rate x CAGR / log rate of M),
# total = sum of the remaining terms = dln(M/G) / T, rescaled to the CAGR of M/G
s25 <- s25 |>
  dplyr::group_by(run_id, material) |>
  dplyr::mutate(
    tot = pct_yr[term == "Total"],
    log_rate = pct_yr * dplyr::if_else(abs(tot) < 1e-12, 1, 100 * log(1 + tot / 100) / tot)
  ) |>
  dplyr::filter(!term %in% c("Population", "GDP per capita")) |>
  dplyr::mutate(
    g_int = sum(log_rate[term != "Total"]),
    log_rate = dplyr::if_else(term == "Total", g_int, log_rate),
    pct_yr = log_rate * dplyr::if_else(abs(g_int) < 1e-12, 1, (exp(g_int / 100) - 1) / (g_int / 100))
  ) |>
  dplyr::ungroup() |>
  dplyr::select(run_id, material, term, pct_yr)

HIST_FILL <- "#E0A030" # historical diamonds

S25_TAIL <- c(
  "Lifetime retirement rate", "Stock growth",
  "Ferrous recycling", "Cu recycling", "Al recycling", "Other non-Fe recycling", "Downcycling rate",
  "Absorption cap, buildings", "Absorption cap, civil", "Absorption cap, power sector",
  "Ferrous ore grade", "Cu ore grade", "Al ore grade", "Other non-Fe ore grade"
)
# Intensity rows in display order (power sector last among the end uses)
S25_INT_ORDER <- c(
  "M/G: Crops", "M/G: Crop Residues", "M/G: Grazed biomass and fodder crops", "M/G: Wood", "M/G: Other biomass",
  "M/G: Coal", "M/G: Petroleum", "M/G: Natural Gas", "M/G: Other fossil fuels",
  "S/G: Buildings", "S/G: Civil infrastructure", "S/G: Machinery", "S/G: Short-lived products", "S/G: Power sector",
  "S/G: Machinery & short-lived" # metal ores: merged row, after the power sector
)
# Bars show the MEAN contribution across runs: per run the terms sum exactly to
# the total, so the means do too (medians do not) and each cascade ends on the
# Total bar. The box's black line marks the median.
X_LIM_S25 <- c(-2, 5) # x window (%/yr), all-materials panel
s25_parts <- list()
s25_ord <- list()
for (m in MAT_LEVELS) {
  # Minerals: machinery and short-lived products rows dropped (~0 contribution);
  # metal ores: gold row dropped (~0 contribution)
  # Metal ores: Al merged into other non-Fe (recycling, ore grade); machinery and
  # short-lived products merged into one S/G row (terms summed per run)
  s25_m <- s25 |>
    dplyr::filter(material == m) |>
    dplyr::mutate(term = dplyr::case_when(
      material == "Metal ores" & term == "Al recycling" ~ "Other non-Fe recycling",
      material == "Metal ores" & term == "Al ore grade" ~ "Other non-Fe ore grade",
      material == "Metal ores" & term %in% c("S/G: Machinery", "S/G: Short-lived products") ~ "S/G: Machinery & short-lived",
      TRUE ~ term
    )) |>
    dplyr::group_by(run_id, material, term) |>
    dplyr::summarise(pct_yr = sum(pct_yr), .groups = "drop")
  # Minerals: power-sector absorption cap row dropped (~0 contribution)
  dm <- s25_m |> dplyr::filter(!(material == "Non-metallic minerals" & grepl("machinery|short-lived", term, ignore.case = TRUE)), !grepl("Gold", term), term != "Absorption cap, power sector")
  dropped_m <- s25_m |> dplyr::filter(term != "Total") |> dplyr::anti_join(dm, by = c("run_id", "term"))
  cat(sprintf(
    "  S25 %s: mean of dropped rows = %+.4f %%/yr (gap between the cascade end and Total)\n", m,
    sum(dropped_m$pct_yr) / dplyr::n_distinct(dm$run_id)
  ))
  terms_m <- unique(dm$term)
  int_m <- grep("^(M|S)/G: ", terms_m, value = TRUE)
  ord_m <- c(intersect(S25_INT_ORDER, int_m), sort(setdiff(int_m, S25_INT_ORDER)), intersect(S25_TAIL, terms_m))
  grp_m <- stats::setNames(
    dplyr::case_when(
      ord_m %in% c("Population", "GDP per capita") ~ "drivers",
      grepl("^(M|S)/G: ", ord_m) ~ "intensity",
      ord_m %in% c("Lifetime retirement rate", "Stock growth") ~ "turnover",
      grepl("recycling|Downcycling|cap", ord_m) ~ "recovery",
      TRUE ~ "grade"
    ),
    ord_m
  )
  header_m <- c(
    "drivers" = "2024 → 2060",
    "intensity" = if (m %in% c("Biomass", "Fossil fuels")) "Material intensity (M/G)" else "Stock intensity (S/G)",
    "turnover" = "Stock turnover",
    "recovery" = "Secondary supply",
    "grade" = "Ore grade"
  )
  s25_ord[[m]] <- list(dm = dm, ord = ord_m, grp = grp_m, header = header_m)
}

# Shared x window (%/yr) of the material (intensity) panels. A min-max line that leaves
# the window on the left is cut at the edge and its true end is written there
X_LIM_INT <- c(-5, 2)
LAB_GAP_INT <- 0.2 * diff(X_LIM_INT) / 6 # gap between a bar and its value label (x units)
LAB_W_INT <- 1.03 * diff(X_LIM_INT) / 6 # approx. width of a value label (x units)

# Section slots shared by the two panels of a figure row (Biomass | Fossil fuels,
# Metal ores | Non-metallic minerals): each section is as tall as its longer
# version in the pair, so section headers and Total rows line up (blank padding)
S25_GROUPS <- c("drivers", "intensity", "turnover", "recovery", "grade")
S25_ROW_PAIRS <- list(c("Biomass", "Fossil fuels"), c("Metal ores", "Non-metallic minerals"))
s25_slots <- list()
for (pr in S25_ROW_PAIRS) {
  n_pr <- stats::setNames(rep(0L, length(S25_GROUPS)), S25_GROUPS)
  for (m in pr) for (g in S25_GROUPS) n_pr[g] <- max(n_pr[g], sum(s25_ord[[m]]$grp == g))
  for (m in pr) s25_slots[[m]] <- n_pr[n_pr > 0]
}
# Minerals have no ore-grade rows: that trailing section is skipped (not left blank),
# so the panel is shorter than metal ores but its other sections still line up
s25_slots[["Non-metallic minerals"]] <- s25_slots[["Non-metallic minerals"]][names(s25_slots[["Non-metallic minerals"]]) != "grade"]

# Natural slots (alternative Figure 3): each material's own row counts, no padding
s25_slots_nat <- list()
for (m in MAT_LEVELS) {
  n_m <- stats::setNames(rep(0L, length(S25_GROUPS)), S25_GROUPS)
  for (g in S25_GROUPS) n_m[g] <- sum(s25_ord[[m]]$grp == g)
  s25_slots_nat[[m]] <- n_m[n_m > 0]
}

# Panels built twice: "natural" (own row counts; alternative Figure 3), then
# "aligned" (pair-shared slots; S25 and main Figure 3), kept last as s25_parts / p_s25
s25_parts_lay <- list()
p_s25_lay <- list()
for (lay in c("natural", "aligned")) {
  s25_slots_lay <- if (lay == "aligned") s25_slots else s25_slots_nat
  s25_parts <- list()
  for (m in MAT_LEVELS) {
    dm <- s25_ord[[m]]$dm
    ord_m <- s25_ord[[m]]$ord
    grp_m <- s25_ord[[m]]$grp
    header_m <- s25_ord[[m]]$header

    # Row positions: header slot + the pair's shared row count per section; a section
    # absent here (minerals: ore grade) stays blank; separator above each later section
    cursor <- 0
    row_y_m <- c()
    header_y_m <- c()
    sep_y_m <- c()
    for (g in names(s25_slots_lay[[m]])) {
      rows_g <- ord_m[grp_m == g]
      if (length(rows_g) > 0) {
        if (cursor < 0) sep_y_m <- c(sep_y_m, cursor)
        header_y_m[g] <- cursor - HEADER_GAP / 2
        row_y_m[rows_g] <- cursor - HEADER_GAP - seq_along(rows_g) + 0.5
      }
      cursor <- cursor - HEADER_GAP - s25_slots_lay[[m]][[g]]
    }
    sep_y_m <- c(sep_y_m, cursor)
    row_y_m["Total"] <- cursor - 0.75

    # `med` holds the MEAN contribution (see note above the loop)
    casc_m <- dm |>
      dplyr::filter(term != "Total") |>
      dplyr::group_by(term) |>
      dplyr::summarise(med = mean(pct_yr), .groups = "drop") |>
      dplyr::mutate(term = factor(term, levels = ord_m)) |>
      dplyr::arrange(term) |>
      dplyr::mutate(end = cumsum(med), start = dplyr::lag(end, default = 0), term = as.character(term), sign = dplyr::if_else(med >= 0, "adds", "reduces"))
    casc_m <- dplyr::bind_rows(
      casc_m,
      tibble::tibble(term = "Total", med = mean(dm$pct_yr[dm$term == "Total"])) |> dplyr::mutate(start = 0, end = med, sign = "total")
    ) |>
      dplyr::mutate(y = row_y_m[term], next_y = dplyr::lead(y))
    # Rows whose min-max line leaves the x window on the left: true end of the line
    # (shifted to the bar's start, as drawn), written at the window's edge above the line
    edge_m <- dm |>
      dplyr::group_by(term) |>
      dplyr::summarise(mn_true = min(pct_yr), .groups = "drop") |>
      dplyr::inner_join(casc_m |> dplyr::select(term, start, end, y), by = "term") |>
      dplyr::mutate(mn_true = start + mn_true) |>
      dplyr::filter(mn_true < X_LIM_INT[1]) |>
      # Total row with a negative mean: its value label takes the left side, so the
      # true end is written right of the zero line instead, after a left arrow
      dplyr::mutate(
        lab_x = dplyr::if_else(term == "Total" & end < 0, LAB_GAP_INT, X_LIM_INT[1] + 0.01 * diff(X_LIM_INT)),
        lab = dplyr::if_else(term == "Total" & end < 0, sprintf("←%+.1f%%", mn_true), sprintf("%+.1f%%", mn_true))
      )
    # Value labels: left of bars that end at or below zero (clear of the zero line)
    # when the label fits inside the x window (and clear of an edge label), right otherwise;
    # Total row: always left of a negative total, at half the gap (fossil fuels' label
    # ends close to the left edge)
    casc_m <- casc_m |>
      dplyr::mutate(
        lab_left = (term == "Total" & end < 0) | pmax(start, end) <= 0.05 & pmin(start, end) - LAB_GAP_INT - LAB_W_INT >= X_LIM_INT[1] + dplyr::if_else(term %in% edge_m$term, LAB_W_INT, 0),
        lab_x = dplyr::if_else(lab_left, pmin(start, end) - LAB_GAP_INT * dplyr::if_else(term == "Total", 0.5, 1), pmax(start, end) + LAB_GAP_INT)
      )
    # Historical diamonds: drawn like the box, shifted to the bar's start; rows without
    # historical data or outside the x window get none
    hist_m <- hist_terms |>
      dplyr::filter(material == m) |>
      dplyr::inner_join(casc_m |> dplyr::select(term, start, y), by = "term") |>
      dplyr::mutate(x = start + hist, y_mid = y - HALF / 2)
    if (lay == "aligned" && any(hist_m$x < X_LIM_INT[1] | hist_m$x > X_LIM_INT[2])) {
      cat(sprintf("  %s: historical diamond outside the x window, not drawn: %s\n", m, paste(sprintf("%s (%+.2f)", hist_m$term, hist_m$hist)[hist_m$x < X_LIM_INT[1] | hist_m$x > X_LIM_INT[2]], collapse = "; ")))
    }
    hist_m <- hist_m |> dplyr::filter(x >= X_LIM_INT[1], x <= X_LIM_INT[2])
    # Whiskers clamped to the shared X_LIM_S25 window (fossil fuels' total reaches ~-3%/yr)
    rng_m <- dm |>
      dplyr::group_by(term) |>
      dplyr::summarise(mn = min(pct_yr), q25 = stats::quantile(pct_yr, 0.25), md = stats::median(pct_yr), q75 = stats::quantile(pct_yr, 0.75), mx = max(pct_yr), .groups = "drop") |>
      dplyr::inner_join(casc_m |> dplyr::select(term, start, end, y), by = "term") |>
      dplyr::mutate(dplyr::across(c(mn, q25, md, q75, mx), \(v) start + v), mn = pmax(mn, X_LIM_INT[1]), mx = pmin(mx, X_LIM_INT[2]), y_mid = y - HALF / 2)
    lab_m <- dplyr::bind_rows(
      tibble::tibble(
        y = row_y_m,
        label = dplyr::if_else(names(row_y_m) == "Total", "Total intensity change", sub("^Stock growth$", "Net additions", sub("^Lifetime retirement rate$", "Replacement demand", sub(" and fodder crops", "", sub("^(M|S)/G: ", "", names(row_y_m)))))),
        col = "grey15",
        face = dplyr::if_else(names(row_y_m) == "Total", "bold", "plain")
      ),
      tibble::tibble(y = header_y_m, label = header_m[names(header_y_m)], col = "grey15", face = "bold")
    )
    if (lay == "aligned") {
      over_m <- dm |> dplyr::group_by(term) |> dplyr::summarise(mx_true = max(pct_yr), .groups = "drop") |> dplyr::inner_join(casc_m |> dplyr::select(term, start), by = "term") |> dplyr::mutate(mx_true = start + mx_true) |> dplyr::filter(mx_true > X_LIM_INT[2])
      if (nrow(edge_m) > 0) cat(sprintf("  %s: min-max line cut at the left edge (true end written): %s\n", m, paste(sprintf("%s (%+.2f)", edge_m$term, edge_m$mn_true), collapse = "; ")))
      if (nrow(over_m) > 0) cat(sprintf("  %s: min-max line cut at the right edge (no label): %s\n", m, paste(sprintf("%s (%+.2f)", over_m$term, over_m$mx_true), collapse = "; ")))
    }
    s25_parts[[m]] <- list(casc = casc_m, rng = rng_m, lab = lab_m, sep = sep_y_m, row_y = row_y_m, last = ord_m[length(ord_m)], hist = hist_m, edge = edge_m)
  }

  p_s25 <- list()
  for (m in MAT_LEVELS) {
    pp <- s25_parts[[m]]
    p_s25[[m]] <- ggplot() +
      geom_vline(xintercept = 0, linewidth = 0.35, colour = "grey20") +
      geom_hline(yintercept = pp$sep, colour = "black", linewidth = 0.3) +
      geom_segment(
        data = pp$casc |> dplyr::filter(!term %in% c(pp$last, "Total")),
        aes(x = end, xend = end, y = y, yend = next_y + HALF), colour = "grey60", linewidth = 0.25, linetype = "dashed"
      ) +
      # bottom half: min-max line + 25-75% box, median line
      geom_segment(data = pp$rng, aes(x = mn, xend = mx, y = y_mid, yend = y_mid), colour = "grey45", linewidth = 0.3) +
      geom_rect(data = pp$rng, aes(xmin = q25, xmax = q75, ymin = y_mid - HALF * 0.25, ymax = y_mid + HALF * 0.25), fill = "grey75", colour = "grey35", linewidth = 0.15) +
      geom_segment(data = pp$rng, aes(x = md, xend = md, y = y_mid - HALF * 0.25, yend = y_mid + HALF * 0.25), colour = "black", linewidth = 0.4) +
      # true end of a min-max line cut at the left edge
      geom_text(data = pp$edge, aes(x = lab_x, y = y + HALF / 2, label = lab), hjust = 0, colour = "grey45", size = pb_annot_size("largeFont", 8)) +
      # historical contribution, HIST_A-HIST_B
      geom_point(data = pp$hist, aes(x = x, y = y_mid), shape = 23, size = 1.3, stroke = 0.3, fill = HIST_FILL, colour = "black") +
      # top half: mean contribution bar
      geom_rect(data = pp$casc, aes(xmin = pmin(start, end), xmax = pmax(start, end), ymin = y + 0.02, ymax = y + HALF, fill = sign), colour = "black", linewidth = 0.15) +
      geom_segment(data = pp$casc, aes(x = end, xend = end, y = y + 0.02, yend = y + HALF), colour = "black", linewidth = 0.4) +
      # value labels (positions set with the cascade, above)
      geom_text(
        data = pp$casc, aes(
          x = lab_x, y = y + HALF / 2,
          label = dplyr::if_else(abs(med) < 0.005, "0.00%", sprintf("%+.2f%%", med)), colour = dplyr::if_else(abs(med) < 0.005, "zero", sign),
          hjust = dplyr::if_else(lab_left, 1, 0)
        ),
        size = pb_annot_size("largeFont", 8), fontface = "bold"
      ) +
      geom_text(
        data = pp$lab, aes(x = X_LIM_INT[1] - 0.015 * diff(X_LIM_INT), y = y, label = label),
        colour = pp$lab$col, fontface = pp$lab$face, size = pb_annot_size("largeFont", 8), hjust = 1
      ) +
      scale_fill_manual(values = SIGN_COLS, guide = "none") +
      scale_colour_manual(values = SIGN_COLS, guide = "none") +
      scale_y_continuous(breaks = NULL) +
      # ticks every 1 %/yr, labels every 2
      scale_x_continuous(breaks = seq(X_LIM_INT[1], X_LIM_INT[2]), labels = function(x) ifelse(x %% 2 == 0, sprintf("%+.0f%%", x), "")) +
      coord_cartesian(xlim = X_LIM_INT, ylim = c(pp$row_y[["Total"]] - HALF - 0.1, 0.1), expand = FALSE, clip = "off") +
      labs(title = m, x = "Contribution to intensity change, 2024-2060 (%/yr)", y = NULL) +
      theme_pb_large() +
      theme(
        axis.ticks.y = element_blank(),
        axis.title.x = element_text(hjust = 1), # right-aligned on the panel: wider than the box

        panel.grid = element_blank(),
        plot.title = element_text(colour = unname(PALETTE_MATERIAL_GROUPS[m])),
        plot.margin = margin(t = 4, r = 8, b = 4, l = 95, unit = "pt"), # l: room for the row labels
        plot.tag.location = "panel",
        plot.tag.position = c(0.96, 0.94) # inset from the top-right corner, clear of the border
      )
  }
  s25_parts_lay[[lay]] <- s25_parts
  p_s25_lay[[lay]] <- p_s25
}


# Figure 3 (main) -- all-materials drivers + S25 material panels -----------------
# Panel "All materials": 7 rows (population, GDP per capita, one row per material
# group = sum of that group's terms in the main decomposition, total). Layout and
# tags below (a All materials; b material shares; c-f material groups, intensity basis). Panel a
# uses X_LIM_S25, panels c-f share X_LIM_INT.

# All-materials panel terms: material rows aggregate every term of that group, per run
F5B_ORDER <- c("Population", "GDP per capita", "Biomass", "Fossil fuels", "Metal ores", "Non-metallic minerals")
dec_b <- dec |>
  dplyr::filter(term != "Total") |>
  dplyr::mutate(term = dplyr::if_else(term %in% c("Population", "GDP per capita"), term, unname(TERM_GROUP[term]))) |>
  dplyr::group_by(run_id, term) |>
  dplyr::summarise(pct_yr = sum(pct_yr), .groups = "drop") |>
  dplyr::bind_rows(dec |> dplyr::filter(term == "Total") |> dplyr::select(run_id, term, pct_yr))

# Rows: drivers header + 2 rows, materials header + 4 rows, total (S25 layout rules)
grp_b <- stats::setNames(dplyr::if_else(F5B_ORDER %in% c("Population", "GDP per capita"), "drivers", "materials"), F5B_ORDER)
header_b <- c("drivers" = "2024 → 2060", "materials" = "Intensity and circularity")
cursor <- 0
row_y_b <- c()
header_y_b <- c()
sep_y_b <- c()
for (i in seq_along(F5B_ORDER)) {
  g <- grp_b[[F5B_ORDER[i]]]
  if (i == 1 || g != grp_b[[F5B_ORDER[i - 1]]]) {
    if (i > 1) sep_y_b <- c(sep_y_b, cursor)
    header_y_b[g] <- cursor - HEADER_GAP / 2
    cursor <- cursor - HEADER_GAP
  }
  row_y_b[F5B_ORDER[i]] <- cursor - 0.5
  cursor <- cursor - 1
}
sep_y_b <- c(sep_y_b, cursor)
row_y_b["Total"] <- cursor - 0.75

# `med` holds the MEAN contribution, so the cascade ends on Total (as in S25)
casc_b <- dec_b |>
  dplyr::filter(term != "Total") |>
  dplyr::group_by(term) |>
  dplyr::summarise(med = mean(pct_yr), .groups = "drop") |>
  dplyr::mutate(term = factor(term, levels = F5B_ORDER)) |>
  dplyr::arrange(term) |>
  dplyr::mutate(end = cumsum(med), start = dplyr::lag(end, default = 0), term = as.character(term), sign = dplyr::if_else(med >= 0, "adds", "reduces"))
casc_b <- dplyr::bind_rows(
  casc_b,
  tibble::tibble(term = "Total", med = mean(dec_b$pct_yr[dec_b$term == "Total"])) |> dplyr::mutate(start = 0, end = med, sign = "total")
) |>
  dplyr::mutate(y = row_y_b[term], next_y = dplyr::lead(y))
rng_b <- dec_b |>
  dplyr::group_by(term) |>
  dplyr::summarise(mn = min(pct_yr), q25 = stats::quantile(pct_yr, 0.25), md = stats::median(pct_yr), q75 = stats::quantile(pct_yr, 0.75), mx = max(pct_yr), .groups = "drop") |>
  dplyr::inner_join(casc_b |> dplyr::select(term, start, end, y), by = "term") |>
  dplyr::mutate(dplyr::across(c(mn, q25, md, q75, mx), \(v) start + v), mn = pmax(mn, X_LIM_S25[1]), mx = pmin(mx, X_LIM_S25[2]), y_mid = y - HALF / 2)
# Historical diamonds (HIST_A-HIST_B), shifted to the bar's start like the box
hist_b <- hist_terms_all |>
  dplyr::inner_join(casc_b |> dplyr::select(term, start, y), by = "term") |>
  dplyr::mutate(x = start + hist, y_mid = y - HALF / 2) |>
  dplyr::filter(x >= X_LIM_S25[1], x <= X_LIM_S25[2])
lab_b <- dplyr::bind_rows(
  tibble::tibble(
    y = row_y_b,
    label = dplyr::if_else(names(row_y_b) == "Total", "Total growth (%/yr)", names(row_y_b)),
    col = dplyr::if_else(names(row_y_b) %in% c("Population", "GDP per capita", "Total"), "grey15", unname(PALETTE_MATERIAL_GROUPS[names(row_y_b)])),
    face = dplyr::if_else(names(row_y_b) == "Total", "bold", "plain")
  ),
  tibble::tibble(y = header_y_b, label = header_b[names(header_y_b)], col = "grey15", face = "bold")
)

p_b_alt2 <- ggplot() +
  geom_vline(xintercept = 0, linewidth = 0.35, colour = "grey20") +
  geom_hline(yintercept = sep_y_b, colour = "black", linewidth = 0.3) +
  geom_segment(
    data = casc_b |> dplyr::filter(!term %in% c(F5B_ORDER[length(F5B_ORDER)], "Total")),
    aes(x = end, xend = end, y = y, yend = next_y + HALF), colour = "grey60", linewidth = 0.25, linetype = "dashed"
  ) +
  # bottom half: min-max line + 25-75% box, median line (= bar end)
  geom_segment(data = rng_b, aes(x = mn, xend = mx, y = y_mid, yend = y_mid), colour = "grey45", linewidth = 0.3) +
  geom_rect(data = rng_b, aes(xmin = q25, xmax = q75, ymin = y_mid - HALF * 0.25, ymax = y_mid + HALF * 0.25), fill = "grey75", colour = "grey35", linewidth = 0.15) +
  geom_segment(data = rng_b, aes(x = md, xend = md, y = y_mid - HALF * 0.25, yend = y_mid + HALF * 0.25), colour = "black", linewidth = 0.4) +
  geom_point(data = hist_b, aes(x = x, y = y_mid), shape = 23, size = 1.3, stroke = 0.3, fill = HIST_FILL, colour = "black") +
  # direct label of the historical diamond, in its colour: just above and left of the
  # Biomass diamond, between the zero line and the Biomass bar
  annotate("text", x = 0.08, y = row_y_b[["Biomass"]] + HALF, label = sprintf("%d-%d", HIST_A, HIST_B), hjust = 0, colour = HIST_FILL, fontface = "bold", size = pb_annot_size("largeFont", 8)) +
  # top half: mean contribution bar
  geom_rect(data = casc_b, aes(xmin = pmin(start, end), xmax = pmax(start, end), ymin = y + 0.02, ymax = y + HALF, fill = sign), colour = "black", linewidth = 0.15) +
  geom_segment(data = casc_b, aes(x = end, xend = end, y = y + 0.02, yend = y + HALF), colour = "black", linewidth = 0.4) +
  geom_text(
    data = casc_b, aes(
      x = pmax(start, end), y = y + HALF / 2,
      label = dplyr::if_else(abs(med) < 0.005, "0.00%", sprintf("%+.2f%%", med)), colour = dplyr::if_else(abs(med) < 0.005, "zero", sign)
    ),
    hjust = -0.2, size = pb_annot_size("largeFont", 8), fontface = "bold"
  ) +
  geom_text(
    data = lab_b, aes(x = X_LIM_S25[1] - 0.015 * diff(X_LIM_S25), y = y, label = label),
    colour = lab_b$col, fontface = lab_b$face, size = pb_annot_size("largeFont", 8), hjust = 1
  ) +
  scale_fill_manual(values = SIGN_COLS, guide = "none") +
  scale_colour_manual(values = SIGN_COLS, guide = "none") +
  scale_y_continuous(breaks = NULL) +
  scale_x_continuous(breaks = seq(-2, 5), labels = function(x) ifelse(x %% 2 == 0, sprintf("%+.0f%%", x), "")) +
  coord_cartesian(xlim = X_LIM_S25, ylim = c(row_y_b[["Total"]] - HALF - 0.1, 0.1), expand = FALSE, clip = "off") +
  labs(title = "All materials", x = "Contribution to growth, 2024-2060 (%/yr)", y = NULL) +
  theme_pb_large() +
  theme(
    axis.ticks.y = element_blank(),
    axis.title.x = element_text(hjust = 1),
    panel.grid = element_blank(),
    plot.margin = margin(t = 4, r = 8, b = 4, l = 95, unit = "pt"),
    plot.tag.location = "panel",
    plot.tag.position = c(0.96, 0.94)
  )

# Panel b (right of panel a): each material's share of world primary consumption
# in 2024 and FORECAST_END, in the design of SI S08 -- one mini panel per material,
# one bar per year (mean of the per-run shares), line below each bar = whole
# range (min-max) of the per-run share (FORECAST_END only).
B_BAR <- c(lo = -0.05, hi = 0.35) # bar extent around the row position (row units)
B_WHISK_Y <- -0.2 # range line offset below the row position
share_df <- density_df |>
  dplyr::filter(material %in% MAT_LEVELS) |>
  dplyr::group_by(run_id) |>
  dplyr::mutate(s_a = total_Gt_2024 / sum(total_Gt_2024), s_b = total_Gt / sum(total_Gt)) |>
  dplyr::ungroup() |>
  dplyr::select(run_id, material, s_a, s_b) |>
  tidyr::pivot_longer(c(s_a, s_b), names_to = "yr", values_to = "s") |>
  dplyr::group_by(material, yr) |>
  dplyr::summarise(share = mean(s), q_lo = min(s), q_hi = max(s), .groups = "drop") |>
  dplyr::mutate(
    year = dplyr::if_else(yr == "s_a", 2024L, as.integer(FORECAST_END)),
    y = dplyr::if_else(yr == "s_a", 2, 1), # 2024 on top
    material = factor(material, levels = MAT_LEVELS)
  )
KEY_SIZE <- pb_annot_size("largeFont", 8)
p_share <- ggplot(share_df) +
  geom_rect(aes(xmin = 0, xmax = share, ymin = y + B_BAR[["lo"]], ymax = y + B_BAR[["hi"]], fill = material), colour = "black", linewidth = 0.15) +
  geom_segment(data = share_df |> dplyr::filter(year != 2024L), aes(x = q_lo, xend = q_hi, y = y + B_WHISK_Y, yend = y + B_WHISK_Y), colour = "grey45", linewidth = 0.3) + # same line as the min-max line of the box plots
  geom_text(aes(x = share, y = y + (B_BAR[["lo"]] + B_BAR[["hi"]]) / 2, label = paste0(round(share * 100), "%")), hjust = -0.2, size = KEY_SIZE) +
  # material name as the mini-panel title, in its colour (two lines: the panels are narrow)
  geom_text(
    data = tibble::tibble(material = factor(MAT_LEVELS, levels = MAT_LEVELS)),
    aes(x = 0, y = 2.65, label = sub(" ", "\n", material), colour = material), hjust = 0, vjust = 0, lineheight = 0.9, fontface = "bold", size = KEY_SIZE
  ) +
  scale_fill_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  scale_colour_manual(values = PALETTE_MATERIAL_GROUPS, guide = "none") +
  # shared 0-70% axis: the four shares are parts of one total, and three tick labels fit the narrow panels
  scale_x_continuous(limits = c(0, 0.7), breaks = c(0, 0.25, 0.5), labels = scales::label_percent(accuracy = 1), expand = c(0, 0)) +
  scale_y_continuous(breaks = c(2, 1), labels = c("2024", FORECAST_END), limits = c(0.6, 3.4), expand = c(0, 0)) +
  facet_wrap(~material, nrow = 1) +
  coord_cartesian(clip = "off") +
  labs(x = "Share of material use", y = NULL, tag = "b") +
  theme_pb_large() +
  theme(
    panel.border = element_blank(), panel.background = element_blank(), panel.grid = element_blank(),
    strip.text = element_blank(), strip.background = element_blank(),
    axis.line.x = element_line(colour = "black", linewidth = 0.3), axis.line.y = element_blank(), axis.ticks.y = element_blank(),
    panel.spacing.x = unit(5, "pt"),
    plot.margin = margin(t = 2, r = 4, b = 2, l = 2, unit = "pt"),
    plot.tag.position = c(0.03, 0.93) # top-left, above the year labels
  )

# Side plot right of panel a: boxplot key at the bottom, panel b inset above it.
# Same margins as the cascade panels, so its box lines up with panel d below; the
# key also draws in the left margin (clip off). Coordinates are approx. cm: x = 0
# at the box's left edge.
p_side <- ggplot() +
  annotate("rect", xmin = -2.2, xmax = -0.6, ymin = 0.35, ymax = 0.65, fill = SIGN_COLS[["total"]], colour = "black", linewidth = 0.15) +
  annotate("text", x = -0.45, y = 0.5, label = "Bar: mean", hjust = 0, size = KEY_SIZE) +
  annotate("point", x = 1.75, y = 0.5, shape = 23, size = 1.3, stroke = 0.3, fill = HIST_FILL, colour = "black") +
  annotate("text", x = 1.95, y = 0.5, label = sprintf("Historical, %d-%d", HIST_A, HIST_B), hjust = 0, size = KEY_SIZE) +
  annotate("segment", x = -2.9, xend = 0.9, y = 0.05, yend = 0.05, colour = "grey45", linewidth = 0.3) +
  annotate("rect", xmin = -1.7, xmax = -0.1, ymin = -0.07, ymax = 0.17, fill = "grey75", colour = "grey35", linewidth = 0.15) +
  annotate("segment", x = -0.75, xend = -0.75, y = -0.07, yend = 0.17, colour = "black", linewidth = 0.4) +
  annotate("segment", x = -0.75, xend = -0.75, y = -0.07, yend = -0.59, colour = "grey45", linewidth = 0.2) +
  annotate("text", x = c(-2.9, -1.7, -0.1, 0.9), y = -0.35, label = c("Min", "P25", "P75", "Max"), size = KEY_SIZE) +
  annotate("text", x = -0.75, y = -0.77, label = "Median", size = KEY_SIZE) +
  coord_cartesian(xlim = c(0, 5.3), ylim = c(0, 3), expand = FALSE, clip = "off") +
  theme_void() +
  theme(plot.margin = margin(t = 4, r = 8, b = 4, l = 95, unit = "pt"))
p_side <- p_side + patchwork::inset_element(p_share, left = 0.02, bottom = 0.37, right = 1, top = 1, align_to = "full")

# Main Figure 3: three rows -- a All materials | b material shares + boxplot key,
# c Biomass | d Fossil fuels, e Metal ores | f Non-metallic minerals. Row height =
# |y of its Total row| + title / tick / x-title overhead (6 units), so one y unit
# is the same height in every panel.
# Tags inside each panel, inset 0.75 y units from its top (same absolute inset)
h_r1 <- abs(row_y_b[["Total"]]) + 6
h_r2 <- abs(s25_parts[["Biomass"]]$row_y[["Total"]]) + 6
h_r3 <- abs(s25_parts[["Metal ores"]]$row_y[["Total"]]) + 6
TAG_INSET <- 0.75
tag_y_b <- 1 - TAG_INSET / (abs(row_y_b[["Total"]]) + HALF + 0.2)
tag_y_r2 <- 1 - TAG_INSET / (abs(s25_parts[["Biomass"]]$row_y[["Total"]]) + HALF + 0.2)
tag_y_r3 <- 1 - TAG_INSET / (abs(s25_parts[["Metal ores"]]$row_y[["Total"]]) + HALF + 0.2)
fig6_row1 <- patchwork::wrap_plots(
  p_b_alt2 + labs(tag = "a") + theme(plot.tag.position = c(0.96, tag_y_b)),
  p_side,
  ncol = 2
)
fig6_row2 <- patchwork::wrap_plots(
  p_s25[["Biomass"]] + labs(tag = "c") + theme(plot.tag.position = c(0.96, tag_y_r2)),
  p_s25[["Fossil fuels"]] + labs(tag = "d") + theme(plot.tag.position = c(0.96, tag_y_r2)),
  ncol = 2
)
# Panel f has no ore-grade section: shorter than panel e, top-aligned with it (sections
# line up), blank spacer below (same height per y unit)
box_d <- abs(s25_parts[["Metal ores"]]$row_y[["Total"]]) + HALF + 0.2
box_e <- abs(s25_parts[["Non-metallic minerals"]]$row_y[["Total"]]) + HALF + 0.2
fig6_row3 <- patchwork::wrap_plots(
  p_s25[["Metal ores"]] + labs(tag = "e") + theme(plot.tag.position = c(0.96, tag_y_r3)),
  patchwork::wrap_plots(
    p_s25[["Non-metallic minerals"]] + labs(tag = "f") + theme(plot.tag.position = c(0.96, 1 - TAG_INSET / box_e)),
    patchwork::plot_spacer(),
    ncol = 1, heights = c(box_e, box_d - box_e - 3.3) # 3.3 units: panel e's own x axis + title, which sit inside this column
  ),
  ncol = 2
)
fig5_alt2 <- patchwork::wrap_plots(fig6_row1, fig6_row2, fig6_row3, ncol = 1, heights = c(h_r1, h_r2, h_r3)) &
  theme(plot.tag = element_text(face = "bold"))
FIG6_H_CM <- round(0.33 * (h_r1 + h_r2 + h_r3), 1) # ~0.33 cm per row unit, as in the earlier layout
ggsave("Figures/Fig3 - Decomposition.png", fig5_alt2, units = "cm", dpi = 600, width = 17.4, height = FIG6_H_CM)
ggsave("Figures/SVG/Fig3 - Decomposition.svg", fig5_alt2, units = "cm", width = 17.4, height = FIG6_H_CM)
group_svg_layers("Figures/SVG/Fig3 - Decomposition.svg")
cat(sprintf("  Saved: Figures/Fig3 - Decomposition.png, Figures/SVG/Fig3 - Decomposition.svg (17.4 x %.1f cm)\n", FIG6_H_CM))

# Save figure data (main Figure 3): a = all-materials cascade; c-f = per-material
# cascades (c biomass, d fossil fuels, e metal ores, f non-metallic minerals); b = material shares.
# Cascade files: mean contribution (bar), cascade start/end, and the run
# distribution (min, p25, median, p75, max), shifted to the bar's start as drawn
dir.create("Figures/RawData/", showWarnings = FALSE, recursive = TRUE)
readr::write_csv(
  casc_b |>
    dplyr::select(term, mean_pct_yr = med, cascade_start = start, cascade_end = end) |>
    dplyr::left_join(rng_b |> dplyr::select(term, min = mn, p25 = q25, median = md, p75 = q75, max = mx), by = "term") |>
    dplyr::left_join(hist_terms_all |> dplyr::select(term, historical_1970_2024_pct_yr = hist), by = "term"),
  "Figures/RawData/fig3a.csv"
)
readr::write_csv(share_df |> dplyr::select(material, year, share, q_lo, q_hi), "Figures/RawData/fig3b.csv")
FIG6_MAT_TAG <- c("Biomass" = "c", "Fossil fuels" = "d", "Metal ores" = "e", "Non-metallic minerals" = "f")
for (m in names(FIG6_MAT_TAG)) {
  readr::write_csv(
    s25_parts[[m]]$casc |>
      dplyr::select(term, mean_pct_yr = med, cascade_start = start, cascade_end = end) |>
      dplyr::left_join(s25_parts[[m]]$rng |> dplyr::select(term, min = mn, p25 = q25, median = md, p75 = q75, max = mx), by = "term") |>
      dplyr::left_join(s25_parts[[m]]$edge |> dplyr::select(term, min_beyond_window = mn_true), by = "term") |>
      dplyr::left_join(hist_terms |> dplyr::filter(material == m) |> dplyr::select(term, historical_1970_2024_pct_yr = hist), by = "term"),
    paste0("Figures/RawData/fig3", FIG6_MAT_TAG[[m]], ".csv")
  )
}
cat("  Saved: Figures/RawData/fig3{a..f}.csv\n")



cat("=== Figure 3 - Decomposition done ===\n")

# EoF
