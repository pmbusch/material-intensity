## =============================================================================
## Figure 3 - Historical - PrepareData.R  (run for "Figure 3 - Decomposition.R" and "Figure 3 - Region.R")
## Historical growth decomposition, HIST_A-HIST_B (1970-2024): the diamonds of
## main Figure 3 (world) and Extended Data Figure 3 (by region).
## Same LMDI identities as the projection, on observed totals in HIST_A and
## HIST_B, in %/yr (terms rescaled to the CAGR, as the projection):
##   biomass / fossil: UNEP DMC by sub-material; metals / minerals: historical DSM on
##   the model basis (hist_flows_model_basis.csv, flows in ore equivalent; x grade =
##   metal mass) and the historical stock by end use.
## Not available: power sector (historically inside civil infrastructure), gold ore.
## Recycling / downcycling: the model-basis flows hold the recovery rate at its 2024
## value in every year, so HIST_A is ASSUMED instead: recovered share of end-of-life
## waste in HIST_A = HIST_REC_RATE_1970, all of it used as secondary supply, which
## sets HIST_A primary = inflow - rate x outflow for every term (weights and totals
## included). Absorption caps: assumed unchanged (terms at 0).
## Reads: Parameters/UNEP-Materials/materials_region_DMC.csv,
##   Results/MC/hist_flows_model_basis.csv,
##   Parameters/Intermediate/flow_trajectory_subenduse.csv (grade),
##   Parameters/Intermediate/stock_trajectory_subenduse.csv,
##   Parameters/Worldbank-GDP/gdp_world.csv, gdp_region.csv,
##   Parameters/UN-Population/population_world_historical.csv, population_region_historical.csv
## Writes: Parameters/Intermediate/Figure5_Historical_World.csv (panel, term, hist, year_a, year_b)
##         Parameters/Intermediate/Figure5_Historical_Region.csv (region, term, hist, year_a, year_b)
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")

cat("=== Figure 3 - Historical - Prepare Data ===\n\n")

HIST_A <- 1970L
HIST_B <- 2024L
T_HIST <- HIST_B - HIST_A
# Recovered share of end-of-life waste in HIST_A (assumption), per stock material
HIST_REC_RATE_1970 <- c("Metal_Fe" = 0.45, "Metal_Cu" = 0.50, "Metal_Al" = 0.35, "Metal_OtherNonFe" = 0, "Non-metallic minerals" = 0)
HIST_BIO <- c("Crops", "Crop Residues", "Grazed biomass and fodder crops", "Wood")
HIST_FOS <- c("Coal", "Petroleum", "Natural Gas")
ZERO_FLOOR <- 1e-10 # small-value strategy for the regional logs (as "Figure 3 - Region - PrepareData.R")


# STEP 1: Load historical data (by region) ------------------------------------------

cat("STEP 1: Load historical data\n")

gdp_hist <- read_csv("Parameters/Worldbank-GDP/gdp_world.csv", show_col_types = FALSE)
pop_hist <- read_csv("Parameters/UN-Population/population_world_historical.csv", show_col_types = FALSE)
GDP_H <- c(a = gdp_hist$GDP_PPP2021USD[gdp_hist$year == HIST_A], b = gdp_hist$GDP_PPP2021USD[gdp_hist$year == HIST_B])
POP_H <- c(a = pop_hist$population[pop_hist$year == HIST_A], b = pop_hist$population[pop_hist$year == HIST_B])

# Flow components (biomass, fossil fuels): one per sub-material, as Figure 2
dmc <- read_csv("Parameters/UNEP-Materials/materials_region_DMC.csv", show_col_types = FALSE) |>
  dplyr::filter(year %in% c(HIST_A, HIST_B)) |>
  dplyr::mutate(
    comp = dplyr::case_when(
      material_category %in% c(HIST_BIO, HIST_FOS) ~ material_category,
      material_category %in% c("Wild catch and harvest", "Non-wild animal products", "Products mainly from biomass nec.") ~ "Other biomass",
      material_category %in% c("Oil shale and tar sands", "Refined fossil fuels mainly for fuel e.g. LPG gasoline diesel", "Other products mainly from fossil fuels e.g. plastics") ~ "Other fossil fuels"
    ),
    material = dplyr::if_else(comp %in% c(HIST_BIO, "Other biomass"), "Biomass", "Fossil fuels"),
    yr = dplyr::if_else(year == HIST_A, "a", "b")
  ) |>
  dplyr::filter(!is.na(comp)) |>
  dplyr::group_by(region = Region, material, comp, yr) |>
  dplyr::summarise(M = sum(DMC_Mt, na.rm = TRUE), .groups = "drop")

# Stock materials (metals, minerals): flows back to metal mass with the grade
hist_grade <- read_csv("Parameters/Intermediate/flow_trajectory_subenduse.csv", show_col_types = FALSE) |>
  dplyr::select(region = Region, material, sub_use, year, grade)
hist_sf <- read_csv("Results/MC/hist_flows_model_basis.csv", show_col_types = FALSE) |>
  dplyr::filter(year %in% c(HIST_A, HIST_B)) |>
  dplyr::left_join(hist_grade, by = c("region", "material", "sub_use", "year")) |>
  dplyr::mutate(yr = dplyr::if_else(year == HIST_A, "a", "b"))
if (anyNA(hist_sf$grade)) stop("Historical decomposition: missing grade in flow_trajectory_subenduse.csv")
if (!all(unique(hist_sf$material) %in% names(HIST_REC_RATE_1970))) stop("Historical decomposition: HIST_REC_RATE_1970 has no entry for: ", paste(setdiff(unique(hist_sf$material), names(HIST_REC_RATE_1970)), collapse = ", "))

hist_stock <- read_csv("Parameters/Intermediate/stock_trajectory_subenduse.csv", show_col_types = FALSE) |>
  dplyr::filter(year %in% c(HIST_A, HIST_B)) |>
  dplyr::mutate(yr = dplyr::if_else(year == HIST_A, "a", "b")) |>
  dplyr::rename(region = Region)

# World recycling rates in the model-basis flows (recovery rate held at its 2024 value in both years)
cat("  Model-basis world recycling rates:\n")
print(as.data.frame(
  hist_sf |>
    dplyr::group_by(material, year) |>
    dplyr::summarise(
      outflow_over_inflow = round(sum(outflow_Mt) / sum(inflow_Mt), 3),
      secondary_share_of_inflow = round(sum(secondary_Mt) / sum(inflow_Mt), 3),
      recovered_share_of_waste = round(sum(secondary_Mt + surplus_Mt) / sum(outflow_Mt), 3),
      .groups = "drop"
    )
))


# STEP 2: World decomposition (main Figure 3) ----------------------------------------

cat("STEP 2: World decomposition\n")

hist_flow <- dmc |>
  dplyr::group_by(material, comp, yr) |>
  dplyr::summarise(M = sum(M), .groups = "drop") |>
  tidyr::pivot_wider(names_from = yr, values_from = M, names_prefix = "M_") |>
  dplyr::filter(M_a > 0, M_b > 0)

# Stock components: one per metal type
hist_t <- hist_sf |>
  dplyr::mutate(comp = material, material = dplyr::if_else(material == "Non-metallic minerals", material, "Metal ores")) |>
  dplyr::group_by(material, comp, yr) |>
  dplyr::summarise(
    M = sum(primary_Mt), # metals: ore equivalent
    Prim = sum(primary_Mt * grade),
    In = sum(inflow_Mt * grade),
    InOre = sum(inflow_Mt),
    Out = sum(outflow_Mt * grade),
    OutOre = sum(outflow_Mt),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(names_from = yr, values_from = c(M, Prim, In, InOre, Out, OutOre)) |>
  # HIST_A primary from the assumed recovered share of waste (replaces the model-basis value)
  dplyr::mutate(
    M_a = InOre_a - unname(HIST_REC_RATE_1970[comp]) * OutOre_a,
    Prim_a = In_a - unname(HIST_REC_RATE_1970[comp]) * Out_a
  )
if (any(hist_t$Prim_a <= 0)) stop("Historical decomposition: HIST_REC_RATE_1970 x outflow exceeds the ", HIST_A, " world inflow for: ", paste(hist_t$comp[hist_t$Prim_a <= 0], collapse = ", "))
cat(sprintf("  Assumed %d world secondary share of inflow (recovered share x outflow / inflow):\n", HIST_A))
print(as.data.frame(hist_t |> dplyr::transmute(comp, recovered_share_of_waste = unname(HIST_REC_RATE_1970[comp]), secondary_share_of_inflow = round(1 - Prim_a / In_a, 3))))

hist_se <- hist_stock |>
  dplyr::group_by(comp = material, super_category, yr) |>
  dplyr::summarise(S = sum(stock_Mt, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = yr, values_from = S, names_prefix = "S_") |>
  dplyr::filter(S_a > 0, S_b > 0)
hist_t <- hist_t |>
  dplyr::left_join(hist_se |> dplyr::group_by(comp) |> dplyr::summarise(St_a = sum(S_a), St_b = sum(S_b), .groups = "drop"), by = "comp")

# Component weights within each material: L(I_c) / L(I_material), I = M / G
hist_k <- dplyr::bind_rows(hist_flow, hist_t |> dplyr::select(material, comp, M_a, M_b)) |>
  dplyr::group_by(material) |>
  dplyr::mutate(Mtot_a = sum(M_a), Mtot_b = sum(M_b)) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    d_int = log((M_b / GDP_H[["b"]]) / (M_a / GDP_H[["a"]])),
    d_tot = log((Mtot_b / GDP_H[["b"]]) / (Mtot_a / GDP_H[["a"]])),
    L_c = dplyr::if_else(abs(d_int) < 1e-10, M_a / GDP_H[["a"]], (M_b / GDP_H[["b"]] - M_a / GDP_H[["a"]]) / d_int),
    L_tot = dplyr::if_else(abs(d_tot) < 1e-10, Mtot_a / GDP_H[["a"]], (Mtot_b / GDP_H[["b"]] - Mtot_a / GDP_H[["a"]]) / d_tot),
    k = L_c / L_tot * 100 / T_HIST
  )

hist_terms <- dplyr::bind_rows(
  # M/G by sub-material
  hist_k |> dplyr::filter(material %in% c("Biomass", "Fossil fuels")) |> dplyr::transmute(material, term = paste0("M/G: ", comp), v = k * d_int),
  # stock turnover, recycling and ore grade, per metal type
  hist_t |>
    dplyr::inner_join(hist_k |> dplyr::select(comp, k), by = "comp") |>
    dplyr::transmute(
      material, comp,
      `Lifetime retirement rate` = k * log((Out_b / St_b) / (Out_a / St_a)),
      `Stock growth` = k * log((In_b / Out_b) / (In_a / Out_a)),
      rec = k * log((Prim_b / In_b) / (Prim_a / In_a)),
      grade = k * log((M_b / Prim_b) / (M_a / Prim_a))
    ) |>
    tidyr::pivot_longer(-c(material, comp), names_to = "term", values_to = "v") |>
    dplyr::filter(!(term == "grade" & material == "Non-metallic minerals")) |>
    dplyr::mutate(term = dplyr::case_when(
      term == "rec" & comp == "Metal_Fe" ~ "Ferrous recycling",
      term == "rec" & comp == "Metal_Cu" ~ "Cu recycling",
      term == "rec" & material == "Metal ores" ~ "Other non-Fe recycling", # Al + other non-Fe, merged as in the panel
      term == "rec" ~ "Downcycling rate", # minerals: caps assumed unchanged, so the whole change in Prim / In
      term == "grade" & comp == "Metal_Fe" ~ "Ferrous ore grade",
      term == "grade" & comp == "Metal_Cu" ~ "Cu ore grade",
      term == "grade" ~ "Other non-Fe ore grade", # Al + other non-Fe, merged as in the panel
      TRUE ~ term
    )) |>
    dplyr::select(material, term, v),
  # S/G by end use (same split as Alt1 PrepareData STEP 1b)
  hist_se |>
    dplyr::inner_join(hist_t |> dplyr::select(material, comp, St_a, St_b), by = "comp") |>
    dplyr::inner_join(hist_k |> dplyr::select(comp, k), by = "comp") |>
    dplyr::mutate(
      L_e = dplyr::if_else(abs(S_b - S_a) < 1e-12, S_a, (S_b - S_a) / (log(S_b) - log(S_a))),
      L_t = dplyr::if_else(abs(St_b - St_a) < 1e-12, St_a, (St_b - St_a) / (log(St_b) - log(St_a)))
    ) |>
    dplyr::group_by(comp) |>
    dplyr::mutate(L_sum = sum(L_e)) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      material,
      term = dplyr::recode(super_category, "buildings" = "S/G: Buildings", "civil_infrastructure" = "S/G: Civil infrastructure", .default = "S/G: Machinery & short-lived"),
      v = k * (L_e / L_t * log(S_b / S_a) - L_e / L_sum * log(GDP_H[["b"]] / GDP_H[["a"]]))
    ),
  # absorption caps: assumed unchanged
  tibble::tibble(material = "Non-metallic minerals", term = c("Absorption cap, buildings", "Absorption cap, civil"), v = 0),
  hist_k |> dplyr::distinct(material, d_tot) |> dplyr::transmute(material, term = "Total", v = 100 / T_HIST * d_tot)
) |>
  dplyr::group_by(material, term) |>
  dplyr::summarise(v = sum(v), .groups = "drop") |>
  # log rate -> CAGR of M/G, per material
  dplyr::group_by(material) |>
  dplyr::mutate(hist = v * (exp(v[term == "Total"] / 100) - 1) / (v[term == "Total"] / 100)) |>
  dplyr::ungroup() |>
  dplyr::select(material, term, hist)

# All-materials panel: population, GDP per capita, one term per material group, total
hist_all <- hist_k |>
  dplyr::distinct(material, Mtot_a, Mtot_b) |>
  dplyr::mutate(
    d_int = log((Mtot_b / GDP_H[["b"]]) / (Mtot_a / GDP_H[["a"]])),
    d_all = log((sum(Mtot_b) / GDP_H[["b"]]) / (sum(Mtot_a) / GDP_H[["a"]])),
    L_g = (Mtot_b / GDP_H[["b"]] - Mtot_a / GDP_H[["a"]]) / d_int,
    L_all = (sum(Mtot_b) / GDP_H[["b"]] - sum(Mtot_a) / GDP_H[["a"]]) / d_all,
    v = L_g / L_all * 100 / T_HIST * d_int
  )
HIST_ALL_TOTAL <- 100 / T_HIST * log(sum(hist_all$Mtot_b) / sum(hist_all$Mtot_a))
hist_terms_all <- dplyr::bind_rows(
  tibble::tibble(
    term = c("Population", "GDP per capita"),
    v = 100 / T_HIST * c(log(POP_H[["b"]] / POP_H[["a"]]), log((GDP_H[["b"]] / POP_H[["b"]]) / (GDP_H[["a"]] / POP_H[["a"]])))
  ),
  hist_all |> dplyr::transmute(term = material, v),
  tibble::tibble(term = "Total", v = HIST_ALL_TOTAL)
) |>
  dplyr::mutate(hist = v * (exp(HIST_ALL_TOTAL / 100) - 1) / (HIST_ALL_TOTAL / 100)) |>
  dplyr::select(term, hist)
cat(sprintf("  World historical decomposition %d-%d (%%/yr):\n", HIST_A, HIST_B))
print(as.data.frame(hist_terms |> dplyr::mutate(hist = round(hist, 2))))
print(as.data.frame(hist_terms_all |> dplyr::mutate(hist = round(hist, 2))))


# STEP 3: Regional decomposition (Extended Data Figure 3) ----------------------------
# Same identities and 16 terms as "Figure 3 - Region - PrepareData.R" STEP 3, on each
# region's own population, GDP and primary consumption in HIST_A and HIST_B.

cat("STEP 3: Regional decomposition\n")

reg_drv <- read_csv("Parameters/Worldbank-GDP/gdp_region.csv", show_col_types = FALSE) |>
  dplyr::filter(year %in% c(HIST_A, HIST_B)) |>
  dplyr::select(region = Region, year, reg_gdp = GDP_PPP2021USD) |>
  dplyr::left_join(
    read_csv("Parameters/UN-Population/population_region_historical.csv", show_col_types = FALSE) |>
      dplyr::select(region = Region, year, reg_pop = population),
    by = c("region", "year")
  ) |>
  dplyr::mutate(yr = dplyr::if_else(year == HIST_A, "a", "b")) |>
  dplyr::select(-year) |>
  tidyr::pivot_wider(names_from = yr, values_from = c(reg_gdp, reg_pop))

reg_flow <- dmc |>
  dplyr::mutate(grp = dplyr::if_else(material == "Biomass", "bio", "fos")) |>
  dplyr::group_by(region, grp, yr) |>
  dplyr::summarise(M = sum(M), .groups = "drop") |>
  tidyr::pivot_wider(names_from = yr, values_from = M, names_prefix = "M_")

reg_stock <- hist_sf |>
  dplyr::group_by(region, material, yr) |>
  dplyr::summarise(
    M = sum(primary_Mt),
    Prim = sum(primary_Mt * grade),
    In = sum(inflow_Mt * grade),
    InOre = sum(inflow_Mt),
    Out = sum(outflow_Mt * grade),
    OutOre = sum(outflow_Mt),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    hist_stock |> dplyr::group_by(region, material, yr) |> dplyr::summarise(S = sum(stock_Mt, na.rm = TRUE), .groups = "drop"),
    by = c("region", "material", "yr")
  ) |>
  tidyr::pivot_wider(names_from = yr, values_from = c(M, Prim, In, InOre, Out, OutOre, S)) |>
  dplyr::mutate(
    M_a = InOre_a - unname(HIST_REC_RATE_1970[material]) * OutOre_a,
    Prim_a = In_a - unname(HIST_REC_RATE_1970[material]) * Out_a,
    grp = dplyr::recode(material, "Metal_Fe" = "fe", "Metal_Cu" = "cu", "Metal_Al" = "al", "Metal_OtherNonFe" = "oth", "Non-metallic minerals" = "min")
  ) |>
  dplyr::select(-material, -InOre_a, -InOre_b, -OutOre_a, -OutOre_b)
cat(sprintf(
  "  (region, material) rows where the assumed %d recovered scrap exceeds the inflow (primary floored): %d\n",
  HIST_A, sum(reg_stock$Prim_a <= 0)
))

# Zeros and negatives replaced by 1e-10 Mt so the log terms stay finite (Ang & Liu 2007)
reg_raw <- dplyr::bind_rows(reg_flow, reg_stock) |>
  dplyr::left_join(reg_drv, by = "region") |>
  dplyr::filter(!(M_a <= 0 & M_b <= 0)) |>
  dplyr::mutate(dplyr::across(c(M_a, M_b, Prim_a, Prim_b, In_a, In_b, S_a, S_b, Out_a, Out_b), \(v) pmax(v, ZERO_FLOOR)))

reg_dec <- reg_raw |>
  dplyr::group_by(region) |>
  dplyr::mutate(Mtot_a = sum(M_a), Mtot_b = sum(M_b)) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    I_a = M_a / reg_gdp_a,
    I_b = M_b / reg_gdp_b,
    Itot_a = Mtot_a / reg_gdp_a,
    Itot_b = Mtot_b / reg_gdp_b,
    L_g = dplyr::if_else(abs(log(I_b / I_a)) < 1e-10, I_a, (I_b - I_a) / log(I_b / I_a)),
    L_tot = dplyr::if_else(abs(log(Itot_b / Itot_a)) < 1e-10, Itot_a, (Itot_b - Itot_a) / log(Itot_b / Itot_a)),
    k = L_g / L_tot * 100 / T_HIST,
    d_pop = log(reg_pop_b / reg_pop_a),
    d_gpc = log((reg_gdp_b / reg_pop_b) / (reg_gdp_a / reg_pop_a)),
    d_int = log((M_b / reg_gdp_b) / (M_a / reg_gdp_a)), # flows: M/G
    d_sg = log((S_b / reg_gdp_b) / (S_a / reg_gdp_a)), # stocks: S/G
    d_ret = log((Out_b / S_b) / (Out_a / S_a)), # stocks: lifetime retirement rate
    d_sgr = log((In_b / Out_b) / (In_a / Out_a)), # stocks: stock growth
    d_sec = log((Prim_b / In_b) / (Prim_a / In_a)), # stocks: primary share of inflow
    d_ore = log((M_b / Prim_b) / (M_a / Prim_a)) # metals: ore per t metal (1 / grade)
  )

met <- c("fe", "cu", "al", "oth")
nfe <- c("cu", "al", "oth")
reg_terms <- reg_dec |>
  dplyr::group_by(region) |>
  dplyr::summarise(
    `Population` = 100 / T_HIST * dplyr::first(d_pop),
    `GDP per capita` = 100 / T_HIST * dplyr::first(d_gpc),
    `Biomass per GDP` = sum((k * d_int)[grp == "bio"]),
    `Fossil fuels per GDP` = sum((k * d_int)[grp == "fos"]),
    `Metal stock per GDP` = sum((k * d_sg)[grp %in% met]),
    `Mineral stock per GDP` = sum((k * d_sg)[grp == "min"]),
    `Metal lifetime retirement rate` = sum((k * d_ret)[grp %in% met]),
    `Metal stock growth` = sum((k * d_sgr)[grp %in% met]),
    `Mineral lifetime retirement rate` = sum((k * d_ret)[grp == "min"]),
    `Mineral stock growth` = sum((k * d_sgr)[grp == "min"]),
    `Ferrous recycling` = sum((k * d_sec)[grp == "fe"]),
    `Non-ferrous recycling` = sum((k * d_sec)[grp %in% nfe]),
    `Mineral downcycling rate` = sum((k * d_sec)[grp == "min"]), # caps assumed unchanged
    `Mineral absorption caps` = 0,
    `Fe ore grade` = sum((k * d_ore)[grp == "fe"]),
    `Non-Fe ore grade` = sum((k * d_ore)[grp %in% nfe]),
    Total = 100 / T_HIST * log(dplyr::first(Mtot_b) / dplyr::first(Mtot_a)),
    .groups = "drop"
  ) |>
  # log growth -> CAGR: every term of a region scaled by CAGR / log rate
  dplyr::mutate(
    cagr_scale = dplyr::if_else(abs(Total) < 1e-12, 1, (exp(Total / 100) - 1) / (Total / 100)),
    dplyr::across(-c(region, cagr_scale), \(v) v * cagr_scale)
  ) |>
  dplyr::select(-cagr_scale)

# Identity check per region
reg_terms$resid <- reg_terms$Total - rowSums(reg_terms[, setdiff(names(reg_terms), c("region", "Total"))])
cat(sprintf("  Regional historical decomposition %d-%d (%%/yr; resid = Total - sum of terms):\n", HIST_A, HIST_B))
print(as.data.frame(reg_terms |> dplyr::mutate(dplyr::across(-region, \(v) round(v, 2)))))
reg_long <- reg_terms |>
  dplyr::select(-resid) |>
  tidyr::pivot_longer(-region, names_to = "term", values_to = "hist")


# STEP 4: Save -----------------------------------------------------------------------

readr::write_csv(
  dplyr::bind_rows(
    hist_terms_all |> dplyr::mutate(panel = "All materials"),
    hist_terms |> dplyr::rename(panel = material)
  ) |>
    dplyr::select(panel, term, hist) |>
    dplyr::mutate(year_a = HIST_A, year_b = HIST_B),
  "Parameters/Intermediate/Figure5_Historical_World.csv"
)
readr::write_csv(reg_long |> dplyr::mutate(year_a = HIST_A, year_b = HIST_B), "Parameters/Intermediate/Figure5_Historical_Region.csv")
cat("  Saved: Parameters/Intermediate/Figure5_Historical_World.csv, Figure5_Historical_Region.csv\n")

cat("=== Figure 3 - Historical - Prepare Data done ===\n")

# EoF
