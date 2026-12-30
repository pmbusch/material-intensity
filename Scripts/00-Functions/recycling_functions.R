## =============================================================================
## Scripts/00-Functions/recycling_functions.R
## Recycling and downcycling rates: the 2024 regional table, the sampled 2060
## endpoint and the pooling of rates over regions and metals. Shared by the
## simulation (04-Simulation/03-RunSimulations.R) and the figures
## (05-Figures/Figure 4 - Contours-GrowthRate.R), so both use the same rates.
##
## Functions exported:
##   read_recycling_now(file)
##   recycling_endpoint(rate_now, u, central, max)
##   pool_recycling_rates(rates, weights, by)
## =============================================================================

# -- 2024 rates of the regional table ---------------------------------------------
# file: Inputs/Recycling_Assumptions.xlsx (RECYCLING_FILE). Fe from Recycling_rate_Fe;
# Cu, Al and other non-Fe from their EOL-RR columns (sheet Recycling_EOL);
# non-metallic minerals from the sheet Downcycling (one rate per region, shared by
# residential, non-residential, civil engineering and roads).
# Returns a tibble: region, material_group (metal_fe, metal_cu, metal_al,
# metal_othernonfe, nonmetallic_minerals), rate_now
read_recycling_now <- function(file) {
  recycling_raw <- readxl::read_excel(file, sheet = "Recycling_EOL") |>
    dplyr::filter(!stringr::str_detect(Region, "—"))
  if (!"OtherNonFE EOL-RR" %in% names(recycling_raw)) {
    stop("Recycling_Assumptions.xlsx (sheet Recycling_EOL) is missing column OtherNonFE EOL-RR")
  }
  downcycling_raw <- readxl::read_excel(file, sheet = "Downcycling") |>
    dplyr::filter(!stringr::str_detect(Region, "—"))
  dplyr::bind_rows(
    recycling_raw |> dplyr::transmute(region = Region, material_group = "metal_fe", rate_now = Recycling_rate_Fe),
    recycling_raw |> dplyr::transmute(region = Region, material_group = "metal_cu", rate_now = `Copper EOL-RR`),
    recycling_raw |> dplyr::transmute(region = Region, material_group = "metal_al", rate_now = `Aluminum EOL-RR`),
    recycling_raw |> dplyr::transmute(region = Region, material_group = "metal_othernonfe", rate_now = `OtherNonFE EOL-RR`),
    downcycling_raw |> dplyr::transmute(region = Region, material_group = "nonmetallic_minerals", rate_now = `Downcycling rate`)
  )
}

# -- Sampled endpoint of a region's rate --------------------------------------------
# Never below the region's 2024 rate: mid_r = max(central, rate_now),
# hi_r = max(max, rate_now); u < 0.5 maps rate_now -> mid_r, u >= 0.5 maps
# mid_r -> hi_r (the workbook min is not used). Vectorised over rate_now and u.
recycling_endpoint <- function(rate_now, u, central, max) {
  mid_r <- pmax(central, rate_now)
  hi_r <- pmax(max, rate_now)
  dplyr::if_else(u < 0.5, rate_now + 2 * u * (mid_r - rate_now), mid_r + 2 * (u - 0.5) * (hi_r - mid_r))
}

# -- Pooled rate ---------------------------------------------------------------------
# Weighted mean of rates over the rows of each group of `by`.
# rates:   region, material_group, rate (+ the columns named in `by`)
# weights: region, material_group, outflow_2024_Mt (2024 end-of-life outflow of the
#          model's base year; Parameters/Simulation/recycling_pool_weights.csv)
# Returns a tibble: the `by` columns and rate
pool_recycling_rates <- function(rates, weights, by = character(0)) {
  rates |>
    dplyr::inner_join(weights |> dplyr::select(region, material_group, outflow_2024_Mt), by = c("region", "material_group")) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(rate = sum(rate * outflow_2024_Mt) / sum(outflow_2024_Mt), .groups = "drop")
}
