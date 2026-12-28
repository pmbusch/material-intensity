## =============================================================================
## 03b-RunGroupSimulations.R
## Exploratory set of 1,000 extra runs in ten ambition deciles (100 runs each).
## Builds its own draws and calls the Monte Carlo runner (03-RunSimulations.R)
## with them: the model code lives only there.
##   Decile d (1..10) = each parameter drawn inside [(d-1)/10, d/10] of its range,
##   on the scale where low = favourable for material use (decile 1 = lowest
##   material use, decile 10 = highest).
##   ssp_u: full range, the same 100 values in every decile.
##   lifetime_k_<sub_use> (8 Weibull shapes): full range in every decile (no clear direction).
##   lifetime_mean_<sub_use> (8 mean lifetimes): favourable at a high draw.
##
## Reads:  Parameters/Simulation/mc_input_matrix.csv (column names only)
## Writes: Parameters/Simulation/mc_input_matrix_ambition.csv (draws),
##         Results/MC_Ambition/mc_ambition_run_map.csv (run_id, decile),
##         Results/MC_Ambition/ (all outputs of 03-RunSimulations.R)
## Figure: Scripts/98-Exploratory/29-AmbitionDeciles.R
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

GROUP_MATRIX <- "Parameters/Simulation/mc_input_matrix_ambition.csv"
GROUP_OUT_DIR <- "Results/MC_Ambition"

# Decile draws ------------------------------------------------------------------

N_GROUP <- 100L # runs per decile
# Sub-range of each parameter's draw per decile, on the scale where low = favourable
GROUP_RANGES <- tibble::tibble(decile = 1:10, u_lo = (decile - 1) / 10, u_hi = decile / 10)

# Same columns as the main matrix (01-Sampling.R)
lhs_col_names <- setdiff(names(readr::read_csv("Parameters/Simulation/mc_input_matrix.csv", n_max = 1, show_col_types = FALSE)), "run_id")
# Full range in every decile
cols_full <- c("ssp_u", lhs_col_names[stringr::str_starts(lhs_col_names, "lifetime_k_")])
# Low draw = lower material use: intensities, the recycling convergence year and
# the per-capita ceiling on construction stock (a low ceiling is favourable).
# All other restricted columns (recycling, downcycling, secondary room shares,
# ore grades, mean lifetimes) are favourable at a HIGH draw -> 1 - draw
cols_low_opt <- lhs_col_names[stringr::str_starts(lhs_col_names, "intensity_") | lhs_col_names %in% c("recyc_convergence_yr", "stock_pc_cap_construction")]

set.seed(GLOBAL_SEED)
ssp_u_shared <- as.numeric(lhs::randomLHS(n = N_GROUP, k = 1)) # same GDP / population draws in every decile

group_matrices <- list()
for (i in seq_len(nrow(GROUP_RANGES))) {
  lhs_g <- lhs::randomLHS(n = N_GROUP, k = length(lhs_col_names))
  colnames(lhs_g) <- lhs_col_names
  for (p in setdiff(lhs_col_names, cols_full)) {
    u_opt <- GROUP_RANGES$u_lo[i] + lhs_g[, p] * (GROUP_RANGES$u_hi[i] - GROUP_RANGES$u_lo[i])
    lhs_g[, p] <- if (p %in% cols_low_opt) u_opt else 1 - u_opt
  }
  lhs_g[, "ssp_u"] <- ssp_u_shared
  group_matrices[[i]] <- tibble::as_tibble(lhs_g) |> dplyr::mutate(decile = GROUP_RANGES$decile[i])
}
mc_groups <- dplyr::bind_rows(group_matrices) |>
  dplyr::mutate(run_id = dplyr::row_number())

dir.create(GROUP_OUT_DIR, showWarnings = FALSE, recursive = TRUE)
readr::write_csv(mc_groups |> dplyr::select(run_id, dplyr::all_of(lhs_col_names)), GROUP_MATRIX)
readr::write_csv(mc_groups |> dplyr::select(run_id, decile), file.path(GROUP_OUT_DIR, "mc_ambition_run_map.csv"))
cat("Ambition-decile draws:", nrow(mc_groups), "runs ->", GROUP_MATRIX, "\n")

# Run the model -----------------------------------------------------------------

run_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(shQuote("Scripts/04-Simulation/03-RunSimulations.R"), shQuote(GROUP_MATRIX), shQuote(GROUP_OUT_DIR))
)
if (run_status != 0) {
  stop("03-RunSimulations.R failed for ", GROUP_MATRIX)
}

# EoF
