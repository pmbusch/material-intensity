## =============================================================================
## 03c-RunRecoverySimulations.R
## Extra set of runs for Extended Data Figure 9. The 2060 recycling rate of the
## four metals and the downcycling rate of non-metallic minerals are forced to
## the same level in every region, over the full range (RECOVERY_LEVELS), instead
## of being sampled (a sampled endpoint is never below the region's 2024 rate).
## In these runs the runner also sets share_recovered_to_agg to 1, so the forced
## level is the recovered share of the minerals' construction waste itself.
## All other parameters: one Latin hypercube of N_LEVEL runs, the same draws at
## every level. Builds its own draws and calls the Monte Carlo runner
## (03-RunSimulations.R), which reads the column recovery_rate_forced.
##
## Reads:  Parameters/Simulation/mc_input_matrix.csv (column names only)
## Writes: Parameters/Simulation/mc_input_matrix_recovery.csv (draws + recovery_rate_forced),
##         Results/MC_Recovery/ (all outputs of 03-RunSimulations.R)
## Figure: Scripts/05-Figures/Ext-Data-Figures/ExtFig09 - CircularityStockGrowth.R
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

RECOVERY_MATRIX <- "Parameters/Simulation/mc_input_matrix_recovery.csv"
RECOVERY_OUT_DIR <- "Results/MC_Recovery"

# Draws -------------------------------------------------------------------------

# Forced 2060 rate. Lowest level 1%: a rate cannot move to 0% at a constant annual rate
RECOVERY_LEVELS <- c(0.01, seq(0.1, 1, by = 0.1))
N_LEVEL <- 200L # runs per level

# Same columns as the main matrix (01-Sampling.R); the five recycling / downcycling
# draws stay in the matrix but the runner does not use them when the rate is forced
lhs_col_names <- setdiff(names(readr::read_csv("Parameters/Simulation/mc_input_matrix.csv", n_max = 1, show_col_types = FALSE)), "run_id")

set.seed(GLOBAL_SEED)
lhs_level <- lhs::randomLHS(n = N_LEVEL, k = length(lhs_col_names))
colnames(lhs_level) <- lhs_col_names
mc_recovery <- tibble::as_tibble(lhs_level) |>
  tidyr::crossing(recovery_rate_forced = RECOVERY_LEVELS) |>
  dplyr::mutate(run_id = dplyr::row_number())

dir.create(RECOVERY_OUT_DIR, showWarnings = FALSE, recursive = TRUE)
readr::write_csv(mc_recovery |> dplyr::select(run_id, dplyr::all_of(lhs_col_names), recovery_rate_forced), RECOVERY_MATRIX)
cat("Forced-recovery draws:", nrow(mc_recovery), "runs (", length(RECOVERY_LEVELS), "levels x", N_LEVEL, ") ->", RECOVERY_MATRIX, "\n")

# Run the model -----------------------------------------------------------------

run_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(shQuote("Scripts/04-Simulation/03-RunSimulations.R"), shQuote(RECOVERY_MATRIX), shQuote(RECOVERY_OUT_DIR))
)
if (run_status != 0) {
  stop("03-RunSimulations.R failed for ", RECOVERY_MATRIX)
}

# EoF
