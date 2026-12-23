## =============================================================================
## 03b-RunGroupSimulations.R
## Exploratory set of 300 extra runs in three groups (Optimistic / Median /
## Pessimistic, 100 runs each). Builds its own draws and calls the Monte Carlo
## runner (03-RunSimulations.R) with them: the model code lives only there.
##   Optimistic = each parameter drawn in the best 10% of its range (lowest material use),
##   Median = 45th-55th percentile, Pessimistic = worst 10%.
##   ssp_u: full range, the same 100 values in the three groups.
##   lifetime_k_<sub_use> (8 Weibull shapes): full range in every group (no clear direction).
##   lifetime_mean_<sub_use> (8 mean lifetimes): favourable at a high draw.
##
## Reads:  Parameters/Simulation/mc_input_matrix.csv (column names only)
## Writes: Parameters/Simulation/mc_input_matrix_groups.csv (draws),
##         Parameters/Simulation/mc_groups_run_map.csv (run_id, group),
##         Results/MC_Groups/ (all outputs of 03-RunSimulations.R)
## Figure: Scripts/98-Exploratory/28-GroupRunsContours.R
## =============================================================================

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

GROUP_MATRIX <- "Parameters/Simulation/mc_input_matrix_groups.csv"
GROUP_OUT_DIR <- "Results/MC_Groups"

# Group draws -------------------------------------------------------------------

N_GROUP <- 100L # runs per group
# Sub-range of each parameter's draw per group, on the scale where low = optimistic
GROUP_RANGES <- tibble::tribble(
  ~group        , ~u_lo , ~u_hi ,
  "Optimistic"  , 0     , 0.10  ,
  "Median"      , 0.45  , 0.55  ,
  "Pessimistic" , 0.90  , 1
)

# Same columns as the main matrix (01-Sampling.R)
lhs_col_names <- setdiff(names(readr::read_csv("Parameters/Simulation/mc_input_matrix.csv", n_max = 1, show_col_types = FALSE)), "run_id")
# Full range in every group
cols_full <- c("ssp_u", lhs_col_names[stringr::str_starts(lhs_col_names, "lifetime_k_")])
# Low draw = lower material use: intensities, the recycling convergence year and
# the per-capita ceiling on construction stock (a low ceiling is favourable).
# All other restricted columns (recycling, downcycling, secondary room shares,
# ore grades, mean lifetimes) are optimistic at a HIGH draw -> 1 - draw
cols_low_opt <- lhs_col_names[stringr::str_starts(lhs_col_names, "intensity_") | lhs_col_names %in% c("recyc_convergence_yr", "stock_pc_cap_construction")]

set.seed(GLOBAL_SEED)
ssp_u_shared <- as.numeric(lhs::randomLHS(n = N_GROUP, k = 1)) # same GDP / population draws in the three groups

group_matrices <- list()
for (i in seq_len(nrow(GROUP_RANGES))) {
  lhs_g <- lhs::randomLHS(n = N_GROUP, k = length(lhs_col_names))
  colnames(lhs_g) <- lhs_col_names
  for (p in setdiff(lhs_col_names, cols_full)) {
    u_opt <- GROUP_RANGES$u_lo[i] + lhs_g[, p] * (GROUP_RANGES$u_hi[i] - GROUP_RANGES$u_lo[i])
    lhs_g[, p] <- if (p %in% cols_low_opt) u_opt else 1 - u_opt
  }
  lhs_g[, "ssp_u"] <- ssp_u_shared
  group_matrices[[i]] <- tibble::as_tibble(lhs_g) |> dplyr::mutate(group = GROUP_RANGES$group[i])
}
mc_groups <- dplyr::bind_rows(group_matrices) |>
  dplyr::mutate(run_id = dplyr::row_number())

readr::write_csv(mc_groups |> dplyr::select(run_id, dplyr::all_of(lhs_col_names)), GROUP_MATRIX)
readr::write_csv(mc_groups |> dplyr::select(run_id, group), "Parameters/Simulation/mc_groups_run_map.csv")
cat("Group draws:", nrow(mc_groups), "runs ->", GROUP_MATRIX, "\n")

# Run the model -----------------------------------------------------------------

run_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(shQuote("Scripts/04-Simulation/03-RunSimulations.R"), shQuote(GROUP_MATRIX), shQuote(GROUP_OUT_DIR))
)
if (run_status != 0) {
  stop("03-RunSimulations.R failed for ", GROUP_MATRIX)
}

# EoF
