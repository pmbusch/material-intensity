## =============================================================================
## Scripts/00-Functions/path_functions.R
## The one path rule of the projection (04-Simulation/03-RunSimulations.R):
## how a quantity moves from its base-year value to its endpoint.
##
## Functions exported:
##   path_constant_rate(v_start, v_end, years, end_year, start_year)
##   saturate_to_ceiling(x, ceiling, start)
## =============================================================================

# Value in each year of `years` when a quantity moves from v_start (start_year)
# to v_end (end_year) at a constant annual rate; held at v_end after end_year.
# v_start, v_end and end_year: one value, or one per element of `years`.
path_constant_rate <- function(v_start, v_end, years, end_year, start_year = BASE_YEAR) {
  stopifnot(all(v_start != 0))
  share_elapsed <- pmin(1, pmax(0, (years - start_year) / (end_year - start_year)))
  v_start * (v_end / v_start)^share_elapsed
}

# Saturation: x is followed unchanged up to `start`; above it the value keeps the
# same slope at `start`, then approaches `ceiling` and flattens, never passing it.
saturate_to_ceiling <- function(x, ceiling, start) {
  ifelse(x > start, ceiling - (ceiling - start) * exp(-(x - start) / (ceiling - start)), x)
}
