## =============================================================================
## Scripts/Functions/dsm_functions.R
## Shared survival functions and forward Dynamic Stock Model (DSM) for
## material-intensity forecast (04-Simulation/03-RunSimulations.R).
##
## Functions exported:
##   weibull_survival(age, mean_life, k)
##   get_survival(ages, mean_life, k)
##   run_forward_dsm_fast(...)
##   allocate_eol(group, demand, waste, rate, room)
## =============================================================================

# -- Survival functions --------------------------------------------------------

# Weibull scale from mean: mean = lambda * Gamma(1 + 1/k)
weibull_survival <- function(age, mean_life, k) {
  lambda <- mean_life / gamma(1 + 1 / k)
  exp(-(age / lambda)^k)
}

get_survival <- function(ages, mean_life, k) {
  lambda <- mean_life / gamma(1 + 1 / k)
  s <- exp(-(pmax(ages, 0) / lambda)^k)
  s[ages < 0] <- 0
  s
}



# -- Forward DSM (pure numeric) — used by MC ──────────────────────────────────
#
# Splice method: Nelson's Cumulative Exposure Model (CEM).
# Each legacy cohort (placed before start_year) is relabelled to the equivalent
# age s* on the new sampled Weibull curve where the cumulative fraction-failed
# matches what the cohort actually reached under the historical distribution:
#   S_new(s*) = S_hist(a),  a = start_year − cohort_year
# For Weibull this is closed-form:
#   s* = λ_new · (a / λ_hist)^(k_hist / k_new)
#   where λ = mean_life / Γ(1 + 1/k)
# Effective placement:  O_eff = cohort_stock_2024 / S_new(s*)
# Future stock:         stock(t) = O_eff · S_new((t − start_year) + s*)
#
# (a) CEM preserves stock-level continuity at the 2024→2025 seam by matching
#     fraction-failed rather than chronological age, eliminating the spike that
#     the old back-calculation O = stock/S_new(a) produced for short-lifetime
#     runs (where S_new(a) ≈ 0 for old cohorts → huge O → spike in waste).
# (b) CEM does NOT force the outflow rate to be perfectly continuous: for
#     equal-shape Weibull a residual step of mean_life_hist/mean_life_new
#     remains at the seam. This is the intended physical signal — a shorter
#     sampled lifetime raises the retirement rate — not an artifact.
# (c) When mean_life_new == mean_life_hist and k_new == k_hist, s* = a and CEM
#     reduces exactly to direct aging, reproducing a smooth historical continuation.
#
# Args (all plain numeric vectors / scalars, NO tibbles):
#   cohort_years        integer vector: years of pre-base cohorts (e.g. 1925..2024)
#   cohort_stocks_2024  numeric vector: surviving stock at start_year
#   target_stock        numeric vector length (end_year - start_year):
#                         target stock for years (start_year+1) .. end_year
#   mean_life, k        Weibull params for the SAMPLED (new) distribution
#   mean_life_hist, k_hist  Weibull params for the HISTORICAL distribution
#                           (central values from Lifetimes sheet used in
#                            05-UNEP_stock_flow_model.R to build the age profile)
#   start_year          base year (default 2024)
#   end_year            last year (default FORECAST_END, Scripts/00-CommonParameters.R)
#
# Returns a list of 6 elements: year + 5 numeric vectors of length (end_year - start_year):
#   total_stock, new_additions, replacement, production, waste
#
# No dplyr, no tibbles, no joins. Pre-base cohorts use direct exp() formula
# (non-integer s*); new cohorts use integer-age S_grid lookup.

run_forward_dsm_fast <- function(
  cohort_years,
  cohort_stocks_2024,
  target_stock,
  mean_life,
  k,
  mean_life_hist,
  k_hist,
  start_year = 2024L,
  end_year = FORECAST_END
) {
  n_years <- end_year - start_year
  sim_years <- seq.int(start_year + 1L, end_year)

  total_stock <- numeric(n_years)
  new_additions <- numeric(n_years)
  replacement <- numeric(n_years)
  production <- numeric(n_years)
  waste <- numeric(n_years)

  lambda_new <- mean_life / gamma(1 + 1 / k)
  lambda_hist_val <- mean_life_hist / gamma(1 + 1 / k_hist)

  S_grid <- exp(-(seq.int(0L, n_years) / lambda_new)^k)

  keep <- cohort_stocks_2024 > 1e-9
  cy <- cohort_years[keep]
  cs <- cohort_stocks_2024[keep]
  a <- start_year - cy

  sstar <- lambda_new * (a / lambda_hist_val)^(k_hist / k)
  S_at_sstar <- exp(-(sstar / lambda_new)^k)

  ok <- S_at_sstar > 1e-3
  pre_O <- cs[ok] / S_at_sstar[ok]
  pre_sstar <- sstar[ok]
  prev_pre <- cs[ok]

  new_yr <- integer(n_years)
  new_O <- numeric(n_years)
  n_new <- 0L
  prev_new <- numeric(0)

  for (i in seq_len(n_years)) {
    t <- sim_years[i]
    target_t <- target_stock[i]
    if (is.na(target_t)) {
      next
    }

    dt <- t - start_year

    eff_ages_pre <- dt + pre_sstar
    S_pre_t <- exp(-(eff_ages_pre / lambda_new)^k)
    stock_pre_t <- pre_O * S_pre_t

    if (n_new > 0L) {
      ages_new <- t - new_yr[seq_len(n_new)]
      stock_new_t <- new_O[seq_len(n_new)] * S_grid[ages_new + 1L]
    } else {
      stock_new_t <- numeric(0)
    }

    waste_pre_t <- sum(prev_pre - stock_pre_t)
    waste_new_t <- if (n_new > 0L) sum(prev_new - stock_new_t) else 0
    waste_t <- waste_pre_t + waste_new_t
    if (waste_t < 0) {
      waste_t <- 0
    }

    total_surviving <- sum(stock_pre_t) + sum(stock_new_t)

    prod_t <- max(0, target_t - total_surviving)
    repl_t <- min(waste_t, prod_t)
    new_t <- prod_t - repl_t

    # BUG FIX: the full production enters the stock as an age-0 cohort.
    # Previously only new_t was registered, so the replacement mass vanished:
    # stock(t) = target - replacement, and later years' waste/production were
    # computed against a stock missing all past replacement cohorts.
    # new/replacement is an ACCOUNTING split of prod_t, not a physical one.
    if (prod_t > 0) {
      n_new <- n_new + 1L
      new_yr[n_new] <- t
      new_O[n_new] <- prod_t
      prev_new <- c(stock_new_t, prod_t)
    } else {
      prev_new <- stock_new_t
    }
    prev_pre <- stock_pre_t

    # Stock now equals target whenever target >= surviving (prod_t closes the gap)
    total_stock[i] <- total_surviving + prod_t
    new_additions[i] <- new_t
    replacement[i] <- repl_t
    production[i] <- prod_t
    waste[i] <- waste_t
  }

  list(
    year = sim_years,
    total_stock = total_stock,
    new_additions = new_additions,
    replacement = replacement,
    production = production,
    waste = waste
  )
}


# -- End-of-life allocation (shared by metals and non-metallic minerals) -------
#
# One row = one end-use in one region-year (metals: each stock metal called
# separately). All pooling is within `group` (region x year [x material]); no
# trade between groups. 1 t of secondary replaces 1 t of primary.
#
#   Pool          = sum over rows of rate x waste
#   Secondary     = min(Pool, sum of room)
#   Secondary_row = Secondary x room_row / sum of room
#   Primary_row   = demand_row - Secondary_row
#   Surplus_row   = (Pool - Secondary) x (rate x waste)_row / Pool
#   NotRecov_row  = (1 - rate_row) x waste_row
#
# Mass balance closes per group: sum(waste) = sum(not_recovered + secondary + surplus).
# Metals: room = demand. Minerals: room = capped secondary share x demand
# (0 for sectors that do not receive); rate = 0 for sectors that do not give.
#
# Args (plain vectors, same length): group, demand (>= 0), waste (>= 0), rate, room (<= demand)
# Returns list of row vectors: secondary, primary, surplus, not_recovered

allocate_eol <- function(group, demand, waste, rate, room) {
  pool_row <- rate * waste
  pool <- stats::ave(pool_row, group, FUN = sum)
  room_tot <- stats::ave(room, group, FUN = sum)
  secondary_tot <- pmin(pool, room_tot)
  secondary <- ifelse(room_tot > 0, secondary_tot * room / room_tot, 0)
  surplus <- ifelse(pool > 0, (pool - secondary_tot) * pool_row / pool, 0)
  list(
    secondary = secondary,
    primary = demand - secondary,
    surplus = surplus,
    not_recovered = waste - pool_row
  )
}
