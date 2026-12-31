## ExtFig10 - SamplingBounds_Table.R (table version of Extended Data Figure 10)
## One row per sampled parameter x region (x SSP for fossil fuel flow intensity): 2024 value, min, central, max.
## Biomass rows: use per person (kg/person), bounds pooled over SSPs.
## Run after ExtFig10 - SamplingBounds.R.
##
## Inputs:  Figures/Ext-Data-Figures/RawData/ExtFig10_SamplingBounds.csv
##          Parameters/Simulation/flow_ratio_bounds.csv (median of the scenarios: central of the fossil fuel and biomass rows)
##          Scripts/00-CommonParameters.R (2024 ore grades)
##          Scripts/04-Simulation/00-Parameters.R (STOCK_PC_CAP_CONSTRUCTION, from Inputs/MC_Assumptions.xlsx)
## Outputs: Figures/Ext-Data-Figures/RawData/Table_SamplingBounds.csv

source("Scripts/00-Libraries.R", encoding = "UTF-8")
source("Scripts/04-Simulation/00-Parameters.R", encoding = "UTF-8")

s10 <- read_csv("Figures/Ext-Data-Figures/RawData/ExtFig10_SamplingBounds.csv", show_col_types = FALSE)
region_order <- c("North America", "Europe & Russia", "Oceania", "East Asia", "Latin America", "Middle East & North Africa", "South Asia", "Sub-Saharan Africa")

# Median of the scenarios (ratio_central, 01-Sampling.R), with the parameter names of this table
flow_median <- read_csv("Parameters/Simulation/flow_ratio_bounds.csv", show_col_types = FALSE) |>
  transmute(
    variable = unname(c(
      "coal" = "Coal", "oil" = "Petroleum", "gas" = "Natural gas",
      "crops" = "Crops (and crop residues)", "grazed_biomass" = "Grazed biomass and fodder crops", "wood" = "Wood"
    )[mat_key]),
    region, ssp, ratio_central
  ) |>
  filter(!is.na(variable))

# SSP drivers -------------------
tab_ssp <- s10 |>
  filter(panel == "SSP drivers") |>
  transmute(
    Group = "SSP drivers",
    Parameter = if_else(variable == "Population", "Population", "GDP per capita"),
    Region = region, SSP = "SSP1, 2, 3, 5",
    Value_2024 = now, Min = lo, Central = NA_real_, Max = hi,
    Unit = if_else(variable == "Population", "million", "thousand $ PPP/person"),
    Detail = "2060; set by one SSP draw"
  )

# Fossil fuel flow intensity per GDP, by SSP (central = median of the scenarios) -------------------
tab_flow <- s10 |>
  filter(panel == "Flow intensity (kg/$)") |>
  left_join(flow_median, by = c("variable", "region", "ssp")) |>
  transmute(
    Group = "Flow intensity",
    Parameter = variable, Region = region, SSP = ssp,
    Value_2024 = now, Min = lo, Central = now * ratio_central, Max = hi,
    Unit = "kg/$", Detail = "2060; one draw, all regions"
  )

# Biomass: use per person in kg/person, bounds pooled over SSPs (central = 2024 value x median of the scenarios) -------------------
tab_bio <- s10 |>
  filter(panel == "Flow intensity (kg/person)") |>
  left_join(flow_median |> select(-ssp), by = c("variable", "region")) |>
  transmute(
    Group = "Biomass use per person",
    Parameter = variable, Region = region, SSP = "Pooled",
    Value_2024 = now, Min = lo, Central = now * ratio_central, Max = hi,
    Unit = "kg/person", Detail = "2060; one draw, all regions"
  )
stopifnot(!anyNA(tab_flow$Central), !anyNA(tab_bio$Central), nrow(tab_flow) == 96, nrow(tab_bio) == 24)

# Stock intensity -------------------
tab_stock <- s10 |>
  filter(grepl("^Stock intensity", panel)) |>
  transmute(
    Group = "Stock intensity",
    Parameter = paste0(if_else(grepl("metal_ores", panel), "Metal ores, ", "Non-metallic minerals, "), tolower(variable)),
    Region = region, SSP = "All",
    Value_2024 = now, Min = lo, Central = (lo + hi) / 2, Max = hi,
    Unit = "kg/$", Detail = "2060; one draw, all regions"
  )

# Recovery rates: region-specific endpoint bounds, never below the region's 2024 rate -------------------
# Min = 2024 rate, Central = max(workbook central, 2024 rate), Max = max(workbook max, 2024 rate)
tab_rec <- s10 |>
  filter(panel == "Recovery rates", region %in% region_order) |>
  transmute(
    Group = "Recovery rates",
    Parameter = variable, Region = region, SSP = "All",
    Value_2024 = 100 * now, Min = 100 * lo, Central = 100 * central, Max = 100 * hi,
    Unit = "%", Detail = "Endpoint by region; never below the 2024 rate (workbook min not used)"
  )

tab_conv <- s10 |>
  filter(variable == "Recycling convergence year") |>
  transmute(
    Group = "Recovery rates", Parameter = variable, Region = "All", SSP = "All",
    Value_2024 = NA_real_, Min = lo, Central = central, Max = hi,
    Unit = "year", Detail = "Year endpoint is reached"
  )

# Ceiling on construction stock per person (STOCK_PC_CAP_CONSTRUCTION), row after the recycling convergence year
tab_cap <- tibble(
  Group = "Recovery rates", Parameter = "Ceiling on construction stock per person", Region = "All", SSP = "All",
  Value_2024 = NA_real_, Min = STOCK_PC_CAP_CONSTRUCTION_MIN, Central = STOCK_PC_CAP_CONSTRUCTION_CENTRAL, Max = STOCK_PC_CAP_CONSTRUCTION_MAX,
  Unit = "t/person", Detail = "Non-metallic minerals in buildings and civil infrastructure; never below the region's 2024 value"
)

# Ore grade -------------------
grade_2024 <- c("Fe" = GRADE_ORE_FE_2024, "Cu" = GRADE_ORE_CU_2024, "Al" = GRADE_ORE_AL_2024, "Other non-Fe" = GRADE_ORE_OTHERNONFE_2024)
tab_grade <- s10 |>
  filter(panel == "Ore grade") |>
  transmute(
    Group = "Ore grade", Parameter = variable, Region = "All", SSP = "All",
    Value_2024 = 100 * unname(grade_2024[variable]), Min = 100 * lo, Central = 100 * central, Max = 100 * hi,
    Unit = "% metal in ore", Detail = "2060 target"
  )

# Secondary room -------------------
tab_room <- s10 |>
  filter(panel == "Secondary room") |>
  transmute(
    Group = "Secondary room", Parameter = variable, Region = "All", SSP = "All",
    Value_2024 = NA_real_, Min = 100 * lo, Central = 100 * central, Max = 100 * hi,
    Unit = "%", Detail = ""
  )

# Lifetimes -------------------
tab_life <- s10 |>
  filter(panel %in% c("Mean lifetime (years)", "Weibull shape k")) |>
  transmute(
    Group = if_else(panel == "Weibull shape k", "Weibull shape k", "Mean lifetime"),
    Parameter = variable, Region = "All", SSP = "All",
    Value_2024 = NA_real_, Min = lo, Central = central, Max = hi,
    Unit = if_else(panel == "Weibull shape k", "-", "years"), Detail = "One draw per end-use group"
  )

# Combine, order and round -------------------
tab <- bind_rows(tab_ssp, tab_flow, tab_bio, tab_stock, tab_rec, tab_conv, tab_cap, tab_grade, tab_room, tab_life) |>
  mutate(
    group_order = match(Group, c("SSP drivers", "Flow intensity", "Biomass use per person", "Stock intensity", "Recovery rates", "Ore grade", "Secondary room", "Mean lifetime", "Weibull shape k")),
    region_order = match(Region, c(region_order, "Global", "All")),
    param_order = match(Parameter, unique(Parameter))
  ) |>
  arrange(group_order, param_order, region_order, SSP) |>
  select(-group_order, -region_order, -param_order) |>
  mutate(across(c(Value_2024, Min, Central, Max), \(x) if_else(abs(x) >= 100, round(x), signif(x, 3))))

write_csv(tab, "Figures/Ext-Data-Figures/RawData/Table_SamplingBounds.csv", na = "")
cat("Rows:", nrow(tab), "\n")
print(count(tab, Group))
