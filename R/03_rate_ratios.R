# =============================================================================
# 03_rate_ratios.R
# Main equity results: are some population groups more likely than others to
# live in the dissemination areas (DAs) with the most modelled damage?
#
# Damage measures (both are main results; the site has a switch between them):
#   heavy  = buildings with extensive or complete damage / all modelled buildings
#            (both from NRCan's model, so numerator and denominator match)
#   displ  = residents still displaced at 90 days per 1,000 of NRCan's night-time
#            occupants (both from NRCan's model; census counts would mix NRCan's
#            2016-based exposure with 2021 residents and can give rates above 1,000)
#
# Most-affected DAs: the top fifth by each measure, weighted by population, so
# the group holds about 20% of residents.
#
# For each group (for example, renter households) and its comparison group
# (owner households):
#   rate ratio (RR) = share of the group living in most-affected DAs
#                     / share of the comparison group living there
#   ratio of means  = population-weighted mean damage for the group
#                     / the same for the comparison group (uses every DA)
# 95% confidence intervals: cluster bootstrap over DAs (2,000 resamples,
# percentile intervals). The most-affected flag is held fixed, because it comes
# from the scenario, not from sampling. The intervals cover variation between
# areas only, not uncertainty in NRCan's hazard, exposure, or fragility models.
#
# Results are given for the whole study area and for each economic region on
# its own (fifths defined within the region), because shaking is much stronger
# on Vancouver Island.
#
# Input:  data/da_analysis.csv (from R/02_census_join.R)
# Output: data/results_rate_ratios.csv  one row per measure x scope x group
#         data/da_results.csv           DA-level measures and most-affected flags
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261206)  # bootstrap reproducibility
n_boot <- 2000

# -----------------------------------------------------------------------------
# 1. DA-level damage measures
# -----------------------------------------------------------------------------
da <- read_csv(da_analysis_file, col_types = cols(dauid2021 = col_character(),
                                                  eruid = col_character(),
                                                  csduid = col_character())) |>
  filter(has_scenario, !is.na(pop_total), pop_total > 0) |>
  mutate(
    bldg_total   = bldg_none + bldg_slight + bldg_moderate + bldg_extensive + bldg_complete,
    heavy        = if_else(bldg_total > 0, (bldg_extensive + bldg_complete) / bldg_total, NA_real_),
    displ        = if_else(occ_night > 0, 1000 * res_displ_90d / occ_night, NA_real_),
    # Retrofit variant, for the comparison map and a sensitivity analysis
    r1_bldg_total = r1_bldg_none + r1_bldg_slight + r1_bldg_moderate + r1_bldg_extensive + r1_bldg_complete,
    r1_heavy     = if_else(r1_bldg_total > 0, (r1_bldg_extensive + r1_bldg_complete) / r1_bldg_total, NA_real_),
    r1_displ     = if_else(occ_night > 0, 1000 * r1_res_displ_90d / occ_night, NA_real_),
    # NRCan population vs 2021 census, for the limitations section
    pop_ratio    = occ_night / pop_total,
    region       = if_else(eruid == "5910", "Vancouver Island and Coast", "Lower Mainland-Southwest")
  )

nrow(da)  # DAs with scenario results and residents
summary(da[c("heavy", "displ")])

# The rate can no longer exceed 1,000 per 1,000 (expect max below 1,000)
max(da$displ, na.rm = TRUE)

# How far NRCan's population differs from the 2021 census, by DA (for limitations)
da |> summarise(nrcan_total = sum(occ_night), census_total = sum(pop_total),
                n_differ_25pct = sum(abs(pop_ratio - 1) > 0.25, na.rm = TRUE),
                pop_in_those = sum(pop_total[abs(pop_ratio - 1) > 0.25], na.rm = TRUE))

# -----------------------------------------------------------------------------
# 2. Most-affected flag: top fifth by measure, weighted by population
# -----------------------------------------------------------------------------
# flag_top() is in R/rr_functions.R
da <- da |>
  mutate(top_heavy = flag_top(heavy, pop_total),
         top_displ = flag_top(displ, pop_total)) |>
  group_by(region) |>
  mutate(top_heavy_region = flag_top(heavy, pop_total),
         top_displ_region = flag_top(displ, pop_total)) |>
  ungroup()

# Check: each flag should hold about 20% of residents
da |> summarise(across(starts_with("top_"), \(f) sum(pop_total[f]) / sum(pop_total)))

# -----------------------------------------------------------------------------
# 3. Estimates with cluster-bootstrap CIs
# -----------------------------------------------------------------------------
# Groups (make_groups) and the estimates (run_rr) are in R/rr_functions.R.
# For a region, DAs are restricted to that region and the within-region flag
# is used.
run_one <- function(group_key, measure, scope) {
  if (scope == "Study area") {
    d <- da; top_col <- paste0("top_", measure)
  } else {
    d <- filter(da, region == scope); top_col <- paste0("top_", measure, "_region")
  }
  run_rr(d, group_key, measure, top_col, n_boot = n_boot) |>
    mutate(measure = measure, scope = scope, .before = 1)
}

grid <- expand_grid(group_key = names(make_groups(da)),
                    measure = c("heavy", "displ"),
                    scope = c("Study area", "Vancouver Island and Coast", "Lower Mainland-Southwest"))

results <- pmap(grid, run_one) |> list_rbind()

results |>
  filter(scope == "Study area") |>
  mutate(across(c(rr, rr_lo, rr_hi, ratio_means, rm_lo, rm_hi), \(x) round(x, 2)),
         across(c(pct_group_in_top, pct_comp_in_top), \(x) round(x, 1))) |>
  select(measure, group_label, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi,
         ratio_means, rm_lo, rm_hi) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_rate_ratios.csv")

da |>
  select(dauid2021, eruid, region, csduid, csdname, pop_total,
         bldg_total, occ_night, heavy, displ, r1_heavy, r1_displ,
         starts_with("top_"), starts_with("pct_"),
         bldg_complete, res_displ_90d, deaths_day, deaths_night,
         injury_sev_day, injury_sev_night, r1_bldg_complete, r1_res_displ_90d,
         r1_deaths_day, r1_deaths_night) |>
  write_csv("data/da_results.csv")
