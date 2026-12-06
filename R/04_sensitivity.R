# =============================================================================
# 04_sensitivity.R
# Sensitivity analyses for the main rate ratios (R/03_rate_ratios.R).
# Each analysis changes one choice and re-estimates the study-area rate ratios
# and ratios of means for all six groups. Results by region are already part
# of the main results, so they are not repeated here.
#
#   main          Main results, repeated for comparison (top fifth, all DAs).
#                 CIs can differ from R/03 in the second decimal, because the
#                 bootstrap draws differ.
#   complete      Complete damage only (buildings with complete damage / all
#                 modelled buildings), instead of extensive or complete
#   top_tenth     Most-affected DAs = top tenth of residents, not top fifth
#   retrofit      NRCan's retrofit variant (_r1) instead of the baseline
#   unchanged_da  Only 2021 DAs whose boundaries did not change from 2016, so
#                 no results had to be shared out between DAs (R/01)
#   quality_ok    Only DAs with no census data quality flag (flag "00000"),
#                 excluding DAs with incomplete enumeration or suppression
#   census_denom  Displacement rate per 1,000 2021 census residents (the
#                 earlier denominator), instead of NRCan's night-time occupants
#   pop_agree     Only DAs where NRCan's night-time occupants are within 25%
#                 of the 2021 census population
#
# In each subset analysis the most-affected flag is recalculated within the
# DAs kept, so it always holds about the stated share of residents analysed.
#
# Input:  data/da_analysis.csv, data/da_results.csv, and the correspondence
#         file named in R/00_config.R
# Output: data/results_sensitivity.csv  one row per analysis x measure x group
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261207)  # bootstrap reproducibility
n_boot <- 2000

# -----------------------------------------------------------------------------
# 1. Data: census counts (R/02) joined to the damage measures (R/03)
# -----------------------------------------------------------------------------
census <- read_csv(da_analysis_file,
                   col_types = cols(dauid2021 = col_character(),
                                    data_quality_flag = col_character())) |>
  select(dauid2021, data_quality_flag, age_total, age_0_14, age_65plus,
         hh_total_size, hh_one_person, lim_total, lim_at_count,
         lang_total, lang_neither, hh_total_tenure, hh_renter)

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
  left_join(census, by = "dauid2021") |>
  mutate(
    complete     = if_else(bldg_total > 0, bldg_complete / bldg_total, NA_real_),
    displ_census = 1000 * res_displ_90d / pop_total,
    pop_ratio    = occ_night / pop_total
  )

nrow(da)  # expect 5,584 (as in R/03)

# 2021 DAs whose boundaries are unchanged since 2016 (every correspondence row
# for the DA has relationship flag 1)
unchanged <- read_csv(unz(corr_zip, corr_csv), col_types = cols(.default = col_character())) |>
  filter(startsWith(DAUID2021_ADIDU2021, "59")) |>
  group_by(dauid2021 = DAUID2021_ADIDU2021) |>
  summarise(unchanged = all(DARELFLAG_ADINDREL == "1"), .groups = "drop")

da <- da |>
  left_join(unchanged, by = "dauid2021") |>
  mutate(unchanged = coalesce(unchanged, FALSE))

# How many DAs and residents each subset keeps
da |> summarise(
  n_all = n(),
  n_unchanged = sum(unchanged), pct_pop_unchanged = 100 * sum(pop_total[unchanged]) / sum(pop_total),
  n_quality_ok = sum(data_quality_flag == "00000", na.rm = TRUE),
  pct_pop_quality_ok = 100 * sum(pop_total[data_quality_flag %in% "00000"]) / sum(pop_total),
  n_pop_agree = sum(abs(pop_ratio - 1) <= 0.25, na.rm = TRUE),
  pct_pop_agree = 100 * sum(pop_total[abs(pop_ratio - 1) <= 0.25], na.rm = TRUE) / sum(pop_total)
)

# -----------------------------------------------------------------------------
# 2. The analyses: which DAs, which measure, and what share counts as most affected
# -----------------------------------------------------------------------------
# `subset` is a function of da returning TRUE for DAs to keep.
# `measure_label` records which main measure each row corresponds to.
keep_all <- function(d) rep(TRUE, nrow(d))

analyses <- tribble(
  ~analysis,      ~measure_label, ~measure,       ~share, ~subset,
  "main",         "heavy",        "heavy",        0.2,    keep_all,
  "main",         "displ",        "displ",        0.2,    keep_all,
  "complete",     "heavy",        "complete",     0.2,    keep_all,
  "top_tenth",    "heavy",        "heavy",        0.1,    keep_all,
  "top_tenth",    "displ",        "displ",        0.1,    keep_all,
  "retrofit",     "heavy",        "r1_heavy",     0.2,    keep_all,
  "retrofit",     "displ",        "r1_displ",     0.2,    keep_all,
  "unchanged_da", "heavy",        "heavy",        0.2,    \(d) d$unchanged,
  "unchanged_da", "displ",        "displ",        0.2,    \(d) d$unchanged,
  "quality_ok",   "heavy",        "heavy",        0.2,    \(d) d$data_quality_flag %in% "00000",
  "quality_ok",   "displ",        "displ",        0.2,    \(d) d$data_quality_flag %in% "00000",
  "census_denom", "displ",        "displ_census", 0.2,    keep_all,
  "pop_agree",    "displ",        "displ",        0.2,    \(d) !is.na(d$pop_ratio) & abs(d$pop_ratio - 1) <= 0.25
)

# -----------------------------------------------------------------------------
# 3. Run every analysis for every group
# -----------------------------------------------------------------------------
run_analysis <- function(analysis, measure_label, measure, share, subset) {
  d <- da[subset(da), ]
  d$top <- flag_top(d[[measure]], d$pop_total, share = share)
  map(names(make_groups(d)), \(k) run_rr(d, k, measure, "top", n_boot = n_boot)) |>
    list_rbind() |>
    mutate(analysis = analysis, measure_label = measure_label, measure = measure,
           top_share = share, .before = 1)
}

results <- pmap(analyses, run_analysis) |> list_rbind()

# -----------------------------------------------------------------------------
# 4. Compare with the main results
# -----------------------------------------------------------------------------
# Rate ratio (95% CI) for each analysis, one column per group
results |>
  mutate(rr_ci = sprintf("%.2f (%.2f-%.2f)", rr, rr_lo, rr_hi)) |>
  select(measure_label, analysis, group, rr_ci) |>
  pivot_wider(names_from = group, values_from = rr_ci) |>
  arrange(measure_label, analysis) |>
  print(n = Inf, width = Inf)

# Does any analysis change the direction of a finding, or move a CI across 1?
main <- results |> filter(analysis == "main") |>
  select(measure_label, group, main_rr = rr, main_lo = rr_lo, main_hi = rr_hi)
results |>
  filter(analysis != "main") |>
  left_join(main, by = c("measure_label", "group")) |>
  mutate(same_direction = sign(log(rr)) == sign(log(main_rr)),
         main_excludes_1 = main_lo > 1 | main_hi < 1,
         excludes_1 = rr_lo > 1 | rr_hi < 1) |>
  filter(!same_direction | main_excludes_1 != excludes_1) |>
  select(measure_label, analysis, group, main_rr, rr, rr_lo, rr_hi)

# -----------------------------------------------------------------------------
# 5. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_sensitivity.csv")
