# =============================================================================
# 19_costs_arrivals.R
# Housing costs and recent arrivals: who in the most affected neighbourhoods
# may have the least room to recover?
#
# 1. Rate ratios (same method as R/03, run_rr() in R/rr_functions.R) for:
#      - tenant households spending 30% or more of income on shelter costs,
#        compared with other tenant households
#      - tenant households in subsidized housing, compared with other tenants
#      - immigrants who arrived 2016 to 2021, compared with non-immigrants and
#        earlier immigrants
#      - non-permanent residents (for example, students and temporary workers),
#        compared with citizens and permanent residents
#    Tenant counts are rebuilt from the published percentages
#    (count = % x tenant households / 100), so they carry the census rounding.
#
# 2. Income gradient: DAs are split into population-weighted fifths by median
#    household income (2020), and displacement per 1,000 night-time occupants
#    and % of buildings with heavy damage are calculated for each fifth. The
#    lowest-income fifth is compared with the highest as a rate ratio, with a
#    95% cluster-bootstrap CI over DAs (2,000 resamples).
#
# Input:  data/da_results.csv (R/03), data/da_census_extra.csv (R/16)
# Output: data/results_costs_arrivals.csv   rate ratios, by group x measure x scope
#         data/results_income_gradient.csv  rates by income fifth, and the rate ratio
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261210)
n_boot <- 2000

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character(), eruid = col_character(),
                                                       csduid = col_character())) |>
  left_join(read_csv("data/da_census_extra.csv",
                     col_types = cols(dauid2021 = col_character(), csduid = col_character())) |>
              select(-csduid, -csdname),
            by = "dauid2021") |>
  mutate(ten_30     = ten_total * ten_pct_30 / 100,
         ten_subsid = ten_total * ten_pct_subsid / 100)

# -----------------------------------------------------------------------------
# 1. Rate ratios
# -----------------------------------------------------------------------------
groups <- list(
  ten30   = list(label = "Tenants spending 30%+ of income on shelter", comparison = "Other tenant households",
                 g = da$ten_30, c = da$ten_total - da$ten_30),
  subsid  = list(label = "Tenants in subsidized housing", comparison = "Other tenant households",
                 g = da$ten_subsid, c = da$ten_total - da$ten_subsid),
  recent  = list(label = "Immigrants who arrived 2016 to 2021", comparison = "Non-immigrants and earlier immigrants",
                 g = da$imm_recent, c = da$imm_total - da$imm_recent - da$imm_npr),
  npr     = list(label = "Non-permanent residents", comparison = "Citizens and permanent residents",
                 g = da$imm_npr, c = da$imm_total - da$imm_npr)
)

run_one <- function(key, measure, scope) {
  if (scope == "Study area") {
    keep <- rep(TRUE, nrow(da)); top_col <- paste0("top_", measure)
  } else {
    keep <- da$region == scope; top_col <- paste0("top_", measure, "_region")
  }
  grp <- groups[[key]]
  grp$g <- grp$g[keep]; grp$c <- grp$c[keep]
  run_rr(da[keep, ], key, measure, top_col, n_boot = n_boot, grp = grp) |>
    mutate(measure = measure, scope = scope, .before = 1)
}

grid <- expand_grid(key = names(groups), measure = c("heavy", "displ"),
                    scope = c("Study area", "Vancouver Island and Coast", "Lower Mainland-Southwest"))
results <- pmap(grid, run_one) |> list_rbind()

results |>
  mutate(across(c(rr, rr_lo, rr_hi), \(x) round(x, 2)),
         across(c(pct_group_in_top, pct_comp_in_top), \(x) round(x, 1))) |>
  select(measure, scope, group, group_n, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 2. Income gradient
# -----------------------------------------------------------------------------
inc <- da |>
  filter(!is.na(hh_med_income), !is.na(displ), !is.na(heavy)) |>
  arrange(hh_med_income) |>
  # Population-weighted fifths: about 20% of residents in each, lowest income = 1
  mutate(q = pmin(5L, 1L + floor(5 * (cumsum(pop_total) - pop_total) / sum(pop_total))))

rates <- function(d) {
  d |> group_by(q) |>
    summarise(displ_rate = 1000 * sum(res_displ_90d) / sum(occ_night),
              heavy_pct  = 100 * sum(heavy * bldg_total) / sum(bldg_total),
              residents  = sum(pop_total),
              income_min = min(hh_med_income), income_max = max(hh_med_income), .groups = "drop")
}
grad <- rates(inc)

# Lowest vs highest income fifth, with a cluster bootstrap over DAs (fifths held fixed)
q1q5 <- function(d) {
  r <- rates(d)
  c(displ = r$displ_rate[r$q == 1] / r$displ_rate[r$q == 5],
    heavy = r$heavy_pct[r$q == 1] / r$heavy_pct[r$q == 5])
}
est  <- q1q5(inc)
boot <- replicate(n_boot, q1q5(inc[sample.int(nrow(inc), replace = TRUE), ]))

grad <- grad |>
  mutate(rr_displ_q1q5 = est[["displ"]],
         rr_displ_lo = quantile(boot["displ", ], 0.025, names = FALSE),
         rr_displ_hi = quantile(boot["displ", ], 0.975, names = FALSE),
         rr_heavy_q1q5 = est[["heavy"]],
         rr_heavy_lo = quantile(boot["heavy", ], 0.025, names = FALSE),
         rr_heavy_hi = quantile(boot["heavy", ], 0.975, names = FALSE))
print(as.data.frame(grad))

# -----------------------------------------------------------------------------
# 3. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_costs_arrivals.csv")
write_csv(grad, "data/results_income_gradient.csv")
