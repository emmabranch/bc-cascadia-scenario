# =============================================================================
# 17_indigenous_housing.R
# Two added sets of rate ratios, using the same method as R/03:
#   1. Indigenous identity, and residents of First Nations reserves
#   2. Structural type of dwelling (single-detached houses, low-rise and
#      high-rise apartments, and movable dwellings)
#
# Rate ratio = share of the group living in the most affected fifth of DAs
#              / share of the comparison group living there,
# with 95% cluster-bootstrap CIs over DAs (run_rr() in R/rr_functions.R).
# Most-affected flags are the ones from R/03 (study area, and within region).
#
# Reserves: 2021 DAs in census subdivisions of type "IRI" (Indian reserve).
# Some reserves were incompletely enumerated in the 2021 Census, or have DAs
# with no census counts; they have no residents in these data, so results for
# reserves undercount them. The number of reserve DAs with no residents in the
# analysis is reported for the limitations.
#
# Dwelling types count occupied private dwellings (households), not people.
# Each type is compared with all other occupied private dwellings.
#
# Input:  data/da_results.csv (R/03), data/da_census_extra.csv (R/16)
# Output: data/results_indigenous_housing.csv  one row per group x measure x scope
#         data/reserves_summary.csv           reserve DAs and residents, coverage
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261209)
n_boot <- 2000

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character(), eruid = col_character(),
                                                       csduid = col_character())) |>
  left_join(read_csv("data/da_census_extra.csv",
                     col_types = cols(dauid2021 = col_character(), csduid = col_character())) |>
              select(-csduid, -csdname),
            by = "dauid2021")

# -----------------------------------------------------------------------------
# 1. Groups and comparison groups (counts per DA)
# -----------------------------------------------------------------------------
other_dw <- function(x) da$dw_type_total - x
groups <- list(
  indig    = list(label = "Indigenous identity", comparison = "Non-Indigenous identity",
                  g = da$indig_yes, c = da$indig_no),
  reserve  = list(label = "Living on a First Nations reserve", comparison = "Living off reserve",
                  g = if_else(da$reserve, da$pop_total, 0), c = if_else(da$reserve, 0, da$pop_total)),
  dw_single  = list(label = "Single-detached houses", comparison = "All other dwellings",
                    g = da$dw_single, c = other_dw(da$dw_single)),
  dw_apt_low = list(label = "Apartments, under five storeys", comparison = "All other dwellings",
                    g = da$dw_apt_low, c = other_dw(da$dw_apt_low)),
  dw_apt_high = list(label = "Apartments, five or more storeys", comparison = "All other dwellings",
                     g = da$dw_apt_high, c = other_dw(da$dw_apt_high)),
  dw_movable = list(label = "Movable dwellings", comparison = "All other dwellings",
                    g = da$dw_movable, c = other_dw(da$dw_movable))
)

# -----------------------------------------------------------------------------
# 2. Rate ratios for each group, measure, and scope
# -----------------------------------------------------------------------------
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
  filter(scope == "Study area") |>
  mutate(across(c(rr, rr_lo, rr_hi), \(x) round(x, 2)),
         across(c(pct_group_in_top, pct_comp_in_top), \(x) round(x, 1))) |>
  select(measure, group_label, group_n, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 3. Reserves: coverage and residents in the most affected fifth
# -----------------------------------------------------------------------------
extra <- read_csv("data/da_census_extra.csv", col_types = cols(dauid2021 = col_character()))
reserves <- tibble(
  reserve_das_study_area   = sum(extra$reserve),
  reserve_csds_study_area  = n_distinct(extra$csduid[extra$reserve]),
  reserve_das_in_analysis  = sum(da$reserve & da$pop_total > 0, na.rm = TRUE),
  reserve_das_no_residents = reserve_das_study_area - reserve_das_in_analysis,
  reserve_residents        = sum(da$pop_total[da$reserve], na.rm = TRUE),
  reserve_res_top_heavy    = sum(da$pop_total[da$reserve & da$top_heavy], na.rm = TRUE),
  reserve_res_top_displ    = sum(da$pop_total[da$reserve & da$top_displ], na.rm = TRUE),
  indig_residents          = sum(da$indig_yes, na.rm = TRUE),
  indig_on_reserve         = sum(da$indig_yes[da$reserve], na.rm = TRUE)
)
print(reserves, width = Inf)

# Reserves with residents in the most affected fifth (heavy damage), for the text
da |> filter(reserve, top_heavy) |> group_by(csdname) |>
  summarise(residents = sum(pop_total)) |> arrange(desc(residents)) |> print(n = 30)

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_indigenous_housing.csv")
write_csv(reserves, "data/reserves_summary.csv")
