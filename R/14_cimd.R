# =============================================================================
# 14_cimd.R
# Modelled earthquake damage by the Canadian Index of Multiple Deprivation
#
# The Canadian Index of Multiple Deprivation (CIMD), 2021, scores every
# dissemination area on four dimensions, built by Statistics Canada from the
# 2021 census:
#   residential instability      (for example, renting, living alone, moving)
#   economic dependency          (for example, older age, income from
#                                 government transfers, not in the labour force)
#   ethno-cultural composition   (for example, recent immigrants, visible
#                                 minority, no knowledge of English or French)
#   situational vulnerability    (for example, low education, housing in need
#                                 of major repairs, Indigenous identity,
#                                 lone-parent families)
# Higher scores mean more of the dimension. Statistics Canada describes the
# dimensions as measures of characteristics, not as judgments of a place.
#
# This script uses the BC version of the index (scores and fifths computed
# within BC), as Statistics Canada recommends for comparisons within one
# region.
#
# Analyses, for each dimension
#   1. Gradient by fifth: displacement at 90 days per 1,000 night-time
#      occupants, and the share of buildings with heavy damage, for each
#      quintile (1 = least, 5 = most). Rate ratio, quintile 5 vs quintile 1,
#      with a cluster bootstrap over DAs (2,000 resamples, percentile 95% CI).
#   2. Concentration index: residents ranked from the highest to the lowest
#      score, as in R/06 (negative = burden concentrated where the score is
#      high). Same formula and bootstrap as R/06.
#
# Licence: Statistics Canada, Canadian Index of Multiple Deprivation 2021,
# Open Government Licence - Canada.
# Source: https://open.canada.ca/data/en/dataset/ec6dc8e7-2fa0-4e49-8969-38541ca0a34d
# File:   multiple_deprivation_2021.gdb.zip, saved in data-raw/cimd/
#
# Input:  data/da_results.csv, data-raw/cimd/multiple_deprivation_2021.gdb.zip
# Output: data/results_cimd_gradient.csv       rates by fifth, and Q5 vs Q1
#         data/results_cimd_concentration.csv  concentration indices
# =============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)

set.seed(20261208)  # bootstrap reproducibility
n_boot <- 2000

# -----------------------------------------------------------------------------
# 1. Data
# -----------------------------------------------------------------------------
cimd_file <- "/vsizip/data-raw/cimd/multiple_deprivation_2021.gdb.zip"
cimd <- st_read(cimd_file, layer = "multiple_deprivation_bc_DA", quiet = TRUE) |>
  st_drop_geometry() |>
  select(dauid2021 = DAUID, ends_with("_Q"), ends_with("_S"))

dims <- c(Residential_instability    = "Residential instability",
          Economic_dependency        = "Economic dependency",
          Ethno_cultural_composition = "Ethno-cultural composition",
          Situational_vulnerability  = "Situational vulnerability")

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
  inner_join(cimd, by = "dauid2021") |>
  mutate(heavy_n = heavy * bldg_total)

# Coverage: DAs and residents with a CIMD score
c(das = nrow(da), residents = sum(da$pop_total))

# -----------------------------------------------------------------------------
# 2. Gradient by fifth (quintile) of each dimension
# -----------------------------------------------------------------------------
# Rates for one set of DAs: displacement per 1,000 occupants, and % of
# buildings with heavy damage, by quintile
rates_by_q <- function(d, qcol) {
  d |>
    filter(!is.na(.data[[qcol]])) |>
    group_by(q = .data[[qcol]]) |>
    summarise(displ_rate = 1000 * sum(res_displ_90d) / sum(occ_night),
              heavy_pct  = 100 * sum(heavy_n, na.rm = TRUE) / sum(bldg_total[!is.na(heavy_n)]),
              residents  = sum(pop_total), .groups = "drop")
}

gradient_one <- function(dim) {
  qcol <- paste0(dim, "_Q")
  d <- filter(da, !is.na(.data[[qcol]]), occ_night > 0)
  est <- rates_by_q(d, qcol)
  q5q1 <- function(r) c(displ = r$displ_rate[r$q == 5] / r$displ_rate[r$q == 1],
                        heavy = r$heavy_pct[r$q == 5]  / r$heavy_pct[r$q == 1])
  boot <- replicate(n_boot, q5q1(rates_by_q(d[sample.int(nrow(d), replace = TRUE), ], qcol)))
  est |>
    mutate(dimension = dims[[dim]], .before = 1) |>
    mutate(rr_displ_q5q1 = q5q1(est)[["displ"]],
           rr_displ_lo = quantile(boot["displ", ], 0.025, names = FALSE),
           rr_displ_hi = quantile(boot["displ", ], 0.975, names = FALSE),
           rr_heavy_q5q1 = q5q1(est)[["heavy"]],
           rr_heavy_lo = quantile(boot["heavy", ], 0.025, names = FALSE),
           rr_heavy_hi = quantile(boot["heavy", ], 0.975, names = FALSE))
}

gradient <- map(names(dims), gradient_one) |> list_rbind()
gradient |>
  mutate(across(where(is.double), \(x) round(x, 2))) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 3. Concentration indices (same method as R/06)
# -----------------------------------------------------------------------------
conc_index <- function(h, w, rank_by) {
  o <- order(rank_by, h)  # ties broken by the outcome, conservatively
  h <- h[o]; w <- w[o]
  r <- (cumsum(w) - w / 2) / sum(w)
  mu <- sum(w * h) / sum(w)
  2 * sum(w * (h - mu) * (r - 0.5)) / (sum(w) * mu)
}

conc_one <- function(dim, measure) {
  scol <- paste0(dim, "_S")
  d <- filter(da, !is.na(.data[[scol]]), !is.na(.data[[measure]]))
  rk <- -d[[scol]]  # highest score first, as for % low income in R/06
  est <- conc_index(d[[measure]], d$pop_total, rk)
  b <- replicate(n_boot, {
    i <- sample.int(nrow(d), replace = TRUE)
    conc_index(d[[measure]][i], d$pop_total[i], rk[i])
  })
  tibble(dimension = dims[[dim]], measure = measure, n_da = nrow(d), index = est,
         lo = quantile(b, 0.025, names = FALSE), hi = quantile(b, 0.975, names = FALSE))
}

conc <- expand_grid(dim = names(dims), measure = c("displ", "heavy")) |>
  pmap(conc_one) |> list_rbind()
conc |> mutate(across(c(index, lo, hi), \(x) round(x, 3))) |> print(n = Inf)

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(gradient, "data/results_cimd_gradient.csv")
write_csv(conc, "data/results_cimd_concentration.csv")
