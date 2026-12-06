# =============================================================================
# 06_extra_analyses.R
# Three further analyses for the Findings page (the retrofit "number needed to
# treat" is in its own script, because it needs NRCan's retrofit asset file).
#
#   A. Day vs night deaths. NRCan models the same earthquake at two times of
#      day. The death rate per 100,000 occupants by day is compared with the
#      rate at night (rate ratio), for the study area and each municipality.
#      Occupants come from NRCan's own exposure model (R/01), so numerator and
#      denominator match.
#
#   B. How unevenly the burden falls.
#      - Lorenz curve and Gini coefficient: residents ranked by their DA's
#        displacement rate, against their cumulative share of displacement.
#      - Concentration curves and concentration indices: residents ranked from
#        the most to the least disadvantaged DA (by % low income, and by %
#        renter households). A negative index means the burden is concentrated
#        in more disadvantaged DAs; 0 means it is spread evenly.
#      Both use DA-level rates weighted by 2021 population, so each resident is
#      given their DA's rate (ecological, like the rest of the project).
#
#   C. Older housing (context only, not an equity group). Rate ratio for
#      dwellings built in 1980 or earlier vs 1981 or later, using the main
#      most-affected flags. NRCan's model already uses building age, so this
#      mostly shows the model working as expected; it is not an independent
#      finding.
#
# 95% CIs: DA cluster bootstrap (2,000 resamples, percentile intervals), as in
# R/03. They cover variation between areas only, not model uncertainty.
#
# Input:  data/da_analysis.csv, data/da_results.csv
# Output: data/results_day_night.csv       study area and municipalities
#         data/results_concentration.csv   Gini and concentration indices
#         data/curves_concentration.csv    curve points for the chart
#         data/results_older_housing.csv   rate ratios for older housing
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261208)  # bootstrap reproducibility
n_boot <- 2000

# DA data: census counts and scenario fields (R/02) plus measures and flags (R/03)
da <- read_csv(da_analysis_file, col_types = cols(dauid2021 = col_character())) |>
  select(-any_of(c("region"))) |>
  inner_join(read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
               select(dauid2021, region, heavy, displ, starts_with("top_")),
             by = "dauid2021")

nrow(da)  # expect 5,584 (DAs with scenario results and residents, as in R/03)

# Bootstrap helper: percentile 95% CI of a statistic over resampled DAs
boot_ci <- function(stat_fun, n) {
  b <- replicate(n_boot, stat_fun(sample.int(n, n, replace = TRUE)))
  quantile(b, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
}

# -----------------------------------------------------------------------------
# A. Day vs night deaths
# -----------------------------------------------------------------------------
# rate per 100,000 occupants; rate ratio = day rate / night rate
day_night <- function(d) {
  stat <- function(idx) {
    x <- d[idx, ]
    (sum(x$deaths_day) / sum(x$occ_day)) / (sum(x$deaths_night) / sum(x$occ_night))
  }
  ci <- boot_ci(stat, nrow(d))
  tibble(n_da = nrow(d),
         deaths_day = sum(d$deaths_day), deaths_night = sum(d$deaths_night),
         occ_day = sum(d$occ_day), occ_night = sum(d$occ_night),
         rate_day = 1e5 * sum(d$deaths_day) / sum(d$occ_day),
         rate_night = 1e5 * sum(d$deaths_night) / sum(d$occ_night),
         rr = stat(seq_len(nrow(d))), rr_lo = ci[1], rr_hi = ci[2])
}

dn_study <- day_night(da) |> mutate(area = "Study area", .before = 1)

# Municipalities with at least 20 daytime deaths in the scenario (smaller
# totals give unstable ratios)
big_csd <- da |> group_by(csdname) |> summarise(d = sum(deaths_day)) |>
  filter(d >= 20) |> pull(csdname)

dn_csd <- da |>
  filter(csdname %in% big_csd) |>
  group_split(csdname) |>
  map(\(d) day_night(d) |> mutate(area = d$csdname[1], .before = 1)) |>
  list_rbind()

day_night_results <- bind_rows(dn_study, dn_csd) |>
  mutate(occ_ratio = occ_day / occ_night) |>  # >1: more people there by day
  arrange(area != "Study area", desc(rr))

day_night_results |>
  mutate(across(c(rate_day, rate_night, rr, rr_lo, rr_hi, occ_ratio), \(x) round(x, 2))) |>
  select(area, deaths_day, deaths_night, rate_day, rate_night, rr, rr_lo, rr_hi, occ_ratio) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# B. Gini and concentration indices
# -----------------------------------------------------------------------------
# Weighted fractional rank of each DA (residents ranked by `rank_by`,
# ascending), then the covariance form of the concentration index:
#   C = 2 * sum(w * (h - mu) * (r - 0.5)) / (sum(w) * mu)
# With rank_by = the outcome itself this is the Gini coefficient.
conc_index <- function(h, w, rank_by) {
  o <- order(rank_by, h)  # ties broken by the outcome, conservatively
  h <- h[o]; w <- w[o]
  r <- (cumsum(w) - w / 2) / sum(w)
  mu <- sum(w * h) / sum(w)
  2 * sum(w * (h - mu) * (r - 0.5)) / (sum(w) * mu)
}

# Curve points: cumulative share of residents vs cumulative share of burden
conc_curve <- function(h, w, rank_by, n_points = 200) {
  o <- order(rank_by, h)
  cw <- cumsum(w[o]) / sum(w); ch <- cumsum(w[o] * h[o]) / sum(w * h)
  keep <- unique(c(1, round(seq(1, length(o), length.out = n_points)), length(o)))
  tibble(pop_share = c(0, cw[keep]), burden_share = c(0, ch[keep]))
}

# Rankings. Disadvantage is ranked from most to least disadvantaged, so the
# variable is negated (the highest % low income comes first).
rankings <- list(
  gini   = list(label = "Gini (ranked by the measure)",      rank = \(d, m) d[[m]]),
  lowinc = list(label = "Ranked by % low income (LIM-AT)",   rank = \(d, m) -d$pct_lowinc),
  renter = list(label = "Ranked by % renter households",     rank = \(d, m) -d$pct_renter)
)

conc_grid <- expand_grid(measure = c("heavy", "displ"), ranking = names(rankings))

conc_one <- function(measure, ranking) {
  d <- da |> filter(!is.na(.data[[measure]]),
                    if (ranking == "lowinc") !is.na(pct_lowinc) else TRUE,
                    if (ranking == "renter") !is.na(pct_renter) else TRUE)
  rk <- rankings[[ranking]]$rank(d, measure)
  est <- conc_index(d[[measure]], d$pop_total, rk)
  ci  <- boot_ci(\(idx) conc_index(d[[measure]][idx], d$pop_total[idx], rk[idx]), nrow(d))
  tibble(measure = measure, ranking = ranking, label = rankings[[ranking]]$label,
         n_da = nrow(d), index = est, lo = ci[1], hi = ci[2])
}

conc_results <- pmap(conc_grid, conc_one) |> list_rbind()
conc_results |> mutate(across(c(index, lo, hi), \(x) round(x, 3))) |> print(width = Inf)

# Curves for the chart
curves <- pmap(conc_grid, \(measure, ranking) {
  d <- da |> filter(!is.na(.data[[measure]]),
                    if (ranking == "lowinc") !is.na(pct_lowinc) else TRUE,
                    if (ranking == "renter") !is.na(pct_renter) else TRUE)
  conc_curve(d[[measure]], d$pop_total, rankings[[ranking]]$rank(d, measure)) |>
    mutate(measure = measure, ranking = ranking, .before = 1)
}) |> list_rbind()

# Plain-language check: share of displacement borne by the most affected
# 10% and 20% of residents (read from the Gini curve, which runs from least
# to most affected)
curves |>
  filter(ranking == "gini") |>
  group_by(measure) |>
  summarise(top10_share = 1 - approx(pop_share, burden_share, xout = 0.9)$y,
            top20_share = 1 - approx(pop_share, burden_share, xout = 0.8)$y)

# -----------------------------------------------------------------------------
# C. Older housing (context only)
# -----------------------------------------------------------------------------
older <- list(label = "Dwellings built 1980 or earlier", comparison = "Built 1981 or later",
              g = da$dw_1960_before + da$dw_1961_1980,
              c = da$dw_total_period - (da$dw_1960_before + da$dw_1961_1980))

older_results <- map(c("heavy", "displ"), \(m)
  run_rr(da, "older", m, paste0("top_", m), n_boot = n_boot, grp = older) |>
    mutate(measure = m, scope = "Study area", .before = 1)) |>
  list_rbind()

older_results |>
  mutate(across(c(rr, rr_lo, rr_hi, ratio_means, rm_lo, rm_hi), \(x) round(x, 2))) |>
  select(measure, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi, ratio_means, rm_lo, rm_hi)

# -----------------------------------------------------------------------------
# Save
# -----------------------------------------------------------------------------
write_csv(day_night_results, "data/results_day_night.csv")
write_csv(conc_results,      "data/results_concentration.csv")
write_csv(curves,            "data/curves_concentration.csv")
write_csv(older_results,     "data/results_older_housing.csv")
