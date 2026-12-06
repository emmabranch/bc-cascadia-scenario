# =============================================================================
# rr_functions.R
# Shared functions for the rate ratio analyses (R/03 main results and
# R/04 sensitivity analyses). Source after R/00_config.R.
# Needs dplyr and tibble (loaded by the calling script).
# =============================================================================

# -----------------------------------------------------------------------------
# Most-affected flag: top share of DAs by a measure, weighted by population
# -----------------------------------------------------------------------------
# Sort DAs from most to least affected and flag those whose population, added
# up in that order, falls within the first `share` of residents (default 20%).
# DAs with a missing measure are never flagged.
flag_top <- function(measure, pop, share = 0.2) {
  ord <- order(measure, decreasing = TRUE, na.last = NA)
  cum_before <- cumsum(pop[ord]) - pop[ord]
  flag <- rep(FALSE, length(measure))
  flag[ord] <- cum_before < share * sum(pop[ord])
  flag
}

# -----------------------------------------------------------------------------
# Population groups and their comparison groups (counts per DA)
# -----------------------------------------------------------------------------
# Built from whichever set of DAs is passed in, so the same definitions can be
# used on the full data or on a subset (for example, unchanged DAs only).
make_groups <- function(da) {
  age_15_64 <- da$age_total - da$age_0_14 - da$age_65plus
  list(
    renter = list(label = "Renter households",      comparison = "Owner households",
                  g = da$hh_renter,     c = da$hh_total_tenure - da$hh_renter),
    lowinc = list(label = "In low income (LIM-AT)", comparison = "Not in low income",
                  g = da$lim_at_count,  c = da$lim_total - da$lim_at_count),
    age65  = list(label = "Age 65 and over",        comparison = "Age 15 to 64",
                  g = da$age_65plus,    c = age_15_64),
    age014 = list(label = "Age 0 to 14",            comparison = "Age 15 to 64",
                  g = da$age_0_14,      c = age_15_64),
    alone  = list(label = "One-person households",  comparison = "All other households",
                  g = da$hh_one_person, c = da$hh_total_size - da$hh_one_person),
    nolang = list(label = "No English or French",   comparison = "Knows English or French",
                  g = da$lang_neither,  c = da$lang_total - da$lang_neither)
  )
}

# -----------------------------------------------------------------------------
# Point estimates for one set of DAs (rows `idx`, possibly repeated)
# -----------------------------------------------------------------------------
#   rr          = share of the group living in most-affected DAs
#                 / share of the comparison group living there
#   ratio_means = population-weighted mean of the measure for the group
#                 / the same for the comparison group (uses every DA)
estimate <- function(g, c, top, m, idx) {
  g <- g[idx]; c <- c[idx]; top <- top[idx]; m <- m[idx]
  rr <- (sum(g[top]) / sum(g)) / (sum(c[top]) / sum(c))
  rm <- (sum(g * m) / sum(g)) / (sum(c * m) / sum(c))
  c(rr = rr, ratio_means = rm)
}

# -----------------------------------------------------------------------------
# Estimates with 95% cluster-bootstrap CIs for one group
# -----------------------------------------------------------------------------
# da:        data frame of DAs (already restricted to the scope of interest)
# group_key: name in make_groups()
# measure:   column of da with the damage measure
# top_col:   column of da with the most-affected flag (held fixed in resampling,
#            because it comes from the scenario, not from sampling)
# DAs are resampled with replacement; percentile intervals.
# grp:       optional; a list(label, comparison, g, c) for a group that is not
#            in make_groups() (used for older housing in R/06)
run_rr <- function(da, group_key, measure, top_col, n_boot = 2000,
                   grp = make_groups(da)[[group_key]]) {
  keep <- !is.na(grp$g) & !is.na(grp$c) & grp$c >= 0 & !is.na(da[[measure]])
  g <- grp$g[keep]; c <- grp$c[keep]; top <- da[[top_col]][keep]; m <- da[[measure]][keep]
  n <- length(g)

  est  <- estimate(g, c, top, m, seq_len(n))
  boot <- replicate(n_boot, estimate(g, c, top, m, sample.int(n, n, replace = TRUE)))

  tibble(
    group = group_key, group_label = grp$label, comparison = grp$comparison,
    n_da = n,
    group_n = sum(g), group_in_top = sum(g[top]),
    comp_n = sum(c),  comp_in_top = sum(c[top]),
    pct_group_in_top = 100 * sum(g[top]) / sum(g),
    pct_comp_in_top  = 100 * sum(c[top]) / sum(c),
    rr = est[["rr"]],
    rr_lo = quantile(boot["rr", ], 0.025, names = FALSE),
    rr_hi = quantile(boot["rr", ], 0.975, names = FALSE),
    ratio_means = est[["ratio_means"]],
    rm_lo = quantile(boot["ratio_means", ], 0.025, names = FALSE),
    rm_hi = quantile(boot["ratio_means", ], 0.975, names = FALSE)
  )
}
