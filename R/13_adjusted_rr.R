# =============================================================================
# 13_adjusted_rr.R
# Adjusted rate ratios: does each neighbourhood characteristic still go with
# more modelled damage once the others are taken into account?
#
# The rate ratios in R/03 are crude: each population group is compared on its
# own, and the groups overlap (many people living alone are also renters or
# older adults). This script fits ecological regression models at the 2021 DA
# level, so the characteristics can be considered together.
#
# Design: ecological, cross-sectional. The unit is the DA, so results describe
# neighbourhoods, not people. A rate ratio here compares neighbourhoods that
# differ by 10 percentage points in one characteristic (for example, 40% vs
# 30% renter households), holding the others fixed. It is a different measure
# from the group rate ratios in R/03 and the two should not be compared
# number for number.
#
# Outcomes (NRCan Cascadia M9.0 scenario, baseline)
#   displacement   residents displaced at 90 days; offset log(night-time
#                  occupants), as in the displacement rate used elsewhere
#   heavy damage   buildings with extensive or complete damage; offset
#                  log(all modelled buildings)
#
# Model: quasi-Poisson GLM with log link and offset. Quasi-Poisson allows for
# overdispersion and for the non-integer counts that come from NRCan's model
# and the 2016-to-2021 reallocation. Exposures are the six census percentages
# used in the rest of the site, each scaled per 10 percentage points.
#
# Models
#   crude      each characteristic on its own
#   adjusted   all six together (main result)
#   + region   adjusted, plus economic region (Vancouver Island and Coast vs
#              Lower Mainland-Southwest), because shaking differs by region
#   + housing  adjusted, plus % of dwellings built 1980 or earlier. Older
#              buildings lie on the path from neighbourhood to damage (NRCan's
#              model uses building age), so this model is explanatory, not a
#              confounder adjustment: it shows how much of each association
#              goes with older housing.
#
# Confidence intervals: 95% percentile intervals from a cluster bootstrap over
# DAs (2,000 resamples), as in R/03. Sensitivity: resampling whole
# municipalities (CSDs) instead, which allows for neighbouring DAs being
# alike (spatial clustering), for the adjusted displacement model.
#
# Input:  data/da_results.csv
# Output: data/results_adjusted_rr.csv
# =============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(purrr)

set.seed(20261208)  # bootstrap reproducibility
n_boot <- 2000

# -----------------------------------------------------------------------------
# 1. Data
# -----------------------------------------------------------------------------
exposures <- c(pct_renter = "Renter households", pct_lowinc = "In low income (LIM-AT)",
               pct_65plus = "Age 65 and over", pct_0_14 = "Age 0 to 14",
               pct_alone = "One-person households", pct_nolang = "No English or French")

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
  mutate(heavy_n = heavy * bldg_total,                       # heavy is a proportion (R/03)
         across(all_of(c(names(exposures), "pct_built_1980")), \(x) x / 10),  # per 10 points
         lm_region = as.integer(region == "Lower Mainland-Southwest"))

# Complete cases for every model, so all models use the same DAs
da <- da |>
  filter(if_all(all_of(c(names(exposures), "pct_built_1980")), \(x) !is.na(x)),
         occ_night > 0, bldg_total > 0, !is.na(heavy))
nrow(da)

# How strongly the characteristics go together (Pearson, DA level)
round(cor(select(da, all_of(names(exposures)), pct_built_1980)), 2)

# -----------------------------------------------------------------------------
# 2. Models
# -----------------------------------------------------------------------------
outcomes <- list(
  displ = list(label = "Displaced at 90 days",  y = "res_displ_90d", offset = "occ_night"),
  heavy = list(label = "Heavy building damage", y = "heavy_n",       offset = "bldg_total")
)

model_terms <- list(
  adjusted = names(exposures),
  region   = c(names(exposures), "lm_region"),
  housing  = c(names(exposures), "pct_built_1980")
)

# Fit one quasi-Poisson model and return log rate ratios for the exposures
fit_one <- function(d, out, terms) {
  f <- reformulate(terms, response = out$y)
  m <- glm(f, family = quasipoisson(link = "log"), data = d,
           offset = log(d[[out$offset]]))
  coef(m)[intersect(names(exposures), terms)]
}

# Crude models: one fit per exposure
fit_crude <- function(d, out) {
  map_dbl(names(exposures), \(x) fit_one(d, out, x)) |> set_names(names(exposures))
}

fit_model <- function(d, out, model) {
  if (model == "crude") fit_crude(d, out) else fit_one(d, out, model_terms[[model]])
}

# Point estimate plus bootstrap CI; `cluster` gives the resampling unit
run_model <- function(out_key, model, cluster = "dauid2021", B = n_boot) {
  out <- outcomes[[out_key]]
  est <- fit_model(da, out, model)
  ids <- split(seq_len(nrow(da)), da[[cluster]])
  boot <- replicate(B, {
    pick <- sample(names(ids), length(ids), replace = TRUE)
    fit_model(da[unlist(ids[pick], use.names = FALSE), ], out, model)
  })
  tibble(outcome = out$label, model = model,
         resample = if (cluster == "dauid2021") "DA" else "Municipality",
         exposure = names(est), exposure_label = exposures[names(est)],
         n_da = nrow(da),
         rr = exp(est),
         rr_lo = exp(apply(boot, 1, quantile, 0.025, names = FALSE)),
         rr_hi = exp(apply(boot, 1, quantile, 0.975, names = FALSE)))
}

grid <- expand_grid(out_key = names(outcomes),
                    model = c("crude", "adjusted", "region", "housing"))
results <- pmap(grid, \(out_key, model) run_model(out_key, model)) |> list_rbind()

# Sensitivity: municipality (CSD) cluster bootstrap for the main model
results <- bind_rows(results, run_model("displ", "adjusted", cluster = "csduid"))

results |>
  mutate(across(c(rr, rr_lo, rr_hi), \(x) round(x, 2))) |>
  select(outcome, model, resample, exposure, rr, rr_lo, rr_hi) |>
  print(n = Inf)

# -----------------------------------------------------------------------------
# 3. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_adjusted_rr.csv")
