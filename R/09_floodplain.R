# =============================================================================
# 09_floodplain.R
# Water, part 1: who lives in neighbourhoods that are both in a mapped river
# floodplain and in the most shaken fifth of neighbourhoods in the scenario.
#
# NRCan's scenario covers shaking only. This script adds one open, official
# flood layer as context; it does not model flooding.
#
# Flood layer: Province of British Columbia, "Mapped
# Floodplains in BC (Historical)", BC Data Catalogue,
# WHSE_BASEMAPPING.CWB_FLOODPLAINS_BC_AREA_SVW. Open Government Licence - BC.
# These are 200-year river floodplains and alluvial fans digitized from
# 1:5,000 mapsheets designated between 1976 and 1997. They do not cover coastal
# or tsunami flooding, and they do not cover the diked Fraser delta (Richmond,
# most of Delta), so the results describe river floodplains only.
#
# Exposure
#   fp_share  share of each 2021 DA's land area inside a mapped floodplain or
#             alluvial fan (planar overlay in BC Albers, EPSG:3005)
#   fp_res    residents in the floodplain, assuming residents are spread evenly
#             over each DA's area (areal weighting; an approximation)
#   in_fp     DA with at least half its area in a floodplain (main definition)
#   both      in_fp and in the most affected fifth for heavy building damage
#
# Rate ratios use the same groups, comparison groups, and bootstrap as R/03
# (2,000 DA resamples, percentile 95% CIs). The "measure" passed to run_rr is
# fp_share, so the ratio of means compares the average floodplain share of the
# group's DAs with the comparison group's.
#
# Sensitivity: DAs with any overlap of 10% or more counted as in a floodplain.
#
# Input:  data/da_analysis.csv, data/da_results.csv, DA boundary zip
#         (R/00_config.R), and the floodplain layer (downloaded below if absent)
# Output: data/results_floodplain.csv      rate ratios (main and sensitivity)
#         data/floodplain_by_csd.csv       residents in floodplains by municipality
#         data/da_floodplain.csv           per-DA floodplain share and flags
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261209)  # bootstrap reproducibility
sf_use_s2(FALSE)    # planar overlay in BC Albers

# -----------------------------------------------------------------------------
# 1. Floodplain layer (WFS download from the BC Data Catalogue, cached)
# -----------------------------------------------------------------------------
fp_file <- "data-raw/bc_floodplains_historical.geojson"
if (!file.exists(fp_file)) {
  wfs <- paste0("https://openmaps.gov.bc.ca/geo/pub/wfs?service=WFS&version=2.0.0",
                "&request=GetFeature&outputFormat=json&srsName=EPSG:3005",
                "&typeName=WHSE_BASEMAPPING.CWB_FLOODPLAINS_BC_AREA_SVW")
  download.file(wfs, fp_file, mode = "wb")
}

fp <- st_read(fp_file, quiet = TRUE) |>
  st_set_crs(3005) |>
  filter(FEATURE_NAME %in% c("Floodplain", "Alluvial Fan")) |>   # drop "Nothing" areas
  st_make_valid() |>
  st_union()

# -----------------------------------------------------------------------------
# 2. Share of each study DA inside a floodplain
# -----------------------------------------------------------------------------
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()))

da_geo <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
                  query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID) |>
  filter(dauid2021 %in% da_res$dauid2021) |>
  st_transform(3005) |>
  st_make_valid()

# Area of each DA, and area of its overlap with the floodplain layer
da_geo$da_area <- as.numeric(st_area(da_geo))
overlap <- st_intersection(da_geo, fp)
overlap <- tibble(dauid2021 = overlap$dauid2021, fp_area = as.numeric(st_area(overlap))) |>
  group_by(dauid2021) |> summarise(fp_area = sum(fp_area))

# DAs with no overlap get 0
da_fp <- st_drop_geometry(da_geo) |>
  left_join(overlap, by = "dauid2021") |>
  transmute(dauid2021, fp_share = pmin(coalesce(fp_area, 0) / da_area, 1))

# -----------------------------------------------------------------------------
# 3. Join to the census and scenario data
# -----------------------------------------------------------------------------
da <- read_csv(da_analysis_file, col_types = cols(dauid2021 = col_character())) |>
  select(-any_of("region")) |>
  inner_join(select(da_res, dauid2021, region, heavy, top_heavy), by = "dauid2021") |>
  inner_join(da_fp, by = "dauid2021") |>
  mutate(fp_res  = pop_total * fp_share,
         in_fp   = fp_share >= 0.5,
         in_fp10 = fp_share >= 0.1,
         both    = in_fp & top_heavy,
         both10  = in_fp10 & top_heavy)

nrow(da)  # expect 5,584

# Overall exposure
da |> summarise(
  das_in_fp = sum(in_fp), res_in_fp_das = sum(pop_total[in_fp]),
  res_in_fp_areal = sum(fp_res),
  das_both = sum(both), res_both = sum(pop_total[both]))

# -----------------------------------------------------------------------------
# 4. Rate ratios: living in a DA that is both floodplain and most shaken
# -----------------------------------------------------------------------------
groups <- names(make_groups(da))
rr_set <- function(flag, label) {
  map(groups, \(g) run_rr(da, g, "fp_share", flag)) |>
    list_rbind() |>
    mutate(outcome = label, .before = 1)
}

results <- bind_rows(
  rr_set("in_fp",  "Floodplain (at least half the DA)"),
  rr_set("both",   "Floodplain and most shaken fifth (main)"),
  rr_set("both10", "Floodplain (10% or more of the DA) and most shaken fifth (sensitivity)")
)

results |>
  mutate(across(c(rr, rr_lo, rr_hi), \(x) round(x, 2))) |>
  select(outcome, group_label, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 5. By municipality: residents in floodplain DAs, and in DAs that are both
# -----------------------------------------------------------------------------
by_csd <- da |>
  group_by(csdname) |>
  summarise(pop = sum(pop_total),
            res_in_fp = sum(pop_total[in_fp]),
            res_both = sum(pop_total[both]),
            pct_in_fp = 100 * res_in_fp / pop) |>
  filter(res_in_fp > 0 | csdname %in% story_places) |>
  arrange(desc(res_in_fp))
print(by_csd, n = 30)

# -----------------------------------------------------------------------------
# 6. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_floodplain.csv")
write_csv(by_csd,  "data/floodplain_by_csd.csv")
write_csv(select(da, dauid2021, fp_share, in_fp, both), "data/da_floodplain.csv")
