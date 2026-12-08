# =============================================================================
# 11_liquefaction.R
# Water, part 2: who lives in neighbourhoods with high liquefaction hazard in
# western Metro Vancouver.
#
# NRCan's Cascadia scenario covers shaking only. Liquefaction is when shaking
# makes water-saturated sandy soil lose strength and behave like a liquid, so
# the ground settles, cracks, or spreads. This script adds the Metro Vancouver
# Seismic Microzonation Mapping Project (MVSMMP) liquefaction maps as context.
# It does not change NRCan's damage estimates.
#
# Maps (Borealis, used with the map authors' permission for this
# non-commercial site; results released under CC BY 4.0, original layers not
# redistributed). Also credit the project page, https://metrovanmicromap.ca/
#   Map 13  Seismic-Induced Liquefaction Hazard Potential, 2% probability of
#           exceedance in 50 years (2,475-year return period).
#           doi:10.5683/SP3/X23A5D. MAIN RESULT.
#   Map 12  The same at 10% in 50 years (475-year return period).
#           doi:10.5683/SP3/2OSVI0. Sensitivity analysis.
#   Map 03  Liquefaction Susceptibility (soil only, no shaking level).
#           doi:10.5683/SP3/68QQXS. Sensitivity analysis.
#
# Maps 12 and 13 give, for each geological subunit, the median of an index
# (LPIish) calculated at cone penetration test and other sites. The map
# legend names six bands:
#   0 to 2 none to very low, 2.1 to 5 low, 5.1 to 10 moderate,
#   10.1 to 15 high, 15.1 to 25 very high, over 25 severe.
# These maps combine shaking from all earthquake sources over a return period.
# They are not a Cascadia M9.0 scenario.
#
# Scope: the MVSMMP study area covers western Metro Vancouver only. Analyses
# use study DAs with at least half their area inside it ("mapped DAs").
#
# Exposure (planar overlay in NAD83 / UTM zone 10N, the maps' own CRS)
#   liq_share   share of each DA's area in the "very high" or "severe" band
#   liq_flag    DA with at least half its area in those bands (main definition)
#   res_<band>  residents in each band, assuming residents are spread evenly
#               over the DA's area (areal weighting; an approximation)
#
# Rate ratios use the same groups, comparison groups, and bootstrap as R/03
# (2,000 DA resamples, percentile 95% CIs).
#
# Input:  data/da_analysis.csv, data/da_results.csv, DA boundary zip
#         (R/00_config.R), and the unpacked MVSMMP layer packages in
#         data-raw/mvsmmp/ (see README, "How to reproduce")
# Output: data/results_liquefaction.csv          rate ratios (main and sensitivity)
#         data/liquefaction_by_csd.csv           residents by band, by municipality
#         data/liquefaction_residents_by_band.csv residents by band, all mapped DAs
#         data/da_liquefaction.csv               per-DA shares and flags
# =============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)

source("R/00_config.R")
source("R/rr_functions.R")

set.seed(20261207)  # bootstrap reproducibility
sf_use_s2(FALSE)    # planar overlay

crs_utm <- 26910    # NAD83 / UTM zone 10N, as supplied
mv_dir  <- "data-raw/mvsmmp"

# -----------------------------------------------------------------------------
# 1. MVSMMP layers
# -----------------------------------------------------------------------------
# Layer packages (.lpkx) from Borealis, unpacked with: bsdtar -xf mapNN.lpkx -C mapNN
read_mv <- function(path) {
  st_read(file.path(mv_dir, path), quiet = TRUE) |>
    st_zm() |>
    st_transform(crs_utm) |>
    st_make_valid()
}

study_area <- read_mv("map03/commondata/gis2023/StudyArea.shp") |> st_union()

# Hazard bands from the map legend (upper bounds 2, 5, 10, 15, 25)
band_breaks <- c(-Inf, 2, 5, 10, 15, 25, Inf)
band_labels <- c("none_verylow", "low", "moderate", "high", "veryhigh", "severe")
to_band <- function(x) cut(x, band_breaks, labels = band_labels)

lpi <- read_mv("map13/commondata/shapefile_all/LPI_Polygon.shp") |>
  transmute(band13 = to_band(LPIISH_247),   # Map 13, 2,475-year
            band12 = to_band(LPIISH_475))   # Map 12, 475-year (same polygons)

# Map 03: this study's ranking (field Liquefac_1), not Youd and Perkins (1978)
sus <- read_mv("map03/commondata/mvsmmp_map03_lqsusceptibility/LQ_Susceptibility.shp") |>
  transmute(sus = Liquefac_1)

# -----------------------------------------------------------------------------
# 2. Study DAs and their overlap with each layer
# -----------------------------------------------------------------------------
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()))

da_geo <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
                  query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID) |>
  filter(dauid2021 %in% da_res$dauid2021) |>
  st_transform(crs_utm) |>
  st_make_valid()
da_geo$da_area <- as.numeric(st_area(da_geo))

# Area of each DA piece that falls in each category of a layer
overlap_area <- function(layer, col) {
  x <- st_intersection(select(da_geo, dauid2021), layer)
  tibble(dauid2021 = x$dauid2021, cat = as.character(x[[col]]),
         area = as.numeric(st_area(x))) |>
    group_by(dauid2021, cat) |>
    summarise(area = sum(area), .groups = "drop")
}

cov  <- overlap_area(mutate(st_sf(geometry = study_area), cat = "mapped"), "cat")
a13  <- overlap_area(lpi, "band13")
a12  <- overlap_area(lpi, "band12")
a03  <- overlap_area(sus, "sus")

# Share of each DA's area in a set of categories (0 where no overlap)
share_in <- function(areas, cats) {
  areas |>
    filter(cat %in% cats) |>
    group_by(dauid2021) |>
    summarise(a = sum(area)) |>
    right_join(st_drop_geometry(da_geo), by = "dauid2021") |>
    transmute(dauid2021, share = pmin(coalesce(a, 0) / da_area, 1))
}

da_liq <- share_in(cov, "mapped") |> rename(mapped_share = share) |>
  left_join(share_in(a13, c("veryhigh", "severe")) |> rename(liq_share = share),   by = "dauid2021") |>
  left_join(share_in(a13, "severe")                |> rename(sev_share = share),   by = "dauid2021") |>
  left_join(share_in(a12, c("veryhigh", "severe")) |> rename(liq12_share = share), by = "dauid2021") |>
  left_join(share_in(a03, c("High", "Very High"))  |> rename(sus_share = share),   by = "dauid2021")

# -----------------------------------------------------------------------------
# 3. Join to the census and scenario data; keep mapped DAs
# -----------------------------------------------------------------------------
da <- read_csv(da_analysis_file, col_types = cols(dauid2021 = col_character())) |>
  select(-any_of("region")) |>
  inner_join(select(da_res, dauid2021, region, heavy, top_heavy), by = "dauid2021") |>
  inner_join(da_liq, by = "dauid2021") |>
  filter(mapped_share >= 0.5) |>
  mutate(liq_flag   = liq_share   >= 0.5,
         sev_flag   = sev_share   >= 0.5,
         liq12_flag = liq12_share >= 0.5,
         sus_flag   = sus_share   >= 0.5,
         both       = liq_flag & top_heavy)

nrow(da)  # mapped DAs (expect about 3,210)

# Overall exposure
da |> summarise(
  das = n(), residents = sum(pop_total),
  das_liq = sum(liq_flag), res_liq = sum(pop_total[liq_flag]),
  das_both = sum(both), res_both = sum(pop_total[both]))

# -----------------------------------------------------------------------------
# 4. Residents by hazard band (areal weighting), Maps 13 and 12
# -----------------------------------------------------------------------------
res_by_band <- function(areas, map_label) {
  areas |>
    inner_join(select(st_drop_geometry(da_geo), dauid2021, da_area), by = "dauid2021") |>
    inner_join(select(da, dauid2021, csdname, pop_total), by = "dauid2021") |>
    mutate(res = pop_total * area / da_area, map = map_label,
           band = factor(cat, levels = band_labels))
}
bands <- bind_rows(res_by_band(a13, "Map 13 (2,475-year)"),
                   res_by_band(a12, "Map 12 (475-year)"))

band_totals <- bands |>
  group_by(map, band) |>
  summarise(residents = round(sum(res)), .groups = "drop")
print(band_totals, n = Inf)

# -----------------------------------------------------------------------------
# 5. Rate ratios
# -----------------------------------------------------------------------------
groups <- names(make_groups(da))
rr_set <- function(flag, measure, label) {
  map(groups, \(g) run_rr(da, g, measure, flag)) |>
    list_rbind() |>
    mutate(outcome = label, .before = 1)
}

results <- bind_rows(
  rr_set("liq_flag",   "liq_share",   "Map 13: very high or severe (main)"),
  rr_set("sev_flag",   "sev_share",   "Map 13: severe only (sensitivity)"),
  rr_set("liq12_flag", "liq12_share", "Map 12: very high or severe (sensitivity)"),
  rr_set("sus_flag",   "sus_share",   "Map 03: high or very high susceptibility (sensitivity)"),
  rr_set("both",       "liq_share",   "Map 13 very high or severe, and most shaken fifth")
)

results |>
  mutate(across(c(rr, rr_lo, rr_hi), \(x) round(x, 2))) |>
  select(outcome, group_label, pct_group_in_top, pct_comp_in_top, rr, rr_lo, rr_hi) |>
  print(n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 6. By municipality: residents in each Map 13 band, and in flagged DAs
# -----------------------------------------------------------------------------
by_csd <- bands |>
  filter(map == "Map 13 (2,475-year)") |>
  group_by(csdname, band) |>
  summarise(res = sum(res), .groups = "drop") |>
  pivot_wider(names_from = band, values_from = res, values_fill = 0,
              names_prefix = "res13_", names_expand = TRUE) |>
  right_join(da |> group_by(csdname) |>
               summarise(pop = sum(pop_total),
                         res_in_liq_das = sum(pop_total[liq_flag]),
                         res_both = sum(pop_total[both])),
             by = "csdname") |>
  mutate(across(starts_with("res"), round),
         pct_veryhigh_severe = 100 * (res13_veryhigh + res13_severe) / pop) |>
  arrange(desc(res13_veryhigh + res13_severe))
print(by_csd, n = 30, width = Inf)

# -----------------------------------------------------------------------------
# 7. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_liquefaction.csv")
write_csv(by_csd, "data/liquefaction_by_csd.csv")
write_csv(band_totals, "data/liquefaction_residents_by_band.csv")
write_csv(select(da, dauid2021, mapped_share, liq_share, sev_share, liq12_share,
                 sus_share, liq_flag, both),
          "data/da_liquefaction.csv")
