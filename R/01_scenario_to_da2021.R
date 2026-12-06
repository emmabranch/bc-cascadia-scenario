# =============================================================================
# 01_scenario_to_da2021.R
# Move NRCan's Cascadia M9.0 scenario results from 2016 dissemination areas
# (DAs) onto 2021 DAs, so they can be joined to the 2021 Census Profile.
#
# Why: NRCan's settled areas carry 2016 DA codes. In the study area, 5,091 of
# 5,401 2016 DAs are unchanged in 2021; 310 were split, merged, or redrawn.
#
# Method: for each 2016 DA, its results are shared among the 2021 DAs it
# overlaps in proportion to 2021 population, summed over the 2021 dissemination
# blocks (DBs) that link them in StatCan's correspondence file. If a 2016 DA has
# no 2021 population, dwellings are used, then land area. A 2016 DA that maps
# to a single 2021 DA (unchanged, or merged into a larger DA) passes through
# whole with a weight of 1.
#
# Assumption (state in methods): within a changed DA, damage and casualties are
# spread in proportion to residents. Checked by a sensitivity analysis later.
#
# Input:  data-raw/ files named in R/00_config.R
# Output: data/scenario_da2021.csv, one row per 2021 DA in the study area
# =============================================================================

library(sf)
library(dplyr)
library(readr)

source("R/00_config.R")

# -----------------------------------------------------------------------------
# 1. NRCan settled-area results, summed to 2016 DAs
# -----------------------------------------------------------------------------
# Read straight from the zip with GDAL's /vsizip/ path, so nothing is unzipped.
# Geometry is not needed here, so it is dropped.
nrcan_path <- file.path("/vsizip", nrcan_zip, nrcan_gpkg)

# NRCan's night-time occupants per settled area, used as the denominator for
# the displacement rate so that numerator and denominator come from the same
# model. They are only in the per-building (asset) files: occupants are in the
# consequences file and the settled-area ID is in the damage-by-asset file, so
# the two are joined on the asset ID and summed. All occupancy types are kept
# (not only residential), because NRCan's displacement counts include a few
# people in civic and commercial buildings; with all types, displaced residents
# never exceed night-time occupants in any settled area.
asset_occ <- read_csv(nrcan_consequences_csv,
                      col_select = c(asset_ref, occupants_day, occupants_night),
                      col_types = cols(asset_ref = col_character(), .default = col_double()))
asset_sa  <- read_csv(nrcan_dmgbyasset_csv,
                      col_select = c(asset_id, sauid),
                      col_types = cols(.default = col_character()))
stopifnot(nrow(asset_occ) == nrow(asset_sa), setequal(asset_occ$asset_ref, asset_sa$asset_id))

occ_sa <- asset_sa |>
  inner_join(asset_occ, by = c("asset_id" = "asset_ref")) |>
  group_by(Sauid = sauid) |>
  summarise(occ_night = sum(occupants_night),
            occ_day   = sum(occupants_day),  # for the day vs night comparison (R/06)
            .groups = "drop")

sum(occ_sa$occ_night)  # expect about 4.65 million (all BC; close to the 2016 Census population)

sa <- st_read(nrcan_path, layer = nrcan_layer, quiet = TRUE) |>
  st_drop_geometry() |>
  left_join(occ_sa, by = "Sauid") |>
  select(Sauid, dauid, ername, all_of(unname(scenario_vars)))

nrow(sa)  # expect 27,189 settled areas (all of BC)
stopifnot(!anyNA(sa$occ_night), !anyNA(sa$occ_day))
# Displaced residents should never exceed night-time occupants
stopifnot(all(sa$sCt_Res90_b0 <= sa$occ_night + 1e-6))

# Keep the two study-area economic regions, matched by name because the NRCan
# file has names but no economic region codes in a usable form
sa_study <- sa |>
  filter(grepl("^Lower Mainland|^Vancouver Island", ername))

da2016 <- sa_study |>
  group_by(dauid) |>
  summarise(across(all_of(unname(scenario_vars)), \(x) sum(x, na.rm = TRUE)),
            .groups = "drop") |>
  rename(dauid2016 = dauid)

nrow(da2016)  # expect 5,401 2016 DAs

# -----------------------------------------------------------------------------
# 2. 2021 DB weights: population, dwellings, and land area
# -----------------------------------------------------------------------------
gaf <- read_csv(unz(gaf_zip, gaf_csv),
                locale = locale(encoding = "latin1"),
                col_types = cols(.default = col_character())) |>
  filter(PRUID_PRIDU == "59") |>
  transmute(dbuid2021 = DBUID_IDIDU,
            db_pop    = as.numeric(DBPOP2021_IDPOP2021),
            db_dwell  = as.numeric(DBTDWELL2021_IDTLOG2021),
            db_area   = as.numeric(DBAREA2021_IDSUP2021))

# 103 BC DBs have a blank population and dwelling count (no published value;
# reason not checked, verify). They are treated as 0 so they get no share of a
# changed DA's results unless the whole 2016 DA has no population or dwellings.
sum(is.na(gaf$db_pop))  # expect 103
gaf <- gaf |>
  mutate(across(c(db_pop, db_dwell), \(x) coalesce(x, 0)))

sum(gaf$db_pop)  # expect 5,000,879 (BC, 2021 Census)

# -----------------------------------------------------------------------------
# 3. Correspondence: which 2021 DBs (and DAs) sit in each 2016 DA
# -----------------------------------------------------------------------------
corr <- read_csv(unz(corr_zip, corr_csv),
                 col_types = cols(.default = col_character())) |>
  transmute(dauid2021 = DAUID2021_ADIDU2021,
            dauid2016 = DAUID2016_ADIDU2016,
            dbuid2021 = DBUID2021_IDIDU2021,
            relflag   = DARELFLAG_ADINDREL) |>
  filter(startsWith(dauid2021, "59"))

# Every BC DB should have a weight; stop if not
stopifnot(all(corr$dbuid2021 %in% gaf$dbuid2021))

# Weight of each (2016 DA -> 2021 DA) pair, using the first basis that is
# non-zero for that 2016 DA: population, then dwellings, then land area
weights <- corr |>
  left_join(gaf, by = "dbuid2021") |>
  group_by(dauid2016, dauid2021) |>
  summarise(pop = sum(db_pop), dwell = sum(db_dwell), area = sum(db_area),
            relflag = first(relflag), .groups = "drop") |>
  group_by(dauid2016) |>
  mutate(basis = case_when(n() == 1       ~ "single 2021 DA",
                           sum(pop)   > 0 ~ "population",
                           sum(dwell) > 0 ~ "dwellings",
                           TRUE           ~ "land area"),
         # A 2016 DA that maps to one 2021 DA passes through whole (w = 1).
         # This also covers one unchanged DA (59370264) whose DBs have zero
         # population, dwellings, and recorded land area.
         w = case_when(basis == "single 2021 DA" ~ 1,
                       basis == "population"     ~ pop   / sum(pop),
                       basis == "dwellings"      ~ dwell / sum(dwell),
                       TRUE                      ~ area  / sum(area))) |>
  ungroup()

# Weights for each 2016 DA must add to 1
stopifnot(all(abs(tapply(weights$w, weights$dauid2016, sum) - 1) < 1e-9))

# How many changed 2016 DAs used each basis (expect 233 population and
# 77 mapping to a single 2021 DA, that is, merged into a larger DA)
weights |>
  filter(relflag != "1", dauid2016 %in% da2016$dauid2016) |>
  distinct(dauid2016, basis) |>
  count(basis)

# -----------------------------------------------------------------------------
# 4. Share the results out to 2021 DAs and check the totals
# -----------------------------------------------------------------------------
# Every study-area 2016 DA must be in the correspondence file
stopifnot(all(da2016$dauid2016 %in% weights$dauid2016))

da2021 <- da2016 |>
  inner_join(select(weights, dauid2016, dauid2021, w),
             by = "dauid2016", relationship = "one-to-many") |>
  mutate(across(all_of(unname(scenario_vars)), \(x) x * w)) |>
  group_by(dauid2021) |>
  summarise(across(all_of(unname(scenario_vars)), sum),
            n_dauid2016 = n_distinct(dauid2016),
            .groups = "drop")

# Rename to readable names (scenario_vars is name = NRCan field)
da2021 <- da2021 |> rename(all_of(scenario_vars))

# Totals before and after must match (study area: 18,268 complete,
# 576,509 displaced at 90 days, about 3,403 daytime deaths, $38.2 billion)
before <- colSums(da2016[unname(scenario_vars)])
after  <- colSums(da2021[names(scenario_vars)])
stopifnot(isTRUE(all.equal(unname(before), unname(after))))
round(after)

nrow(da2021)  # expect 5,601 2021 DAs with results

# -----------------------------------------------------------------------------
# 5. Save
# -----------------------------------------------------------------------------
write_csv(da2021, scenario_da2021_file)
