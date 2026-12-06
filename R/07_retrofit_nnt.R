# =============================================================================
# 07_retrofit_nnt.R
# Retrofit "number needed to treat": how many buildings NRCan's retrofit
# variant upgrades for each resident kept housed (not displaced at 90 days)
# and for each daytime death avoided, for the study area and each municipality.
#
# Borrowed from clinical epidemiology, where the number needed to treat (NNT)
# is 1 / absolute risk reduction. Here it is simply
#     buildings upgraded / outcomes avoided
# using NRCan's baseline (_b0) and retrofit (_r1) results. These are
# differences between two model runs, not estimates from a sample, so no
# confidence intervals are given.
#
# Which buildings are "upgraded"? In NRCan's retrofit run, every building below
# moderate seismic code is raised to moderate code; buildings with a
# post-disaster function go to high code; unreinforced masonry can only reach
# low code (Hobbs, Journeay, and Rotheram 2021, GSC Open File 8806, section 2).
# The per-building files keep the same design-level labels in both runs, so
# upgraded buildings are identified as those whose modelled damage
# probabilities differ between the baseline and retrofit runs. In the study
# area these are almost all pre-code buildings, most low-code buildings, and a
# few moderate- and high-code buildings (likely post-disaster buildings raised
# to high code), which matches that description.
# A building that is upgraded but has no damage in either run would be missed;
# such buildings make no difference to the outcomes avoided. As a sensitivity
# analysis, all pre-code buildings are counted as upgraded instead.
#
# Input:  data-raw per-building damage files (baseline and retrofit) and the
#         baseline consequences file (number of buildings), plus the NRCan
#         settled-area GeoPackage (outcomes), all named in R/00_config.R
# Output: data/results_retrofit_nnt.csv
# =============================================================================

library(sf)
library(dplyr)
library(readr)

source("R/00_config.R")

# -----------------------------------------------------------------------------
# 1. Per-building damage in the two runs
# -----------------------------------------------------------------------------
damage_cols <- c("structural~no_damage", "structural~slight", "structural~moderate",
                 "structural~extensive", "structural~complete")

read_dmg <- function(path) {
  read_csv(path,
           col_select = all_of(c("asset_id", "EqDesLev", "sauid", "csdname", "ername", damage_cols)),
           col_types = cols(.default = col_character()))
}
b0 <- read_dmg(nrcan_dmgbyasset_csv)
r1 <- read_dmg(nrcan_dmgbyasset_r1_csv)

# The two files list the same buildings in the same way
stopifnot(nrow(b0) == nrow(r1), setequal(b0$asset_id, r1$asset_id))

# Number of buildings each asset row stands for
n_bldg <- read_csv(nrcan_consequences_csv,
                   col_select = c(asset_ref, number_of_buildings),
                   col_types = cols(asset_ref = col_character(), number_of_buildings = col_double()))

# An asset is upgraded if any damage-state probability changes between runs
changed <- b0 |>
  inner_join(select(r1, asset_id, all_of(damage_cols)), by = "asset_id", suffix = c("", "_r1"))
diff <- sapply(damage_cols, \(col) abs(as.numeric(changed[[col]]) - as.numeric(changed[[paste0(col, "_r1")]])))
changed$upgraded <- rowSums(diff) > 1e-9

assets <- changed |>
  select(asset_id, EqDesLev, sauid, csdname, ername, upgraded) |>
  inner_join(n_bldg, by = c("asset_id" = "asset_ref")) |>
  filter(grepl("^Lower Mainland|^Vancouver Island", ername))

# Buildings upgraded by baseline design level (pre-, low-, moderate-, high-code)
assets |>
  group_by(EqDesLev) |>
  summarise(buildings = sum(number_of_buildings),
            upgraded  = sum(number_of_buildings[upgraded]),
            pct_upgraded = round(100 * upgraded / buildings, 1))

# -----------------------------------------------------------------------------
# 2. Outcomes avoided, from the settled-area results
# -----------------------------------------------------------------------------
sa <- st_read(file.path("/vsizip", nrcan_zip, nrcan_gpkg), layer = nrcan_layer, quiet = TRUE) |>
  st_drop_geometry() |>
  transmute(sauid = Sauid,
            displ_avoided  = sCt_Res90_b0 - sCt_Res90_r1,
            deaths_avoided = sCt_CasDayL4_b0 - sCt_CasDayL4_r1,
            compl_avoided  = sDt_Complete_b0 - sDt_Complete_r1)

# Settled areas belong to one municipality (2016 CSD name, from the asset file)
sa_csd <- assets |>
  group_by(sauid, csdname) |>
  summarise(upgraded = sum(number_of_buildings[upgraded]),
            precode  = sum(number_of_buildings[EqDesLev == "PC"]),
            .groups = "drop")
stopifnot(!anyDuplicated(sa_csd$sauid))

sa_csd <- sa_csd |> inner_join(sa, by = "sauid")

# -----------------------------------------------------------------------------
# 3. Number needed to treat
# -----------------------------------------------------------------------------
nnt <- function(d) {
  d |>
    summarise(upgraded = sum(upgraded), precode = sum(precode),
              displ_avoided = sum(displ_avoided), deaths_avoided = sum(deaths_avoided),
              compl_avoided = sum(compl_avoided)) |>
    mutate(per_resident_housed   = upgraded / displ_avoided,  # main result
           # The same thing the other way up, easier to read when below 1
           housed_per_building   = displ_avoided / upgraded,
           per_death_avoided     = upgraded / deaths_avoided,
           per_complete_avoided  = upgraded / compl_avoided,
           # Sensitivity: count every pre-code building as upgraded
           per_resident_housed_pc = precode / displ_avoided)
}

study  <- nnt(sa_csd) |> mutate(area = "Study area", .before = 1)

# Municipalities where the retrofit avoids at least 1,000 displaced residents,
# plus the scroll story places
by_csd <- sa_csd |> group_by(area = csdname) |> nnt() |>
  filter(displ_avoided >= 1000 | area %in% story_places)

results <- bind_rows(study, arrange(by_csd, per_resident_housed))

results |>
  mutate(across(where(is.double), \(x) round(x, 2))) |>
  print(n = Inf, width = Inf)

# Story places
results |> filter(area %in% c("Study area", story_places)) |>
  select(area, upgraded, displ_avoided, per_resident_housed, housed_per_building, per_death_avoided)

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_retrofit_nnt.csv")
