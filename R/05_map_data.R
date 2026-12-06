# =============================================================================
# 05_map_data.R
# One small GeoJSON file of 2021 dissemination areas (DAs) for the website:
# the interactive map, the address search, and the scroll story all use it.
#
# Steps: read StatCan's 2021 DA cartographic boundaries (clipped to the
# shoreline, so coastlines look right), keep the study area, simplify the
# shapes so the file loads quickly on phones (about 1.5 MB once compressed), and attach the damage measures
# (R/03) and census indicators (R/02). DAs with no scenario results or no
# residents are kept so the map has no holes; their measures are blank.
#
# Input:  data-raw/lda_000b21a_e.zip (2021 DA cartographic boundary file)
#         data/da_analysis.csv, data/da_results.csv
# Output: data/da_map.geojson (WGS 84, coordinates rounded to 5 decimals,
#         about 1 m)
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(rmapshaper)

source("R/00_config.R")

# -----------------------------------------------------------------------------
# 1. DA shapes for the study area
# -----------------------------------------------------------------------------
# Read straight from the zip, keeping only BC (PRUID 59) to save memory
da_shp <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
                  query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'",
                  quiet = TRUE)

da_info <- read_csv(da_analysis_file,
                    col_types = cols(dauid2021 = col_character(), eruid = col_character()))

da_shp <- da_shp |>
  rename(dauid2021 = DAUID) |>
  filter(dauid2021 %in% da_info$dauid2021)

nrow(da_shp)  # expect 5,748 study-area DAs

# -----------------------------------------------------------------------------
# 2. Simplify
# -----------------------------------------------------------------------------
# rmapshaper (mapshaper's Visvalingam method) simplifies shared edges once, so
# neighbouring DAs still meet exactly, with no gaps or overlaps. keep = share of
# vertices kept; keep_shapes stops small DAs and islands from disappearing.
# sys = FALSE uses the bundled JavaScript version, so no extra install needed.
da_shp <- da_shp |>
  ms_simplify(keep = simplify_keep, keep_shapes = TRUE, sys = FALSE) |>
  st_make_valid() |>
  st_transform(4326)

# Keep polygons only (repairs can leave stray points or lines) and one type
da_shp <- da_shp |>
  st_collection_extract("POLYGON") |>
  st_cast("MULTIPOLYGON")

stopifnot(!any(st_is_empty(da_shp)))

# -----------------------------------------------------------------------------
# 3. Attributes for the map (short names keep the file small)
# -----------------------------------------------------------------------------
results <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
  select(dauid2021, heavy, displ, r1_heavy, r1_displ,
         top_heavy, top_displ, top_heavy_region, top_displ_region,
         bldg_total, bldg_complete, r1_bldg_complete,
         res_displ_90d, r1_res_displ_90d, deaths_day, deaths_night)

map_data <- da_info |>
  select(dauid2021, eruid, csdname, pop_total,
         pct_renter, pct_lowinc, pct_65plus, pct_0_14, pct_alone, pct_nolang) |>
  left_join(results, by = "dauid2021") |>
  transmute(
    id      = dauid2021,
    csd     = csdname,
    er      = if_else(eruid == "5910", "VI", "LM"),  # region
    story   = csdname %in% story_places,             # one of the scroll story places
    pop     = pop_total,
    # Damage measures, rounded for display
    heavy   = round(100 * heavy, 1),     # % of buildings with extensive or complete damage
    displ   = round(displ),              # displaced at 90 days per 1,000 night-time occupants
    heavy_r = round(100 * r1_heavy, 1),  # retrofit variant
    displ_r = round(r1_displ),
    top_h   = top_heavy,                 # in the most-affected fifth (study area)
    top_d   = top_displ,
    # Counts (rounded: NRCan's values are model estimates, not counts of people)
    bldg    = round(bldg_total),
    compl   = round(bldg_complete),
    compl_r = round(r1_bldg_complete),
    dspl_n  = round(res_displ_90d),
    dspl_nr = round(r1_res_displ_90d),
    # Census indicators (%)
    across(c(pct_renter, pct_lowinc, pct_65plus, pct_0_14, pct_alone, pct_nolang),
           \(x) round(x, 1))
  ) |>
  rename(renter = pct_renter, lowinc = pct_lowinc, age65 = pct_65plus,
         age014 = pct_0_14, alone = pct_alone, nolang = pct_nolang)

map_sf <- da_shp |>
  inner_join(map_data, by = c("dauid2021" = "id")) |>
  rename(id = dauid2021)

nrow(map_sf)  # expect 5,748

# Story places should all be found
stopifnot(all(story_places %in% map_sf$csd))
count(st_drop_geometry(map_sf), csd = if_else(story, csd, "(other)"))

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
if (file.exists(da_map_file)) invisible(file.remove(da_map_file))
st_write(map_sf, da_map_file, driver = "GeoJSON", quiet = TRUE,
         layer_options = c("COORDINATE_PRECISION=5", "RFC7946=YES"))

# Remove the spaces GDAL adds, to make the file smaller
writeLines(jsonlite::minify(paste(readLines(da_map_file), collapse = "")), da_map_file)

file.size(da_map_file) / 1e6  # MB
