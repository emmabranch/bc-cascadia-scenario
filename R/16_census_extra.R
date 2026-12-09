# =============================================================================
# 16_census_extra.R
# Extra 2021 Census Profile counts for two added analyses (R/17):
#   Indigenous identity, and structural type of dwelling.
# Also records each DA's census subdivision (CSD) type, so that DAs on First
# Nations reserves (CSD type "IRI", Indian reserve) can be identified.
#
# Kept separate from R/02 so that the main results do not change.
#
# Input:  data-raw/census_profile_bc.zip (98-401-X2021006, BC)
#         data-raw/2021_92-151_X.zip     (Geographic Attribute File)
# Output: data/da_census_extra.csv
#
# Licence: Statistics Canada Open Licence.
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)

source("R/00_config.R")

# Characteristic IDs (98-401-X2021006_English_meta.txt; names checked below)
extra_ids <- c(
  dw_type_total   = 41,    # Total - Occupied private dwellings by structural type of dwelling - 100% data
  dw_single       = 42,    #   Single-detached house
  dw_semi         = 43,    #   Semi-detached house
  dw_row          = 44,    #   Row house
  dw_duplex       = 45,    #   Apartment or flat in a duplex
  dw_apt_low      = 46,    #   Apartment in a building that has fewer than five storeys
  dw_apt_high     = 47,    #   Apartment in a building that has five or more storeys
  dw_other_att    = 48,    #   Other single-attached house
  dw_movable      = 49,    #   Movable dwelling
  indig_total     = 1402,  # Total - Indigenous identity, population in private households - 25% sample data
  indig_yes       = 1403,  #   Indigenous identity
  indig_no        = 1410   #   Non-Indigenous identity
)

# -----------------------------------------------------------------------------
# 1. Census Profile rows (streamed through awk, as in R/02)
# -----------------------------------------------------------------------------
ids_pattern <- paste0("^(", paste(extra_ids, collapse = "|"), ")$")
filter_cmd <- sprintf(
  "unzip -p '%s' '*English_CSV_data*' | awk -F, 'NR == 1 || ($4 == \"\\\"Dissemination area\\\"\" && $9 ~ /%s/)'",
  census_zip, ids_pattern
)
profile <- read_csv(pipe(filter_cmd),
                    col_select = c(ALT_GEO_CODE, CHARACTERISTIC_ID, CHARACTERISTIC_NAME, C1_COUNT_TOTAL),
                    col_types = cols(.default = col_character()),
                    locale = locale(encoding = "latin1"),
                    name_repair = "unique_quiet")

# Check the IDs point to the expected names
profile |> distinct(CHARACTERISTIC_ID, CHARACTERISTIC_NAME) |>
  mutate(CHARACTERISTIC_NAME = trimws(CHARACTERISTIC_NAME)) |>
  arrange(as.integer(CHARACTERISTIC_ID)) |> print(n = Inf)

census <- profile |>
  mutate(var   = names(extra_ids)[match(as.integer(CHARACTERISTIC_ID), extra_ids)],
         value = suppressWarnings(as.numeric(C1_COUNT_TOTAL))) |>   # suppressed -> NA
  select(dauid2021 = ALT_GEO_CODE, var, value) |>
  pivot_wider(names_from = var, values_from = value)

# -----------------------------------------------------------------------------
# 2. CSD type for every study-area DA (including DAs with no census data, such
#    as incompletely enumerated reserves)
# -----------------------------------------------------------------------------
gaf <- read_csv(unz(gaf_zip, gaf_csv), locale = locale(encoding = "latin1"),
                col_types = cols(.default = col_character())) |>
  filter(ERUID_REIDU %in% study_eruid) |>
  distinct(dauid2021 = DAUID_ADIDU, csduid = CSDUID_SDRIDU, csdname = CSDNAME_SDRNOM,
           csdtype = CSDTYPE_SDRGENRE)
stopifnot(!anyDuplicated(gaf$dauid2021))

out <- left_join(gaf, census, by = "dauid2021") |>
  mutate(reserve = csdtype == "IRI")

count(out, reserve)
write_csv(out, "data/da_census_extra.csv")
