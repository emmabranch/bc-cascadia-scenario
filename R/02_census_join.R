# =============================================================================
# 02_census_join.R
# Join 2021 Census Profile indicators to the scenario results, one row per
# 2021 dissemination area (DA) in the study area.
#
# Input:  data-raw/census_profile_bc.zip (98-401-X2021006, BC, CSV, 3.6 GB unzipped)
#         data-raw/2021_92-151_X.zip     (Geographic Attribute File, for the DA list)
#         data/scenario_da2021.csv       (from R/01_scenario_to_da2021.R)
# Output: data/da_analysis.csv
#
# Indicators (the first five match the VCH climate equity profile):
#   renters, low income (LIM-AT), age 65+, one-person households, no knowledge
#   of English or French, and children 0 to 14. Homes built 1980 or earlier are
#   kept as context only, because NRCan's model already uses building age.
# Counts and denominators are kept (not only percentages) so that later
# scripts can calculate rate ratios.
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)

source("R/00_config.R")

# -----------------------------------------------------------------------------
# 1. Study-area DAs (2021), from the Geographic Attribute File
# -----------------------------------------------------------------------------
study_da <- read_csv(unz(gaf_zip, gaf_csv),
                     locale = locale(encoding = "latin1"),
                     col_types = cols(.default = col_character())) |>
  filter(ERUID_REIDU %in% study_eruid) |>
  distinct(dauid2021 = DAUID_ADIDU, eruid = ERUID_REIDU, ername = ERNAME_RENOM,
           csduid = CSDUID_SDRIDU, csdname = CSDNAME_SDRNOM)

nrow(study_da)  # expect 5,748

# -----------------------------------------------------------------------------
# 2. Census Profile rows for DAs and the characteristics we need
# -----------------------------------------------------------------------------
# The file is 3.6 GB unzipped. To avoid unzipping it, the zip is streamed
# through awk, which keeps only DA rows (column 4) with the wanted
# characteristic IDs (column 9). Both columns come before any free-text field,
# so splitting on commas is safe for the filter; readr then parses the kept
# rows properly. Needs unzip and awk (standard on macOS and Linux).
ids_pattern <- paste0("^(", paste(census_ids, collapse = "|"), ")$")
filter_cmd <- sprintf(
  "unzip -p '%s' '*English_CSV_data*' | awk -F, 'NR == 1 || ($4 == \"\\\"Dissemination area\\\"\" && $9 ~ /%s/)'",
  census_zip, ids_pattern
)

profile <- read_csv(pipe(filter_cmd),
                    col_select = c(ALT_GEO_CODE, GEO_LEVEL, DATA_QUALITY_FLAG,
                                   CHARACTERISTIC_ID, CHARACTERISTIC_NAME,
                                   C1_COUNT_TOTAL),
                    col_types = cols(.default = col_character()),
                    locale = locale(encoding = "latin1"),
                    name_repair = "unique_quiet")  # the file repeats a SYMBOL column

# Check the IDs point to the expected names (compare with R/00_config.R)
profile |> distinct(CHARACTERISTIC_ID, CHARACTERISTIC_NAME) |>
  mutate(CHARACTERISTIC_NAME = trimws(CHARACTERISTIC_NAME)) |>
  arrange(as.integer(CHARACTERISTIC_ID)) |> print(n = Inf)

# One row per DA, one column per variable.
# Suppressed or unavailable values (blank, "x", "..", "F") become NA.
census <- profile |>
  mutate(var   = names(census_ids)[match(as.integer(CHARACTERISTIC_ID), census_ids)],
         value = suppressWarnings(as.numeric(C1_COUNT_TOTAL))) |>
  select(dauid2021 = ALT_GEO_CODE, var, value) |>
  pivot_wider(names_from = var, values_from = value)

# Data quality flag: one value per DA (the same on every row of a DA)
dq <- profile |> distinct(dauid2021 = ALT_GEO_CODE, data_quality_flag = DATA_QUALITY_FLAG)
stopifnot(!anyDuplicated(dq$dauid2021))

# -----------------------------------------------------------------------------
# 3. Indicators
# -----------------------------------------------------------------------------
safe_pct <- function(num, den) {
  if_else(!is.na(num) & !is.na(den) & den > 0, pmin(100 * num / den, 100), NA_real_)
}

census <- census |>
  mutate(
    dw_1980_before = dw_1960_before + dw_1961_1980,
    pct_renter     = safe_pct(hh_renter, hh_total_tenure),
    pct_lowinc     = lim_at_pct,                       # as published (matches VCH)
    pct_65plus     = safe_pct(age_65plus, age_total),
    pct_0_14       = safe_pct(age_0_14, age_total),
    pct_alone      = safe_pct(hh_one_person, hh_total_size),
    pct_nolang     = safe_pct(lang_neither, lang_total),
    pct_built_1980 = safe_pct(dw_1980_before, dw_total_period)  # context only
  )

# -----------------------------------------------------------------------------
# 4. Join to the study-area DA list and the scenario results
# -----------------------------------------------------------------------------
scenario <- read_csv(scenario_da2021_file, col_types = cols(dauid2021 = col_character()))

da <- study_da |>
  left_join(census, by = "dauid2021") |>
  left_join(dq, by = "dauid2021") |>
  left_join(scenario, by = "dauid2021") |>
  mutate(has_scenario = !is.na(bldg_complete))

# -----------------------------------------------------------------------------
# 5. Checks to report (missing census values and scenario coverage)
# -----------------------------------------------------------------------------
# DAs with no census row at all (expect 5)
sum(is.na(da$pop_total))

# Missing (suppressed) values for each indicator, and the population they hold
pct_cols <- c("pct_renter", "pct_lowinc", "pct_65plus", "pct_0_14",
              "pct_alone", "pct_nolang", "pct_built_1980")
da |>
  summarise(across(all_of(pct_cols),
                   list(n_missing   = \(x) sum(is.na(x)),
                        pop_missing = \(x) sum(pop_total[is.na(x)], na.rm = TRUE)))) |>
  pivot_longer(everything(), names_to = c("indicator", ".value"),
               names_pattern = "(pct_.*)_(n_missing|pop_missing)")

# Scenario coverage: DAs and residents without scenario results (expect 147 DAs, 1,316 residents,
# out of 3,914,360)
da |> summarise(n_no_scenario = sum(!has_scenario),
                pop_no_scenario = sum(pop_total[!has_scenario], na.rm = TRUE),
                pop_total = sum(pop_total, na.rm = TRUE))

# -----------------------------------------------------------------------------
# 6. Save
# -----------------------------------------------------------------------------
write_csv(da, da_analysis_file)
