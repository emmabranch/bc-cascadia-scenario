# =============================================================================
# 00_config.R
# Shared settings for the Cascadia M9.0 scenario project
# Source at the top of each script: source("R/00_config.R")
# =============================================================================

# -----------------------------------------------------------------------------
# Raw input files (kept in data-raw/, which is not committed; see README)
# -----------------------------------------------------------------------------

# NRCan National Earthquake Scenario Catalogue, release v1.2.2,
# Cascadia Interface Best Fault M9.0, settled-area (SAUID) indicators.
# Source: https://github.com/OpenDRR/earthquake-scenarios/releases/tag/v1.2.2
nrcan_zip  <- "data-raw/dsra_SIM9p0_CascadiaInterfaceBestFault_indicators_s.zip"
nrcan_gpkg <- "dsra_sim9p0_cascadiainterfacebestfault_indicators_s.gpkg"  # file inside the zip
nrcan_layer <- "dsra_sim9p0_cascadiainterfacebestfault_indicators_s"

# Statistics Canada, Correspondence Files (92-156-X), 2021 edition:
# one row per 2021 dissemination block (DB), with its 2021 DA and 2016 DA
corr_zip <- "data-raw/2021_92-156-X_DA_AD.zip"
corr_csv <- "2021_92-156-X_DA_AD/2021_92-156-X_DA_AD.csv"

# Statistics Canada, Geographic Attribute File (92-151-X), 2021 edition:
# 2021 population, dwellings, and land area for every DB
gaf_zip <- "data-raw/2021_92-151_X.zip"
gaf_csv <- "2021_92-151_X.csv"

# Statistics Canada, 2021 Census Profile, BC dissemination areas (98-401-X2021006)
census_zip <- "data-raw/census_profile_bc.zip"

# -----------------------------------------------------------------------------
# Study area: southwest BC, defined as two census economic regions (2021)
# They hold about 99% of the buildings with complete damage in the scenario.
# -----------------------------------------------------------------------------
study_eruid <- c("5910",  # Vancouver Island and Coast
                 "5920")  # Lower Mainland--Southwest

# -----------------------------------------------------------------------------
# Scenario fields used (baseline building stock, suffix _b0).
# The _r1 fields are NRCan's retrofit variant and are not used here.
# All are counts or dollar amounts, so they can be split and summed.
# -----------------------------------------------------------------------------
scenario_vars <- c(
  bldg_complete   = "sDt_Complete_b0",   # buildings with complete damage (NRCan "red-tagged")
  bldg_collapse   = "sDt_Collapse_b0",   # collapsed buildings (a subset of complete damage)
  res_disrupt_3d  = "sCt_Res3_b0",       # residents disrupted after 3 days
  res_displ_90d   = "sCt_Res90_b0",      # residents displaced after 90 days (NRCan "displaced")
  households_3d   = "sCt_Hshld_b0",      # displaced households after 3 days
  shelter         = "sCt_Shelter_b0",    # emergency shelter requirement (98 settled areas missing)
  deaths_day      = "sCt_CasDayL4_b0",   # deaths, daytime event (NRCan headline)
  deaths_night    = "sCt_CasNightL4_b0", # deaths, nighttime event
  injury_sev_day  = "sCt_CasDayL3_b0",   # critical injuries and entrapments, daytime
  loss_asset      = "sLt_Asset_b0"       # asset loss, dollars
)

# -----------------------------------------------------------------------------
# 2021 Census Profile characteristic IDs (from 98-401-X2021006_English_meta.txt)
# The first five match the VCH climate equity profile, for consistency.
# -----------------------------------------------------------------------------
census_ids <- c(
  pop_total        = 1,     # Population, 2021
  age_total        = 8,     # Total - Age groups of the population - 100% data
  age_0_14         = 9,     #   0 to 14 years
  age_65plus       = 24,    #   65 years and over
  hh_total_size    = 50,    # Total - Private households by household size - 100% data
  hh_one_person    = 51,    #   1 person
  lim_total        = 335,   # Total - LIM low-income status, population in private households
  lim_at_count     = 340,   #   In low income, LIM-AT (count, used for rate ratios)
  lim_at_pct       = 345,   # Prevalence of low income, LIM-AT (%) (matches VCH)
  lang_total       = 383,   # Total - Knowledge of official languages
  lang_neither     = 387,   #   Neither English nor French
  hh_total_tenure  = 1414,  # Total - Private households by tenure - 25% sample data
  hh_renter        = 1416,  #   Renter
  dw_total_period  = 1440,  # Total - Occupied private dwellings by period of construction - 25% sample
  dw_1960_before   = 1441,  #   1960 or before   (context only, not an equity indicator)
  dw_1961_1980     = 1442   #   1961 to 1980     (context only)
)

# -----------------------------------------------------------------------------
# Processed outputs (committed; small)
# -----------------------------------------------------------------------------
scenario_da2021_file <- "data/scenario_da2021.csv"
da_analysis_file     <- "data/da_analysis.csv"
