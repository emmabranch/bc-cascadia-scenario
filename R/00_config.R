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

# NRCan per-building (asset) files from the same release, baseline (b0).
# Used only for night-time occupants, the displacement-rate denominator.
nrcan_consequences_csv <- "data-raw/s_consequences_SIM9p0_CascadiaInterfaceBestFault_b0_317_b.csv"
nrcan_dmgbyasset_csv   <- "data-raw/s_dmgbyasset_SIM9p0_CascadiaInterfaceBestFault_b0_317_b.csv"
# Retrofit (r1) damage by building, used only to find upgraded buildings (R/07)
nrcan_dmgbyasset_r1_csv <- "data-raw/s_dmgbyasset_SIM9p0_CascadiaInterfaceBestFault_r1_318_b.csv"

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

# Statistics Canada, 2021 dissemination area cartographic boundary file
# (clipped to the shoreline), English, shapefile
# Source: https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/files-fichiers/lda_000b21a_e.zip
da_boundary_zip <- "data-raw/lda_000b21a_e.zip"

# -----------------------------------------------------------------------------
# Study area: southwest BC, defined as two census economic regions (2021)
# They hold about 99% of the buildings with complete damage in the scenario.
# -----------------------------------------------------------------------------
study_eruid <- c("5910",  # Vancouver Island and Coast
                 "5920")  # Lower Mainland--Southwest

# -----------------------------------------------------------------------------
# Scenario fields used. Suffix _b0 = baseline building stock (main results);
# _r1 = NRCan's retrofit variant (used for the retrofit comparison and a
# sensitivity analysis). All are counts or dollar amounts, so they can be split
# and summed. The five damage states (none to complete) add up to the number of
# modelled buildings; collapse is a subset of complete damage.
# -----------------------------------------------------------------------------
scenario_vars <- c(
  bldg_none       = "sDt_None_b0",       # buildings with no damage
  bldg_slight     = "sDt_Slight_b0",     # slight damage
  bldg_moderate   = "sDt_Moderate_b0",   # moderate damage
  bldg_extensive  = "sDt_Extensive_b0",  # extensive damage
  bldg_complete   = "sDt_Complete_b0",   # buildings with complete damage (NRCan "red-tagged")
  bldg_collapse   = "sDt_Collapse_b0",   # collapsed buildings (a subset of complete damage)
  res_disrupt_3d  = "sCt_Res3_b0",       # residents disrupted after 3 days
  res_displ_90d   = "sCt_Res90_b0",      # residents displaced after 90 days (NRCan "displaced")
  households_3d   = "sCt_Hshld_b0",      # displaced households after 3 days
  shelter         = "sCt_Shelter_b0",    # emergency shelter requirement (98 settled areas missing)
  deaths_day      = "sCt_CasDayL4_b0",   # deaths, daytime event (NRCan headline)
  deaths_night    = "sCt_CasNightL4_b0", # deaths, nighttime event
  injury_sev_day  = "sCt_CasDayL3_b0",   # critical injuries and entrapments, daytime
  injury_sev_night = "sCt_CasNightL3_b0", # critical injuries and entrapments, nighttime
  loss_asset      = "sLt_Asset_b0",      # asset loss, dollars
  occ_night       = "occ_night",         # NRCan night-time occupants (summed from the asset files in R/01)
  occ_day         = "occ_day",           # NRCan daytime occupants (same source)
  # Retrofit variant (_r1)
  r1_bldg_none      = "sDt_None_r1",
  r1_bldg_slight    = "sDt_Slight_r1",
  r1_bldg_moderate  = "sDt_Moderate_r1",
  r1_bldg_extensive = "sDt_Extensive_r1",
  r1_bldg_complete  = "sDt_Complete_r1",
  r1_res_displ_90d  = "sCt_Res90_r1",
  r1_deaths_day     = "sCt_CasDayL4_r1",
  r1_deaths_night   = "sCt_CasNightL4_r1"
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
da_map_file          <- "data/da_map.geojson"  # for the website (R/05)

# -----------------------------------------------------------------------------
# Map and story settings
# -----------------------------------------------------------------------------
simplify_keep <- 0.1   # share of boundary vertices kept for the web map (R/05)
story_places <- c("Victoria", "Port Alberni", "Vancouver", "Richmond")  # scroll story (Em, 2026-12-06)
