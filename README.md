# The Big One, Block by Block: Cascadia M9.0 earthquake scenario for southwest BC

An equity analysis of Natural Resources Canada's magnitude 9.0 Cascadia subduction earthquake scenario for southwest British Columbia: who lives in the neighbourhoods where the modelled building damage is greatest, with a plain-language explanation of what the scenario does and does not show. The scenario is a hypothetical, credible event, not a prediction.

**Live site:** https://emmabranch.github.io/bc-cascadia-scenario/ (not published yet) · **More projects:** [github.com/emmabranch](https://github.com/emmabranch)

<!-- Banner image to add once the project colours and motif are chosen. -->

> This is a personal project. It is not affiliated with or endorsed by Natural Resources Canada or Statistics Canada. For earthquake preparedness information, see [PreparedBC](https://www2.gov.bc.ca/gov/content/safety/emergency-management/preparedbc).

## What it does

Draft. The project:

- moves NRCan's scenario results from 2016 census dissemination areas (DAs) onto 2021 DAs,
- joins them to the 2021 Census Profile (renters, low income, age, people living alone, and knowledge of official languages),
- compares how each population group is distributed across DAs with the most modelled damage, as rate ratios with 95% confidence intervals, and
- explains the scenario for a few real neighbourhoods in plain language.

## Data and licences

- **Earthquake scenario:** Natural Resources Canada, National Earthquake Scenario Catalogue, scenario "Cascadia Interface Best Fault, Magnitude 9.0" (SIM9p0_CascadiaInterfaceBestFault), release v1.2.2, settled-area indicators. [GitHub](https://github.com/OpenDRR/earthquake-scenarios) · [Open Government Portal](https://open.canada.ca/data/en/dataset/26c57e53-2646-491b-b385-5813b23d8a96). Contains information licensed under the [Open Government Licence – Canada](https://open.canada.ca/en/open-government-licence-canada).
- **River floodplains:** Province of British Columbia, Mapped Floodplains in BC (Historical), [BC Data Catalogue](https://catalogue.data.gov.bc.ca/dataset/mapped-floodplains-in-bc-historical). Contains information licensed under the [Open Government Licence – British Columbia](https://www2.gov.bc.ca/gov/content/data/policy-standards/open-data/open-government-licence-bc). Downloaded by R/09_floodplain.R.
- **Liquefaction:** Metro Vancouver Seismic Microzonation Mapping Project ([MVSMMP](https://metrovanmicromap.ca/)), Western University, Map 13, Seismic-Induced Liquefaction Hazard Potential, 2% probability of exceedance in 50 years ([doi:10.5683/SP3/X23A5D](https://doi.org/10.5683/SP3/X23A5D)); Map 12, the same at 10% in 50 years ([doi:10.5683/SP3/2OSVI0](https://doi.org/10.5683/SP3/2OSVI0)); and Map 03, Liquefaction Susceptibility ([doi:10.5683/SP3/68QQXS](https://doi.org/10.5683/SP3/68QQXS)), on Borealis. Used with the permission of the map authors for this non-commercial project. The layers are not included in this repository; download the `.lpkx` layer packages from Borealis into `data-raw/mvsmmp/` and unpack each with `bsdtar -xf mapNN.lpkx -C mapNN`. Results derived from them (in `data/`) are released under CC BY 4.0.
- **Schools:** Ministry of Education and Child Care, [BC Schools K–12 with Francophone Indicators](https://catalogue.data.gov.bc.ca/dataset/bc-schools-k-12-with-francophone-indicators) and [Student Headcount by Grade](https://catalogue.data.gov.bc.ca/dataset/bc-schools-student-headcount-by-grade). Contains information licensed under the [Open Government Licence – British Columbia](https://www2.gov.bc.ca/gov/content/data/policy-standards/open-data/open-government-licence-bc). `R/15_schools.R` downloads both into `data-raw/schools/`.
- **Deprivation:** Statistics Canada, Canadian Index of Multiple Deprivation, 2021 ([Open Government Portal](https://open.canada.ca/data/en/dataset/ec6dc8e7-2fa0-4e49-8969-38541ca0a34d)). Contains information licensed under the [Open Government Licence – Canada](https://open.canada.ca/en/open-government-licence-canada). Save `multiple_deprivation_2021.gdb.zip` in `data-raw/cimd/`.
- **Census:** Statistics Canada, 2021 Census Profile for dissemination areas (98-401-X2021006); Correspondence Files (92-156-X), 2021 edition; Geographic Attribute File (92-151-X), 2021 edition; 2021 dissemination area cartographic boundary file. Used under the [Statistics Canada Open Licence](https://www.statcan.gc.ca/en/reference/licence).
- **Code:** MIT licence (see [LICENSE](LICENSE)).

Please cite the scenario catalogue as requested by NRCan:

> Hobbs, T.E., Journeay, J.M., Rotheram, D., 2021. An Earthquake Scenario Catalogue for Canada: A Guide to Using Scenario Hazard and Risk Results; Geological Survey of Canada, Open File 8806, 22 p. https://doi.org/10.4095/328364

## Repository structure

```
R/00_config.R               file paths, study area, scenario fields, census IDs
R/01_scenario_to_da2021.R   scenario results from 2016 DAs to 2021 DAs
R/02_census_join.R          2021 Census Profile indicators joined to the scenario
R/03_rate_ratios.R          rate ratios with bootstrap confidence intervals
R/04_sensitivity.R          sensitivity analyses for the rate ratios
R/rr_functions.R            shared functions for R/03 and R/04
R/05_map_data.R             simplified DA boundaries with results, for the web map
R/06_extra_analyses.R       day vs night deaths, concentration indices, older housing
R/07_retrofit_nnt.R         retrofit "number needed to treat"
R/08_story_maps.R           static maps and chart for the scroll story
R/09_floodplain.R           shaking and river floodplains (downloads the BC layer)
R/10_banner.R               hero banner stripes
R/11_liquefaction.R         shaking and liquefaction (MVSMMP maps)
R/12_liquefaction_map.R     static liquefaction maps (Findings and story)
R/13_adjusted_rr.R          adjusted rate ratios (neighbourhood-level regression)
R/14_cimd.R                 damage by Canadian Index of Multiple Deprivation
R/15_schools.R              K-12 schools and students in the most affected neighbourhoods
R/16_census_extra.R         extra census counts: Indigenous identity, dwelling type, reserves
R/17_indigenous_housing.R   rate ratios for Indigenous identity, reserves, and dwelling type
R/18_hotspots.R             hot spots (Local Moran's I) and their map
R/19_costs_arrivals.R       rate ratios for housing costs and recent arrivals, and the income gradient
data/                       processed outputs (committed)
data-raw/                   downloaded inputs (not committed)
```

## How to reproduce

1. Download these files into `data-raw/` (leave the zip files zipped):
   - `dsra_SIM9p0_CascadiaInterfaceBestFault_indicators_s.zip` from the [v1.2.2 release](https://github.com/OpenDRR/earthquake-scenarios/releases/tag/v1.2.2)
   - `s_consequences_SIM9p0_CascadiaInterfaceBestFault_b0_317_b.csv`, `s_dmgbyasset_SIM9p0_CascadiaInterfaceBestFault_b0_317_b.csv`, and `s_dmgbyasset_SIM9p0_CascadiaInterfaceBestFault_r1_318_b.csv` (per-building results, used for occupants and for finding retrofitted buildings) from the same release
   - `2021_92-156-X_DA_AD.zip` (Dissemination Areas, 2021) from [92-156-X](https://www150.statcan.gc.ca/n1/en/catalogue/92-156-X)
   - `2021_92-151_X.zip` (CSV, 2021) from [92-151-X](https://www150.statcan.gc.ca/n1/en/catalogue/92-151-X)
   - the 2021 Census Profile for BC dissemination areas (98-401-X2021006, CSV), saved as `census_profile_bc.zip`
   - `lda_000b21a_e.zip`, the 2021 dissemination area cartographic boundary file (English, shapefile), from [StatCan's boundary files page](https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/index2021-eng.cfm)
2. Open `bc-cascadia-scenario.Rproj` in RStudio and run `renv::restore()`.
3. Run the scripts in `R/` in order.

## Limitations

Draft. From NRCan: the scenario covers shaking damage to buildings and their occupants only. It does not include liquefaction, landslides, tsunami, aftershocks, critical infrastructure, or land subsidence. It is based on national-scale models of hazard, building exposure, and vulnerability, represents typical conditions in an area, and should not be used for individual buildings or properties. Results in this project are area-level (ecological) and describe neighbourhoods, not individuals.

## About me

I'm Emma Branch, an epidemiologist and data analyst in British Columbia, and a PhD candidate in Population and Public Health at the University of British Columbia. I've spent about 10 years working with health research data, including registry analytics, REDCap database design, data governance, and performance measurement. I mostly work in R, SAS, and SQL, and build reports and tools with Quarto, Shiny, leaflet, and Power BI. Lately I've been applying the same habits to environmental and ocean data, mostly because I like maps and fish.

[More projects](https://github.com/emmabranch) · [LinkedIn](https://www.linkedin.com/in/embranch/) · emma.branch@gmail.com
