# =============================================================================
# 15_schools.R
# K-12 schools and students in the most affected neighbourhoods
#
# Most deaths in NRCan's daytime scenario are in non-residential buildings,
# where people are during the working day. This script counts K-12 schools,
# and the students enrolled in them, located in the most affected fifth of
# neighbourhoods (2021 DAs) for heavy building damage.
#
# What this does NOT measure: NRCan models typical buildings for each area,
# not individual buildings, so a school in a heavily damaged neighbourhood is
# not necessarily a vulnerable building. Many BC schools have been upgraded
# under the province's Seismic Mitigation Program. The result describes the
# neighbourhoods schools sit in, not the schools themselves.
#
# Data (both Ministry of Education and Child Care, BC Data Catalogue,
# Open Government Licence - British Columbia)
#   School locations: "BC Schools - K-12 with Francophone Indicators",
#     WHSE_IMAGERY_AND_BASE_MAPS.GSR_SCHOOLS_K_TO_12_SVW (downloaded below)
#   Enrolment: "BC Schools - Student Headcount by Grade", 2025/2026,
#     all grades, school level. Counts under 10 are masked ("Msk") and are
#     left out of student totals.
#
# Only standard schools are used (online, continuing education, and
# alternate programs are left out, because their address may not be where
# students are). The location layer's SCHOOL_NUMBER field is not usable, so
# schools are matched to enrolment by district number and school name.
#
# Input:  data/da_results.csv, DA boundary zip (R/00_config.R),
#         data-raw/schools/ (downloaded below if absent)
# Output: data/results_schools.csv          schools and students, study area
#         data/schools_by_csd.csv           by municipality
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(readxl)

source("R/00_config.R")
sf_use_s2(FALSE)

# -----------------------------------------------------------------------------
# 1. School locations and enrolment
# -----------------------------------------------------------------------------
dir.create("data-raw/schools", showWarnings = FALSE)
loc_file <- "data-raw/schools/bc_schools_k12.geojson"
if (!file.exists(loc_file)) {
  download.file(paste0("https://openmaps.gov.bc.ca/geo/pub/wfs?service=WFS&version=2.0.0",
                       "&request=GetFeature&outputFormat=json&srsName=EPSG:3005",
                       "&typeName=WHSE_IMAGERY_AND_BASE_MAPS.GSR_SCHOOLS_K_TO_12_SVW"),
                loc_file, mode = "wb")
}
enr_file <- "data-raw/schools/student_headcount_by_grade_2017_18_to_2025_26.xlsx"
if (!file.exists(enr_file)) {
  download.file(paste0("https://catalogue.data.gov.bc.ca/dataset/7114187e-305c-4a79-acbb-3294ba0f53c8/",
                       "resource/c1a55945-8554-4058-9019-514b16178f89/download/",
                       "student_headcount_by_grade_2017_18_to_2025_26.xlsx"),
                enr_file, mode = "wb")
}

# Names are matched in lower case with punctuation and spacing removed
key <- function(district, name) {
  paste(as.integer(district), gsub("[^a-z0-9]", "", tolower(name)))
}

schools <- st_read(loc_file, quiet = TRUE) |>
  st_set_crs(3005) |>
  filter(FACILITY_TYPE == "Standard School") |>
  transmute(name = OCCUPANT_NAME, category = SCHOOL_CATEGORY, level = SCHOOL_EDUCATION_LEVEL,
            k = key(DISTRICT_NUMBER, OCCUPANT_NAME))

enrol <- read_excel(enr_file, col_types = "text") |>
  filter(DATA_LEVEL == "School Level", SCHOOL_YEAR == "2025/2026", GRADE == "All Grades") |>
  # Independent schools have no DISTRICT_NUMBER here; the first three digits
  # of the eight-digit school number are the geographic district for all schools
  transmute(k = key(substr(SCHOOL_NUMBER, 1, 3), SCHOOL_NAME),
            students = suppressWarnings(as.numeric(TOTAL_STUDENTS))) |>   # "Msk" -> NA
  distinct(k, .keep_all = TRUE)

schools <- left_join(schools, enrol, by = "k")
c(schools = nrow(schools), matched = sum(schools$k %in% enrol$k),
  with_count = sum(!is.na(schools$students)))

# -----------------------------------------------------------------------------
# 2. Neighbourhood (2021 DA) of each school
# -----------------------------------------------------------------------------
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()))
da_geo <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
                  query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID) |>
  inner_join(select(da_res, dauid2021, csdname, region, top_heavy, top_displ), by = "dauid2021") |>
  st_transform(3005)

sch <- st_join(schools, da_geo, join = st_within, left = FALSE) |> st_drop_geometry()
nrow(sch)  # schools in the study area

# -----------------------------------------------------------------------------
# 3. Summaries
# -----------------------------------------------------------------------------
summ <- function(d) {
  # summarise() works in order, so the per-school columns are used before
  # 'students' is overwritten by its total
  summarise(d,
    schools = n(),
    schools_top_heavy = sum(top_heavy, na.rm = TRUE),
    pct_schools_top_heavy = 100 * schools_top_heavy / schools,
    schools_no_count = sum(is.na(students)),
    students_top_heavy = sum(students[top_heavy %in% TRUE], na.rm = TRUE),
    students = sum(students, na.rm = TRUE),
    pct_students_top_heavy = 100 * students_top_heavy / students)
}

results <- bind_rows(
  sch |> summ() |> mutate(area = "Study area", category = "All schools", .before = 1),
  sch |> group_by(category) |> summ() |> mutate(area = "Study area", .before = 1),
  sch |> group_by(area = region) |> summ() |> mutate(category = "All schools", .after = 1)
)
print(as.data.frame(results))

by_csd <- sch |>
  group_by(csdname) |>
  summ() |>
  filter(schools_top_heavy > 0) |>
  arrange(desc(students_top_heavy))
print(as.data.frame(by_csd))

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_schools.csv")
write_csv(by_csd, "data/schools_by_csd.csv")
