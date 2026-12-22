# run in console - shiny::runApp("demo-apps/alice_side_by_side.R")

# RUN python_setup.R before running the code now to connect your python environment to R so that we can load my python source code - ayla
# 1. Packages ----

library(shiny)
library(tidyverse)
library(tidycensus)
library(leaflet)
library(sf)
library(tigris)
library(arcgislayers)
library(readxl)
library(bslib)
library(fs)
library(reticulate)
library(DT)


# Connect to project-specific Python environment
use_virtualenv(
  ".venv",
  required = TRUE
)

# Load clustering functions
source_python(
  here::here("data-files", "clustering_function.py")
)

# setting list of clustering vars to check for in updated clustering file upload
updated_clustering_vars <- c('American Indian/Alaskan Native Enrolled',
                             'Asian Enrolled',
                             'Black/African-American Enrolled',
                             'Children in Foster Care Enrolled',
                             'Economically Disadvantaged Enrolled',
                             'English Learners Enrolled',
                             'Hispanic/Latino of Any Race Enrolled',
                             'Homeless Enrolled',
                             'Military Connected Enrolled',
                             'Native Hawaiian/Other Pacific Islander Enrolled',
                             'Students with Disabilities Enrolled',
                             'Two or More Races Enrolled',
                             'White Enrolled',
                             'Overage Enrolled',
                             'Four-Year Graduation Rate',
                             'Five-Year Graduation Rate',
                             '6-Month Postsecondary Enrollment',
                             'Percent 3rd Graders Meeting or Exceeding ELA Requirements',
                             'Percent 8th Graders Meeting or Exceeding Algebra Requirements',
                             'Chronically Absent (K-12)',
                             'Chronically Truant (Compulsory Age)',
                             'CLASS - Pre-K Classroom Organization',
                             'CLASS - Pre-K Emotional Support',
                             'CLASS - Pre-K Instructional Support')


demographic_var_clustering = c("American.Indian.Alaskan.Native.Enrolled",
                               "Asian.Enrolled",
                               "Black.African.American.Enrolled",
                               "Children.in.Foster.Care.Enrolled",
                               "Economically.Disadvantaged.Enrolled",
                               "English.Learners.Enrolled",
                               "Hispanic.Latino.of.Any.Race.Enrolled",
                               "Homeless.Enrolled",
                               "Military.Connected.Enrolled",
                               "Native.Hawaiian.Other.Pacific.Islander.Enrolled",
                               "Overage.Enrolled",
                               "Students.with.Disabilities.Enrolled",
                               "Two.or.More.Races.Enrolled",
                               "White.Enrolled")

school_var_clustering = c(
  "Four Year Graduation Rate" = "Four.Year.Graduation.Rate",
  "Five Year Graduation Rate" = "Five.Year.Graduation.Rate",
  "6 Month Postsecondary Enrollment" = "X6.Month.Postsecondary.Enrollment..2023.24.Graduates.",
  "Percent 3rd Graders Meeting/Exceeding ELA Requirements" = "Percent.3rd.Graders.Meeting.or.Exceeding.ELA.Requirements",
  "Percent 8th Graders Meeting/Exceeding Algebra Requirements" =  "Percent.8th.Graders.Meeting.or.Exceeding.Algebra.Requirements",
  "Chronically Absent" = "Chronically.Absent..K.12.",
  "Chronically Truant" =  "Chronically.Truant..Compulsory.Age.",
  "CLASS PreK Classroom Organization" = "CLASS...Pre.K.Classroom.Organization",
  "CLASS PreK Emotional Support"= "CLASS...Pre.K.Emotional.Support",
  "CLASS PreK Instructional Support" ="CLASS...Pre.K.Instructional.Support"
)

var_label <- function(v) names(school_var_clustering)[match(v, school_var_clustering)]

variable_labels_clustering <- c(
  "American.Indian.Alaskan.Native.Enrolled" = "American Indian / Alaska Native Enrollment",
  "Asian.Enrolled" = "Asian Enrollment",
  "Black.African.American.Enrolled" = "Black / African American Enrollment",
  "Children.in.Foster.Care.Enrolled" = "Students in Foster Care",
  "Economically.Disadvantaged.Enrolled" = "Economically Disadvantaged Students",
  "English.Learners.Enrolled" = "English Learners",
  "Hispanic.Latino.of.Any.Race.Enrolled" = "Hispanic / Latino Enrollment",
  "Homeless.Enrolled" = "Students Experiencing Homelessness",
  "Military.Connected.Enrolled" = "Military-Connected Students",
  "Native.Hawaiian.Other.Pacific.Islander.Enrolled" = "Native Hawaiian / Pacific Islander Enrollment",
  "Overage.Enrolled" = "Overage Students",
  "Students.with.Disabilities.Enrolled" = "Students with Disabilities",
  "Two.or.More.Races.Enrolled" = "Multiracial Enrollment",
  "White.Enrolled" = "White Enrollment",
  "Four.Year.Graduation.Rate" = "4-Year Graduation Rate",
  "Five.Year.Graduation.Rate" = "5-Year Graduation Rate",
  "X6.Month.Postsecondary.Enrollment..2023.24.Graduates." = "6-Month Postsecondary Enrollment",
  "Percent.3rd.Graders.Meeting.or.Exceeding.ELA.Requirements" = "3rd Grade ELA Proficiency",
  "Percent.8th.Graders.Meeting.or.Exceeding.Algebra.Requirements" = "8th Grade Algebra Proficiency",
  "Chronically.Absent..K.12." = "Chronic Absenteeism",
  "Chronically.Truant..Compulsory.Age." = "Chronic Truancy",
  "CLASS...Pre.K.Classroom.Organization" = "Pre-K Classroom Organization",
  "CLASS...Pre.K.Emotional.Support" = "Pre-K Emotional Support",
  "CLASS...Pre.K.Instructional.Support" = "Pre-K Instructional Support"
)

cluster_var <- c("All Clusters", "Cluster 1", "Cluster 2", "Cluster 3", "Cluster 4")

cluster_colors <- c(
  "0" = "#FOFFFF",
  "1" = "#B0E2FF",
  "2" = "#AB82FF",
  "3" = "#5D478B"
  
)

# creating summary stats cluster function
summary_stats_cluster <- function(data, variables) {
  
  vals <- data |>
    st_drop_geometry() |>
    select(all_of(variables))
  
  data.frame(
    Variable = unname(variable_labels_clustering[variables]),
    n = sapply(vals, function(x) sum(!is.na(x))),
    median = sapply(vals, function(x) median(x, na.rm = TRUE)),
    mean = sapply(vals, function(x) mean(x, na.rm = TRUE)),
    sd = sapply(vals, function(x) sd(x, na.rm = TRUE))
  ) |>
    mutate(
      across(c(median, mean, sd), ~round(.x, 2))
    )
}

# this is for fixing the legend so the NA value part goes below the legend
css_fix <- "div.info.legend.leaflet-control br {clear: both;}"
html_fix <- as.character(htmltools::tags$style(type = "text/css", css_fix))

variable_labels_clustering <- c(
  "American.Indian.Alaskan.Native.Enrolled" = "American Indian / Alaska Native Enrollment",
  "Asian.Enrolled" = "Asian Enrollment",
  "Black.African.American.Enrolled" = "Black / African American Enrollment",
  "Children.in.Foster.Care.Enrolled" = "Students in Foster Care",
  "Economically.Disadvantaged.Enrolled" = "Economically Disadvantaged Students",
  "English.Learners.Enrolled" = "English Learners",
  "Hispanic.Latino.of.Any.Race.Enrolled" = "Hispanic / Latino Enrollment",
  "Homeless.Enrolled" = "Students Experiencing Homelessness",
  "Military.Connected.Enrolled" = "Military-Connected Students",
  "Native.Hawaiian.Other.Pacific.Islander.Enrolled" = "Native Hawaiian / Pacific Islander Enrollment",
  "Overage.Enrolled" = "Overage Students",
  "Students.with.Disabilities.Enrolled" = "Students with Disabilities",
  "Two.or.More.Races.Enrolled" = "Multiracial Enrollment",
  "White.Enrolled" = "White Enrollment",
  "Four.Year.Graduation.Rate" = "4-Year Graduation Rate",
  "Five.Year.Graduation.Rate" = "5-Year Graduation Rate",
  "X6.Month.Postsecondary.Enrollment..2023.24.Graduates." = "6-Month Postsecondary Enrollment",
  "Percent.3rd.Graders.Meeting.or.Exceeding.ELA.Requirements" = "3rd Grade ELA Proficiency",
  "Percent.8th.Graders.Meeting.or.Exceeding.Algebra.Requirements" = "8th Grade Algebra Proficiency",
  "Chronically.Absent..K.12." = "Chronic Absenteeism",
  "Chronically.Truant..Compulsory.Age." = "Chronic Truancy",
  "CLASS...Pre.K.Classroom.Organization" = "Pre-K Classroom Organization",
  "CLASS...Pre.K.Emotional.Support" = "Pre-K Emotional Support",
  "CLASS...Pre.K.Instructional.Support" = "Pre-K Instructional Support"
)

# 2.4 Theming ----
# theming! see the theming doc i created for more themeing options we could do
# https://docs.google.com/document/d/1OP1wcjPOscsBWhuMeGXRL6NeRck9Z2xCrjg9wSYaoVE/edit?usp=sharing
# for now, theme- default bootstrap w DME colors and edscape fonts 
# ibm plex sans for everything, jetbrains mono for code
# see rory style guide
dme_theme <- bs_theme(
  version = 5,
  preset = "brite",
  bg = "#FFFFFF", # white
  fg = "#0a2c39", # blue
  primary = "#be1e2e", # red
  secondary = "#9e9e9e", # gray
  base_font = font_google("IBM Plex Sans", wght = c(400, 500, 700)),
  heading_font = font_google("IBM Plex Sans", wght = c(400, 500, 700)),
  code_font = font_google("JetBrains Mono"),
  "font-family-p" = font_google("IBM Plex Sans", wght = c(400, 700))
) |>
  # wanted the labels inside the p tags to still be montserrart
  bs_add_rules("p { font-family: $font-family-p; } label p { font-family: inherit; }") |>
  # text wrap in longer category names (like built enviro) don't go off the panel thingy
  bs_add_rules(".dropdown-toggle { white-space: normal; }") |>
  # navy title bar
  bs_add_rules(".container-fluid > h2 { background-color: #0a2c39; color: #ffffff; padding: 18px 20px; margin: 0 -12px 16px; border-bottom: 6px solid #be1e2e; }") |>
  # red active tab
  bs_add_rules(".nav-tabs .nav-link { color: #0a2c39; } .nav-tabs .nav-link:hover { background-color: #f7e4e5; } .nav-tabs .nav-link.active { background-color: #be1e2e; border-color: #be1e2e; color: #ffffff; }") |>
  # red headings
  bs_add_rules("h3, h4 { color: #be1e2e; }")

# race vars
race_vars <- c(
  "Percent Black/African American",
  "Percent Hispanic/Latino (Regardless of Race)",
  "Percent White (Non-Hispanic)",
  "Percent Asian",
  "Percent All Other Race"
)

# school locations- dcps from the shapefile, charters from dc gis
dcps_locations <- st_read(here::here("data-files", "school_geospatial"), quiet = TRUE) |>
  st_transform(4326) |>
  mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
  select(SCHOOL_ID, geometry)

charter_locations <- readRDS(here::here("data-files", "charter_locations")) |>
  st_transform(4326) |>
  mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
  select(SCHOOL_ID, geometry)

school_locations <- rbind(dcps_locations, charter_locations) |>
  distinct(SCHOOL_ID, .keep_all = TRUE)

school_names <- read.csv(here::here("data-files", "abs_data_demograph.csv"), colClasses = "character") |>
  transmute(SCHOOL_ID = as.integer(School.Code), short_name = School.Name) |>
  distinct(SCHOOL_ID, .keep_all = TRUE)

# score ranges to midpoints
clean_score <- function(x) {
  x <- recode(x, "<1%" = "0.5", "<5%" = "2.5", "<=10%" = "5", ">=90%" = "95", ">95%" = "97.5", ">99%" = "99.5")
  suppressWarnings(as.numeric(x))
}

prep_geom <- function(x, id_col, var_name) {
  x |>
    filter(!st_is_empty(geometry), !is.na(estimate)) |>
    mutate(
      SCHOOL_ID = as.integer(.data[[id_col]]),
      estimate  = as.numeric(estimate),
      variable  = var_name
    ) |>
    select(variable, estimate, SCHOOL_ID, geometry)
}

# 2. Loading Function ----
load <- function(new_data) {
  # 2.1 Local Data ====
  if (new_data == FALSE) {
    data <- readRDS(here::here("data-files", "data")) |>
      filter(variable != "% of Students Chronically Absent, 24-25")
    block_long <- readRDS(here::here("data-files", "block_long"))
    dc_parks_overlay <- readRDS(here::here("data-files", "dc_parks_overlay"))
    air_quality_by_sites_sf <- readRDS(here::here("data-files", "air_quality_by_sites_sf"))
    elascores_geom <- readRDS(here::here("data-files", "elascores_geom"))
    mathscores_geom <- readRDS(here::here("data-files", "mathscores_geom"))
    econdis_geom <- readRDS(here::here("data-files", "econdis_geom"))
    wards_projected <- readRDS(here::here("data-files", "wards_2022_wgs84"))
    tract_election_geo <- readRDS(here::here("data-files", "dc_turnout_by_tract_2024"))
    schools_clustering_cleaned_ind <- readRDS(here::here("data-files", "schools_clustering_cleaned_ind"))
  }
  
  # 2.2 Remote Data ----
    if (new_data) {
      # reading in voter turnout by tract, because the data source won't update itself across different years
      tract_election_geo <- readRDS(here::here("data-files", "dc_turnout_by_tract_2024"))
      
    # Setting API key for census data. Pulls data from census package
    census_api_key("6fdd3d02e0762b982b0c2188bfd0d01b406d7c60")
  
    
    
  # 2.2.1 Tract Data ====
    
    
    # retrieving population by tract data
    tract_pop <- get_decennial(geography = "tract", state = "DC", year = 2020, sumfile = "dhc", variables = "P1_001N") |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44), pop = value) |>
      select(c(short_name, pop))

    # tigris tract shapefile
    # selecting the variables- variable (names of variables), estimate (coorspondering num like income, geometry is shapefiles of census tracts)
    tracts <- tracts(state = "DC") |>
      st_transform(crs = 4326) |>
      select(c(TRACTCE, NAMELSAD, geometry, ALAND))

  # 2.2.2 Neighborhoods, Block, and Ward Location Data ====
    
    
    # reading in the neighborhoods data set
    neighborhoods <- read.csv(here::here("data-files", "Neighborhood_Labels.csv"))

    # convert neighborhood data into sf spatial object
    # I used 3857 because the coords are in web mercator
    neighborhood_points <- st_as_sf(
      neighborhoods,
      coords = c("X", "Y"),
      crs = 3857,
      remove = FALSE
    )

    # (from Ayla) transform neighborhood and tracts into the same coord system
    neighborhood_points <- st_transform(
      neighborhood_points,
      st_crs(tracts)
    )

    # change them into a coord for distance calculations
    tracts_projected <- st_transform(tracts, 4326)
    points_projected <- st_transform(neighborhood_points, 4326)
    
    # From Rory: "Weights: 2020 Census blocks with population (POP20)"
    dc_blocks <- blocks(state = "DC", year = 2020) |>
      # except i did st_transform instead of crs bc we alr have that
      st_transform(4326)

    # Get a point from each block. Got st point on surface postgis documentation
    # https://postgis.net/docs/ST_PointOnSurface.html
    block_points <- st_point_on_surface(dc_blocks)

    # (From Ayla) nearest neighborhoods points... but added block points too
    nearest_neighborhoods <- st_nearest_feature(block_points, points_projected)
    block_points$NEIGHBORHOOD <- neighborhoods$NAME[nearest_neighborhoods]
    
    wards_projected <- readRDS(here::here("data-files", "wards_2022_wgs84"))
      
    block_points <- st_join(block_points, wards_projected, join = st_within)

    # sorting the tracts into neighborhoods and wards by weight
    tract_weighted <- block_points |>
      st_drop_geometry() |>
      # group tracts by by neighborhood and ward
      group_by(TRACTCE = TRACTCE20, neighborhood = NEIGHBORHOOD, ward) |>
      # weight by sum population
      summarize(pop = sum(POP20), .groups = "drop") |>
      # group tract var
      group_by(TRACTCE) |>
      slice_max(pop, n = 1, with_ties = FALSE) |>
      select(-pop)

    # join tracts points with weighted by tract var
    tracts_projected <- left_join(tracts_projected, tract_weighted, by = "TRACTCE")

    # change neigh var name
    tracts_projected <- tracts_projected |>
      rename(NEIGHBORHOOD = neighborhood)

    # new tracts into polygons by neighborhood
    neighborhood_polygons <- tracts_projected |>
      group_by(NEIGHBORHOOD) |>
      summarise(.groups = "drop") |>
      st_transform(4326)
    
  # 2.2.2.1 Point Data for Public and Charter Schools  ==== 
    
    charters_point <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Education_WebMercator/MapServer/1"), fields = "SCHOOL_ID")
    
    # Loading in the public schools (DCPS) coordinates shapefile
    schools_shapefile <- st_read(here::here("data-files", "school_geospatial"))
    
    # Only coordinates and school ID (cuz this one was shapefile)
    # dcps_point <- dcps_point|>
    #    select(SCHOOL_ID, geometry)
    
    # Join school and charter point data
    # dcps_charter_points <- rbind(charters_point, dcps_point)
    
    # transform shapefile
    schools_shapefile <- st_transform(
      schools_shapefile,
      st_crs(tracts)
    )
    
  # 2.2.2.1.2 School Sectors: DCPS In-Boundary, DCPS Citywide, Public Charter ====  
    
    sectors_data <- read.csv(here::here("data-files", "sectors_data.csv"))
    
    school_sectors <- sectors_data |>
      rename(school_code = School.Code,
             school_sector = School.Sector)|>
      distinct(school_code, school_sector)
    
    # 2.2.2.1.3 Grade Bands: PK3-5, 6-8, 9-12, Adult/Alternative ===
    # Also, (PK3-5; 6-8) (PK3-5, 6-8, 9-12), (6-8, 9-12)
    
    grade_bands_data <- read.csv(here::here("data-files", "grade_bands.csv"))
    
    grade_bands <- grade_bands_data |>
      rename(year = School.year,
             school_code = School.code,
             grade_band = Grade.range)|> 
      filter(year == "SY26-27")|>
      select(school_code, grade_band)
    
  # 2.2.2.2 School Attendance Zones (elementary) ===
    
    attend_zones <- st_read(here::here("data-files", "elementary_school_attendance_zones"))
    
  # 2.2.3 Getting ACS Data ====
    
    # Names of variables that your pulling
    # Geometry- shapefile instead of dataset
    # variable called shortname- shortens name of census tract like tract 1 etc
    # st transform from sf package, transforming everything to default coordinates
    data <- get_acs(geography = "tract", variables = c("Median Household Income" = "S1901_C01_012", "Median Rent" = "DP04_0134", "Poverty Rate (%)" = "S1701_C03_001", "Percent Foreign-Born" = "DP02_0094P",
      # race, only hispanic includes hispanic people
      "Percent Black/African American" = "DP05_0097P", "Percent Hispanic/Latino (Regardless of Race)" = "DP05_0090P", "Percent White (Non-Hispanic)" = "DP05_0096P", "Percent Asian" = "DP05_0099P",
      # native, pacific islander, some other, two or more
      "Other 1" = "DP05_0098P", "Other 2" = "DP05_0100P", "Other 3" = "DP05_0101P", "Other 4" = "DP05_0102P",
      # employment rate = employment/population ratio (S2301_C03), all races and sexes
      "Employment Rate Age 20-24" = "S2301_C03_003", "Employment Rate Age 25-29" = "S2301_C03_004",
      # educational attainment = % of population 25+ with HS diploma (or equivalent) or higher / bachelor's or higher, all races and sexes
      "High School Graduation Percentage" = "DP02_0067P", "Bachelor's or Higher Percentage" = "DP02_0068P"), year = 2024, state = "DC", geometry = TRUE, survey = "acs5") |>
      mutate(TRACTCE = substr(GEOID, nchar(GEOID) - 5, nchar(GEOID))) |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44)) |>
      st_transform(crs = 4326) |>
      select(c(variable, estimate, short_name, TRACTCE, geometry))
    
    # adding up other race
    data <- data |>
      mutate(variable = if_else(str_starts(variable, "Other "), "Percent All Other Race", variable)) |>
      group_by(variable, short_name) |>
      mutate(estimate = sum(estimate)) |>
      ungroup() |>
      distinct(variable, short_name, .keep_all = TRUE)

    data <- data |>
      left_join(tract_weighted, by = "TRACTCE") |>
      filter(!is.na(neighborhood)) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    

    # END tract/ward/neighborhood part!

  # 2.2.4 Crime Data ====

    # crime data read in, this is points but just moved it into tract. Turns track ID into character var
    crimes <- read.csv("https://hub.arcgis.com/api/v3/datasets/74d924ddc3374e3b977e6f002478cb9b_7/downloads/data?format=csv&spatialRefId=4326&where=1%3D1") |>
      filter(!is.na(CENSUS_TRACT)) |>
      mutate(TRACTCE = sprintf("%06d", CENSUS_TRACT)) |>
      group_by(TRACTCE) |>
      summarize(estimate = n())

    # transforming to 4326 is a coordinate reference system... way its projected on a map
    crime_tracts <- st_transform(tracts, crs = 4326)

    # Join track shapefile with crimes dataset
    # Changed second line fyi -alice
    crime_tracts <- left_join(tracts, crimes, by = join_by(TRACTCE)) |>
      left_join(tract_weighted, by = "TRACTCE") |>
      rename(short_name = "NAMELSAD")

    crime_tracts <- left_join(crime_tracts, tract_pop, by = join_by(short_name)) |>
      mutate(estimate = round(estimate / pop, 2)) |>
      mutate(variable = "Crimes Per Capita in 2025") |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    
    
  # 2.2.5 Grad and Commute Data ====
    # HS grad grads (includes demographic rates too), but doesn't include charter schools
    hs_grad_rates <- read.csv(here::here("data-files", "hs_grad_rates.csv"))

    # student commute patterns by school planning area- 10 planning areas
    commute_pl <- read.csv(here::here("data-files", "commute_patterns_sp_area.csv"))

    # student commute patterns by ward
    commute_ward <- read.csv(here::here("data-files", "commute_patterns_ward.csv"))

    # 2.2.8 Absenteeism and Attendance Data
    # ALICE! come back and fix THIS part! … qwerty123 ... LINE 294!
    # now this is DIFFERENT absenteeism... OSSE !!!
    # this is NOT PERCENT LIKE CHECKBOX, this is METRIC SCORE
    # absentee by demographic breakdown
    # see data dictionary i sent
    abs_demog <- read.csv(here::here("data-files", "abs_data_demograph.csv"))

    abs_en_clean <- abs_demog |>
      # rename cols
      rename(
        school_code = School.Code,
        demographic = Student.Group,
        prek_abs_growth = Metric,
        metric_score = Metric.Score,
        metric_n = Metric.N,
        lea_code = LEA.Code
      ) |>
      # new col, separating charter school and DCPS
      # DCPS always has LEA 1, everything else another num
      mutate(pub_charter = ifelse(lea_code == 1, "DCPS", "Charter"))

    # ALL chronic absensteeism df
    chron_abs_all <- abs_en_clean |>
      # only chron abs
      filter(prek_abs_growth == "Chronic Absenteeism") |>
      # select vars 4 pivot
      select(school_code, pub_charter, demographic, metric_score) |>
      # breaks down the student group and metric rows into columns
      # organizaed by the school and its LEA (public or charter)
      # metric score measured, left out n for now but could add
      pivot_wider(
        names_from = demographic,
        values_from = metric_score
      )

    # only pre-k chron abs
    chron_abs_prek <- abs_en_clean |>
      filter(prek_abs_growth == "Pre-K Chronic Absenteeism") |>
      select(school_code, pub_charter, demographic, metric_score) |>
      pivot_wider(
        names_from = demographic,
        values_from = metric_score
      )

    # attendance growth
    attendance_growth <- abs_en_clean |>
      filter(prek_abs_growth == "Attendance Growth") |>
      select(school_code, pub_charter, demographic, metric_score) |>
      pivot_wider(
        names_from = demographic,
        values_from = metric_score
      )

    # 2.2.6 6 and 12 Month Post-Secondary Enrollment, Four and Five Year Graduation Rates ===
    # in order to see four and five year grad rates and 6 and 12 month postsecondary enrollment, OSSE only had data for 43 schools... see count chunk
    
    # 43 (all) schools have the four-year graduation rate
    # 41 schools have the five-year graduation rate
    # 40 schools have six month post-secondary enrollment 
    # 39 schools have six month post-secondary enrollment 
    
    # grad rates 4 and 5 year, college enrollment 6 and 12 months after grad
    grad_post_enrol <- read.csv(here::here("data-files", "graduation_college_enrollment.csv"))
    
    # for me
    colnames(grad_post_enrol)
    
    grad_post_clean <- grad_post_enrol |>
      rename(school_name = School.Name,
             school_code = School.Code, 
             demographic = Student.Group,
             grad_ff_post = Metric,
             metric_score = Metric.Score,
             metric_n = Metric.N,
             lea_code = LEA.Code)|>
      # so can see data for each school next to each otehr
      arrange(school_code)|>
      # new col, separating charter school and DCPS
      # DCPS always has LEA 1, everything else another num
      mutate(pub_charter = ifelse(lea_code == 1, "DCPS", "Charter"))
    
    only_overall <- grad_post_clean |>
      filter(demographic == "All Report Card Students")
    
    only_overall |> count(school_name)
    # there are 43 high schools in the dataset.
    # 43 (all) schools have the four-year graduation rate
    # 41 schools have the five-year graduation rate
    # 40 schools have six month post-secondary enrollment 
    # 39 schools have six month post-secondary enrollment 
    
    # overall_rate - it's broken down by demographic for each school. if we just want to do it for overall students that variable is called "overall_rate"
    
    # 4-year grad rate 
    four_year <- grad_post_clean |>
      # only 4-year grad rate
      filter(grad_ff_post == "Four-Year Graduation Rate")|>
      # select vars 4 pivot
      select(school_code, pub_charter, demographic, metric_score)|>
      # breaks down the student group and metric rows into columns
      # organizaed by the school and its LEA (public or charter) 
      # metric score measured, left out n for now but could add
      pivot_wider(names_from = demographic,
                  values_from = metric_score)|>
      rename(overall_rate = `All Report Card Students`)
    
    # 5-year grad rate 
    five_year <- grad_post_clean |>
      filter(grad_ff_post == "Five-Year Graduation Rate")|>
      select(school_code, pub_charter, demographic, metric_score)|>
      pivot_wider(names_from = demographic,
                  values_from = metric_score)|>
      rename(overall_rate = `All Report Card Students`)
    
    # enrolled in college/post-secondary within 6 months of grad
    six_month_post <- grad_post_clean |>
      filter(grad_ff_post == "6-Month Postsecondary Enrollment (2023-24 Graduates)")|>
      select(school_code, pub_charter, demographic, metric_score)|>
      pivot_wider(names_from = demographic,
                  values_from = metric_score)|>
      rename(overall_rate = `All Report Card Students`)
    
    # enrolled in college/post-secondary within 12 months of grad
    twelve_month_post <- grad_post_clean |>
      filter(grad_ff_post == "12-Month Postsecondary Enrollment (2022-23 Graduates)")|>
      select(school_code, pub_charter, demographic, metric_score)|>
      pivot_wider(names_from = demographic,
                  values_from = metric_score)|>
      rename(overall_rate = `All Report Card Students`)
    
    # Enrollment by Grade ====
    
    # guys! I wonder if a way to include the level of school in the propensity scoring is to have a variable that is enrollment by grade!
    # enrollment audit has that data
    # but not for every school in DC
    enroll_by_grade <- read.csv(here::here("data-files", "enroll_by_grade.csv"))

    # 2.2.5 Pre-K CLASS Framework Metric Scores Data ====
    
    class_scores_original <- read.csv(here::here("data-files", "CLASS_metrics.csv"))
    
    class_scores_step1 <- class_scores_original |>
      # rename cols
      rename(
        school_code = School.Code,
        demographic = Student.Group,
        metric_type = Metric,
        metric_score = Metric.Score,
        metric_n = Metric.N,
        lea_code = LEA.Code
      )|>
      # new col, separating charter school and DCPS
      # DCPS always has LEA 1, everything else another num
      mutate(pub_charter = ifelse(lea_code == 1, "DCPS", "Charter"))
    
    # pivot wide
    # so there are 3 metric types in the CLASS score framework. all in one column, need 3
    # CLASS - Pre-K Emotional Support
    # CLASS - Pre-K Classroom Organization
    # CLASS - Pre-K Instructional Support
    # got rid of other stuff didnt need
    class_scores_clean <- class_scores_step1 |>
      select(school_code, pub_charter, metric_type, metric_score)|>
      pivot_wider(
        names_from = metric_type,
        values_from = metric_score)
    
    # data sets for each type of class scores!
    #qwerty
    
  # 2.2.6 Employment Data ====
    #
    # j making sure i have the right age groups
    load_variables(2024, "acs5/subject", cache = TRUE) |>
      filter(str_starts(name, "S2301_C04")) |>
      select(name, label)

    employment <- get_acs(
      geography = "tract",
      variables = c(
        "Unemployment Rate 20-24" = "S2301_C04_003",
        "Unemployment Rate 25-29" = "S2301_C04_004"
      ),
      year = 2024,
      state = "DC",
      geometry = FALSE,
      survey = "acs5"
    ) |>
      mutate(TRACTCE = substr(GEOID, nchar(GEOID) - 5, nchar(GEOID))) |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44)) |>
      select(c(variable, estimate, moe, short_name, TRACTCE)) |>
      pivot_wider(names_from = variable, values_from = c(estimate, moe))

  # School Student Populations ===
  
    initial_school_demogs <- read.csv(here::here("data-files", "school_profile.csv"))
    # this data is way crazier than I thought, gonna work on this tomorrow.
    
    
  # 2.2.7 Census Pre-K Enrollment Data ====
    #
    # vector for race
    # acs language not mine
    # the letter is the letter that the race table ID uses- white A, etc
    # ppl left out, esp for hispanic (but dw  cuz i didnt sum them or anything)
    # white alone is white total including "white" latino, so idk how or if we should include that
    races <- c(
      A = "White alone",
      B = "Black alone",
      C = "American Indian/Alaska Native alone",
      D = "Asian alone",
      E = "Native Hawaiian/Pacific Islander alone",
      F = "Some other race alone",
      G = "Two or more races",
      H = "White alone, not Hispanic",
      I = "Hispanic or Latino"
    )

    # vector for enrollment variables
    # easier for me to make this and then pull from acs
    enroll_vars <- c(
      # all races
      "Nursery/preschool|All races"      = "B14007_003",
      "Kindergarten|All races"           = "B14007_004",
      # by race
      setNames(paste0("B14007", names(races), "_003"), paste0("Nursery/preschool|", races)),
      setNames(paste0("B14007", names(races), "_004"), paste0("Kindergarten|", races))
    )

    # pulling from acs
    # same as before, modeled off unas code (thx una)
    # i could only get the race breakdown for the 2024 data
    enrollment <- get_acs(
      geography = "tract",
      variables = enroll_vars,
      year = 2024,
      state = "DC",
      # just so it doesnt load super slow rn
      geometry = FALSE,
      survey = "acs5"
    ) |>
      mutate(TRACTCE = substr(GEOID, nchar(GEOID) - 5, nchar(GEOID))) |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44)) |>
      # so that measure and race and two separate like "measure|race"
      separate(variable, into = c("measure", "race"), sep = "\\|") |>
      select(c(measure, race, estimate, moe, short_name, TRACTCE))

    # pulling from acs
    enrollment <- get_acs(
      geography = "tract",
      variables = enroll_vars,
      year = 2024,
      state = "DC",
      # just so it doesnt load super slow rn
      geometry = FALSE,
      survey = "acs5"
    ) |>
      mutate(TRACTCE = substr(GEOID, nchar(GEOID) - 5, nchar(GEOID))) |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44)) |>
      # splits "measure|race" into 2 columns
      # sep() = separate = reg expression (had to search) but works like OR
      separate(variable, into = c("measure", "race"), sep = "\\|") |>
      select(c(measure, race, estimate, moe, short_name, TRACTCE))


    # tract join
    dc_tracts <- tigris::tracts("DC", year = 2024) |>
      st_transform(crs = 4326) |>
      select(TRACTCE, geometry)

    employment_sf <- dc_tracts |>
      left_join(employment, by = "TRACTCE")

    

  # 2.2.8 Air Quality Data ====

    # Loading in air quality data
    air_quality <- read.csv(here::here("data-files", "air-quality-history.csv"))

    # Cleaning data
    air_quality <- air_quality |>
      mutate(DATETIME_LOCAL = lubridate::ymd_hms(DATETIME_LOCAL)) |>
      mutate(year = lubridate::year(DATETIME_LOCAL))

    air_quality_2024 <- air_quality |>
      filter(
        year == 2024,
        PARAMETER_NAME %in% c("Nitrogen dioxide (NO2)", "PM2.5 - Local Conditions", "Ozone")
      ) |>
      mutate(
        month = lubridate::month(DATETIME_LOCAL)
      )

    # Getting monthly and annual average AQIs by site
    air_quality_monthly_aqi <- air_quality_2024 |>
      group_by(LOCAL_SITE_NAME, PARAMETER_NAME, month) |>
      summarize(
        monthly_aqi = mean(AQI, na.rm = TRUE),
        .groups = "drop"
      )

    air_quality_monthly_aqi_overall <- air_quality_monthly_aqi |>
      group_by(LOCAL_SITE_NAME, month) |>
      summarize(
        monthly_aqi = max(monthly_aqi, na.rm = TRUE),
        .groups = "drop"
      )

    air_quality_monthly_aqi_wide <- air_quality_monthly_aqi_overall |>
      mutate(
        month = month.name[month]
      ) |>
      pivot_wider(
        names_from = month,
        values_from = monthly_aqi
      )

    air_quality_annual_aqi <- air_quality_2024 |>
      group_by(LOCAL_SITE_NAME) |>
      summarize(
        annual_aqi = mean(AQI, na.rm = TRUE),
        .groups = "drop"
      )

    air_quality_annual_aqi <- air_quality_monthly_aqi_overall |>
      group_by(LOCAL_SITE_NAME) |>
      summarize(
        annual_aqi = mean(monthly_aqi, na.rm = TRUE),
        .groups = "drop"
      )

    air_quality_by_sites <- air_quality_monthly_aqi_wide |>
      left_join(
        air_quality_annual_aqi,
        by = "LOCAL_SITE_NAME"
      ) |>
      mutate(
        across(
          where(is.numeric),
          ~ round(.x, 1)
        )
      )

    # getting site locations from original dataset
    air_quality_locations <- air_quality_2024 |>
      select(
        LOCAL_SITE_NAME,
        LATITUDE,
        LONGITUDE
      ) |>
      distinct()

    air_quality_by_sites <- air_quality_by_sites |>
      left_join(
        air_quality_locations,
        by = "LOCAL_SITE_NAME"
      )

    # creating spatial object from the lat and long coordinates given in dataset 4326 is the ESPG identifier for WSG84
    air_quality_by_sites_sf <- st_as_sf(
      air_quality_by_sites,
      coords = c("LONGITUDE", "LATITUDE"),
      crs = 4326
    )

  # 2.2.9 Built Environment Indicators ====

    # Loading in built environment indicators and selecting relevant columns
    built_environment <- st_read(here::here("data-files", "built_environment_indicators")) |>
      select(c(TRACTCE, m1_1_schoo:m9_5_HIN))

    # Changing column names so they're informative
    colnames(built_environment)[2:42] <- c(
      "Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School",
      "Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 2-Minute Walk of School Crossing Guard",
      "Percent Tract Along Safe Route to School", "Percent Tract Within 15-Minute Walk of Library",
      "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet",
      "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Households With Work Commute Under 45 Mins",
      "Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution",
      "Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent Housing Units Affordable",
      "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Bus Stop",
      "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location",
      "Percent Street Area With Bike Lanes", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Alleys and Parking Lots",
      "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area",
      "Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 15-Minute Walk of Healthy Corner Store",
      "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Liquor Store",
      "Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider",
      "Percent Tract With Tree Canopy", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail",
      "Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Percent Tract Within Floodplain",
      "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight",
      "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station",
      "Percent Tract Within 250 Feet of High Injury Network Corridor"
    )

    # pivoting to longer format and reformatting percentage variables to percent, and rounding each number to 2 decimal places
    built_environment <- built_environment |>
      pivot_longer("Percent Tract Within 15-Minute Walk to School":"Percent Tract Within 250 Feet of High Injury Network Corridor", names_to = "variable", values_to = "estimate") |>
      mutate(estimate = case_when(variable == "Land Use Diversity Score (0-1)" ~ round(estimate, 2),
        .default = round(estimate * 100, 2)
      ))

    # transforming CRS to match other data
    built_environment <- st_transform(built_environment, crs = "WGS84")

    # tract names and join
    tract_base <- tracts(state = "DC") |>
      st_transform(crs = 4326) |>
      select(TRACTCE, short_name = NAMELSAD, geometry) |>
      st_drop_geometry()

    built_environment_tracts <- built_environment |>
      left_join(tract_base, by = "TRACTCE") |>
      left_join(tract_weighted, by = "TRACTCE") |>
      st_as_sf() |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    

  # 2.2.10 Child Development Centers Data ====

    child_development <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Public_Service_WebMercator/MapServer/33"), fields = "")

    child_development <- st_transform(child_development, crs = 4326)

    # assigning each center to a Census tract
    centers_intersect <- st_intersection(child_development, tracts)

    # counting number of centers per Census tract
    centers_count <- as.data.frame(centers_intersect)[c("TRACTCE", "NAMELSAD")] |>
      group_by(TRACTCE, NAMELSAD) |>
      summarise(estimate = n(), .groups = "drop")

    # joining tracts, weights, and formatting columns to match side-by-side structure
    child_development_tracts <- tracts |>
      select(TRACTCE, NAMELSAD, geometry) |>
      left_join(centers_count, by = c("TRACTCE", "NAMELSAD")) |>
      left_join(tract_weighted, by = "TRACTCE") |>
      mutate(
        estimate = case_when(is.na(estimate) ~ 0, .default = estimate),
        short_name = NAMELSAD,
        variable = "Child Development Centers Per Capita"
      ) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    

  # 2.2.11 Affordable Housing Data ====

    # loading affordable housing data into R and filtering to completed projects only
    affordable_housing <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Property_and_Land_WebMercator/FeatureServer/62"), fields = c("TOTAL_AFFORDABLE_UNITS", "STATUS_PUBLIC")) |>
      filter(STATUS_PUBLIC == "Completed 2015 to Date") |>
      select(!STATUS_PUBLIC)

    affordable_housing <- st_transform(affordable_housing, crs = "WGS84")

    # assigning each point to a Census tract
    housing_intersect <- st_intersection(affordable_housing, tracts)

    # counting number of affordable units per Census tract
    housing_counts <- as.data.frame(housing_intersect)[c("NAMELSAD", "TOTAL_AFFORDABLE_UNITS")] |>
      group_by(NAMELSAD) |>
      mutate(estimate = sum(TOTAL_AFFORDABLE_UNITS)) |>
      ungroup() |>
      select(!TOTAL_AFFORDABLE_UNITS) |>
      distinct()

    # joining tracts with housing units
    affordable_housing_tracts <- tracts |>
      left_join(housing_counts, by = join_by("NAMELSAD")) |>
      left_join(tract_weighted, by = join_by("TRACTCE")) |>
      rename(short_name = NAMELSAD) |>
      mutate(
        estimate = case_when(is.na(estimate) ~ 0,
          .default = estimate
        ),
        variable = "Affordable Housing Units Constructed Since 2015 Per Capita"
      ) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    

  # 2.2.12 Transit Stops Data ==== 

    # retrieving DC polygon to filter transit_stops by when retrieving so the data retrieval can happen more quickly and reliably
    dc <- places(state = "DC") |>
      select(geometry) |>
      st_as_sfc()
      
    
    # loading transit stops data into R
    # it doesn't load in unless I do stop_type_text as a field
    transit_stops <- arc_select(arc_open("https://services.arcgis.com/xOi1kZaI0eWDREZv/ArcGIS/rest/services/NTAD_National_Transit_Map_Stops/FeatureServer/0"), fields = c("stop_type_text"), filter_geom = dc)

    transit_stops <- st_transform(transit_stops, crs = "WGS84") |>
      mutate(stop_id = row_number())

    transit_counts <- st_join(
      tracts |> select(TRACTCE),
      transit_stops |> select(stop_id),
      join = st_intersects,
      left = TRUE
    ) |>
      st_drop_geometry() |>
      group_by(TRACTCE) |>
      mutate(
        estimate = n_distinct(stop_id, na.rm = TRUE),
        .groups = "drop"
      )

    transit_tracts <- tracts |>
      select(TRACTCE, NAMELSAD, geometry) |>
      left_join(transit_counts, by = "TRACTCE") |>
      left_join(tract_weighted, by = "TRACTCE") |>
      mutate(
        short_name = NAMELSAD,
        variable = "Transit Stops Per Capita"
      ) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry) |>
      distinct()

  # 2.2.13 Parks & Rec Data ====

    dc_parks_sf <- st_read(
      "https://opendata.dc.gov/api/download/v1/items/287eaa2ecbff4d699762bbc6795ffdca/geojson?layers=9"
    )

    dc_parks_sf <- st_transform(
      dc_parks_sf,
      st_crs(tracts)
    )

    dc_parks_sf <- dc_parks_sf |>
      mutate(park_id = row_number())

    # counting each park in tract
    park_counts <- st_join(
      tracts |> select(TRACTCE, short_name = NAMELSAD),
      dc_parks_sf |> select(park_id),
      join = st_intersects,
      left = TRUE
    ) |>
      st_drop_geometry() |>
      group_by(TRACTCE, short_name) |>
      summarise(
        park_estimate = n_distinct(park_id, na.rm = TRUE),
        .groups = "drop"
      )

    # adding counts to geometry
    park_tracts <- tracts |>
      select(TRACTCE, geometry) |>
      left_join(park_counts, by = "TRACTCE") |>
      left_join(tract_weighted, by = "TRACTCE") |>
      mutate(
        estimate = coalesce(park_estimate, 0L),
        variable = "Parks Per Capita"
      ) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)
    

    # parks and recs overlay for checkbox

    dc_parks_overlay <- dc_parks_sf |>
      select(c(NAME, geometry))


  # 2.2.14 Pre K Enrollment Data ====

    preK_enrollment <- read_excel(here::here("data-files", "Public Pre-K Enrollment by Ward.xlsx"))

    preK_enrollment <- preK_enrollment |>
      filter(Location != "District of Columbia") |>
      filter(TimeFrame == "2023-24") |>
      group_by(Location) |>
      select(c("Location", "Data")) |>
      rename(ward = Location)

    preK_enrollment <- tracts |>
      left_join(tract_weighted, by = "TRACTCE") |>
      left_join(preK_enrollment, by = "ward") |>
      mutate(
        estimate = Data,
        variable = "PreK Enrollment 2023-24",
        short_name = NAMELSAD
      ) |>
      select(
        variable, estimate, short_name, neighborhood, ward, geometry
      ) |>
      st_as_sf()
    
  # 2.2.14.1 Charter Schools Data ==== 
    
    charters <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Education_WebMercator/MapServer/1"), fields = "SCHOOL_ID")
    
  # 2.2.14.1 Housing Characteristics Data ==== 
    
    housing_char <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Demographic_WebMercator/MapServer/44"),
                               fields = c("DP04_0047E", # Housing Tenture: Renter-occupied
                                        "DP04_0046E", # Housing Tenture: ownner-occupied
                                        "DP04_0048E", # Average household size of owner-occupied unit
                                        "DP04_0049E", # Average household size of renter-occupied unit
                                        "DP04_0004E", # Homeowner Vacancy Rate
                                        "DP04_0005E", # Renter vacancy rate
                                        "DP04_0091E", # Morgage status: Housing units with a mortgage
                                        "DP04_0092E", # Morgage status: Housing units without a mortgage
                                        "DP04_0101E", # SELECTED MONTHLY OWNER COSTS (SMOC): Housing units with a mortgage: Median (dollars)
                                        "DP04_0110E", # SELECTED MONTHLY OWNER COSTS AS A PERCENTAGE OF HOUSEHOLD INCOME 
                                        "DP04_0134E", # Occupied units paying rent: Median (dollars)
                                        "DP04_0136E", # GROSS RENT AS A PERCENTAGE OF HOUSEHOLD INCOME (GRAPI)
                                        "DP04_0089E", # VALUE: Owner-occupied units: Median (dollars)
                                        "DP04_0050E", # YEAR HOUSEHOLDER MOVED INTO UNIT: Occupied housing units

                                        # years- lots of options but this was the only way could get it sorry. they do counts by years.
                                       "DP04_0051E", # Moved in 2021 or later
                                       "DP04_0052E", # Moved in 2018 to 2020
                                       "DP04_0053E", # Moved in 2010 to 2017
                                       "DP04_0054E", # Moved in 2000 to 2009
                                       "DP04_0055E", # Moved in 1990 to 1999
                                       "DP04_0056E" #  Moved in 1989 and earlier
                               )
    )
    
    # 2.2.15 3rd Grade and 8th Grade Metrics Data ----
    og_3rd_ela <- read_xlsx(here::here("data-files", "2025-26 Public File School Level DCCAPE and MSAA Data.xlsx"), sheet = 3)
    
    clean_3rd_ela <- og_3rd_ela |>
      filter(`Student Group` == "All Students") |>
      filter(`Enrolled Grade or Course` == "Grade 3-All") |>
      filter(`Subject` == "ELA") |>
      select(c("School Code", "Percent")) |>
      rename("SCHOOL_ID" = "School Code") |>
      mutate(variable = "Percent 3rd Grade Students Meeting/Exceeding ELA Requirements") 
    
    clean_3rd_ela$Percent <- as.integer(clean_score(clean_3rd_ela$Percent))
   
    
    dcps_locs <-   st_read(here::here("data-files", "dcps_geom"), quiet = TRUE) |>
      st_transform(4326) |>
      mutate(SCHOOL_ID = as.character(SCHOOL_ID)) |>
      select(c("SCHOOL_ID", "geometry", "SCHOOL_YEA")) |>
      filter(SCHOOL_YEA == "SY25-26") |>
      distinct(SCHOOL_ID, .keep_all = TRUE)
      
    
    elascores_geom <- dcps_locs |>
      right_join(clean_3rd_ela, by = "SCHOOL_ID") |>
      rename(estimate = "Percent") |>
      rename(`School Code` = "SCHOOL_ID")
    
    elascores_geom$estimate <- as.integer(elascores_geom$estimate)
    
    og_8th_math <- read_xlsx(here::here("data-files", "2025-26 Middle School Advanced Math Public File School Level DCCAPE Data.xlsx"), sheet = 3)
    
    
    clean_8th_math <- og_8th_math |>
      filter(`Student Group` == "All Students") |>
      filter(`Enrolled Grade or Course` == "MS-Algebra I") |>
      filter(`Subject` == "Math") |>
      select(c("School Code", "Percent")) |>
      rename("SCHOOL_ID" = "School Code") |>
      mutate(variable = "Percent 8th Grade Students Meeting/Exceeding Algebra Requirements") 
    
    clean_8th_math$Percent <- as.integer(clean_score(clean_8th_math$Percent))
    
    
    
    
    mathscores_geom <- dcps_locs |>
      right_join(clean_8th_math, by = "SCHOOL_ID") |>
      rename(estimate = "Percent") |>
      rename(`School Code` = "SCHOOL_ID")
    
    mathscores_geom$estimate <- as.integer(mathscores_geom$estimate)
    
    
    
    # 2.2.15.3 Economic Disadvantage ----
    economic_disadvantage <- read_xlsx(here::here("data-files", "EdScape_Chapter 2 Schools_Special Pop Students Public School Locations_2025 (1).xlsx"), sheet = 8)
   
     clean_econdis <- economic_disadvantage |>
       filter(`School year` == "SY24-25") |>
       select(c("School Code", "School Sector", "Share of At Risk Students")) |>
       rename("SCHOOL_ID" = `School Code`) |>
       mutate(SCHOOL_ID = as.character(SCHOOL_ID))
     
    dcps_locs <- dcps_locs |>
      select(-SCHOOL_YEA)
    
     econdis_geom <- dcps_locs |>
       right_join(clean_econdis, by = "SCHOOL_ID") |>
       rename(estimate = "Share of At Risk Students")
    
    
    
    # 2.2.16 Binding and Joining all Data ====
    data <- rbind(data, crime_tracts, built_environment_tracts, child_development_tracts, affordable_housing_tracts, park_tracts, transit_tracts, preK_enrollment, tract_election_geo)


    # denoting which variables are percents vs. not, and which should have a dollar sign before them
    data <- data |>
      mutate(
        percent = case_when((variable %in% c("Median Household Income", "Median Rent", "Crimes Per Capita in 2025", "Land Use Diversity Score (0-1)", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita", "PreK Enrollment 2023-24") | is.na(estimate)) ~ FALSE,
          .default = TRUE
        ),
        dollars = case_when((variable %in% c("Median Household Income", "Median Rent") & !is.na(estimate)) ~ TRUE,
          .default = FALSE
        )
      )

    tracts_join <- tracts |>
      st_drop_geometry() |>
      select(c(NAMELSAD, ALAND)) |>
      rename(land_area = ALAND, short_name = NAMELSAD)

    # joining data with tract_pop to provide the population of each tract
    data <- left_join(data, tract_pop, by = join_by("short_name"))

    data <- left_join(data, tracts_join, by = join_by("short_name")) |>
      # computing population-weighted estimates for count variables
      mutate(estimate = case_when(variable %in% c("Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita") ~ round(as.numeric(estimate) / pop, 2),
        .default = as.numeric(estimate)
      ))
    
    schools_clustering <- read.csv(here::here("data-files", "schools_clustering_results.csv"))

    schools_clustering_cleaned_ind <- schools_clustering |>
      select(-clusters_agglo)
    
    dcps_locs_clusters <-   st_read(here::here("data-files", "dcps_geom"), quiet = TRUE) |>
      st_transform(4326) |>
      mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
      rename(school_code = SCHOOL_ID) |>
      select(c(school_code, SCHOOL_NAM, geometry)) |>
      distinct(school_code, .keep_all = TRUE)
    
    schools_clustering_cleaned_ind <- schools_clustering_cleaned_ind |>
      left_join(dcps_locs_clusters, by = "school_code")
    
    clusters_grouped <- schools_clustering_cleaned_ind |>
      group_by(cluster) |>
      summarize(cluster_counts = n())
    
    summary_stats_cluster <- function(data, variables) {
      
      vals <- data |>
        st_drop_geometry() |>
        select(all_of(variables))
      
      data.frame(
        Variable = unname(variable_labels_clustering[variables]),
        n = sapply(vals, function(x) sum(!is.na(x))),
        median = sapply(vals, function(x) median(x, na.rm = TRUE)),
        mean = sapply(vals, function(x) mean(x, na.rm = TRUE)),
        sd = sapply(vals, function(x) sd(x, na.rm = TRUE))
      ) |>
        mutate(
          across(c(median, mean, sd), ~round(.x, 2))
        )
    }
    # rory repeat
    blocks_sf <- blocks(state = "DC", year = 2020) |>
      st_transform(4326)

    # To see where I figured out the variable names and broke this down:
    # see blockview.qmd in our repo
    block_data <- get_decennial(
      geography = "block", state = "DC", year = 2020, sumfile = "dhc",
      variables = c(
        pop         = "P1_001N",
        race_total  = "P3_001N",
        white       = "P3_002N",
        black       = "P3_003N",
        aian        = "P3_004N",
        asian       = "P3_005N",
        nhpi        = "P3_006N",
        other_race  = "P3_007N",
        two_or_more = "P3_008N",
        occ_total   = "H4_001N",
        owned_mort  = "H4_002N",
        owned_free  = "H4_003N",
        renter      = "H4_004N"
      ),
      output = "wide"
    ) |>
      mutate(
        owner      = owned_mort + owned_free,
        pct_white  = 100 * white / race_total,
        pct_black  = 100 * black / race_total,
        pct_asian  = 100 * asian / race_total,
        pct_renter = 100 * renter / occ_total,
        pct_owner  = 100 * owner / occ_total
      )

    # add neighborhood and ward to each block (alr have b4 in block points)
    block_lookup <- block_points |>
      st_drop_geometry() |>
      select(GEOID20, neighborhood = NEIGHBORHOOD, ward)

    # join block vars estimates with blocks_sf shapefile
    block_long <- block_data |>
      mutate(pop2 = pop) |>
      select(GEOID, pop2, pop, starts_with("pct_")) |>
      pivot_longer(-c(GEOID, pop), names_to = "variable", values_to = "estimate") |>
      mutate(
        # renaming all the variables- no hispanic yet, will add next time
        variable = recode(variable,
          pop2 = "Total Population (2020)",
          pct_white = "Percent White Alone (2020)",
          pct_black = "Percent Black Alone (2020)",
          pct_asian = "Percent Asian Alone (2020)",
          pct_renter = "Percent Renter-Occupied (2020)",
          pct_owner = "Percent Owner-Occupied (2020)"
        ),
        estimate = if_else(is.finite(estimate), estimate, NA_real_),
        short_name = paste("Block", GEOID),
        percent = case_when((variable == "Total Population (2020)" | is.na(estimate)) ~ FALSE,
          .default = TRUE
        ),
        # adding all-FALSE dollars variable so there won't be an error when my code I wrote for the other part of the app also runs for this one
        dollars = FALSE
      ) |>
      left_join(block_lookup, by = c("GEOID" = "GEOID20")) |>
      left_join(select(blocks_sf, GEOID20, geometry),
        by = c("GEOID" = "GEOID20")
      ) |>
      st_as_sf() |>
      select(variable, estimate, short_name, neighborhood, ward, geometry, percent, dollars, pop)
    
    # i tried to save everything to data files so make sure it works when u run
    saveRDS(data, file = here::here("data-files", "data"))
    saveRDS(block_long, file = here::here("data-files", "block_long"))
    saveRDS(dc_parks_overlay, file = here::here("data-files", "dc_parks_overlay"))
    saveRDS(air_quality_by_sites_sf, file = here::here("data-files", "air_quality_by_sites_sf"))
    saveRDS(elascores_geom, file = here::here("data-files", "elascores_geom"))
    saveRDS(mathscores_geom, file = here::here("data-files", "mathscores_geom"))
    saveRDS(econdis_geom, file = here::here("data-files", "econdis_geom"))
    saveRDS(schools_clustering_cleaned_ind, file = here::here("data-files", "schools_clustering_cleaned_ind"))
    }
  
  # merging any block data added in future into "block_long" dataset
  if (file.exists(here::here("data-files", "new_block_data"))) {
    new_block_data <- readRDS(here::here("data-files", "new_block_data"))
    block_long <- rbind(block_long, new_block_data)
  }
  
  # merging any tract data added in future into "data" dataset
  if (file.exists(here::here("data-files", "new_tract_data"))) {
    new_tract_data <- readRDS(here::here("data-files", "new_tract_data"))
    data <- rbind(data, new_tract_data)
  }
  
  if (file.exists(here::here("data-files", "new_school_data"))) {
    
    new_school_data <- readRDS(here::here("data-files", "new_school_data"))
    
    # adding dollars = FALSE column and removing tract column for the purpose of merging with "data"
    new_school_data2 <- new_school_data |>
      mutate(dollars = FALSE) |>
      select(!c(tract, SCHOOL_ID))
    
    # rbinding "new_school_data2" with "data" to consolidate all school data in one place
    data <- rbind(data, new_school_data2)
  }
  
  pts <- st_as_sf(schools_clustering_cleaned_ind)
  
  # 2.2.16 School Indicator Data (attendance + pre-k CLASS scores) ====
  
  # tract polygons w neighborhood and ward
  tract_areas <- data |>
    filter(variable == "Poverty Rate (%)") |>
    select(neighborhood, ward, short_name, pop, land_area) |>
    rename(tract = short_name)
  
  
  school_indicators <- bind_rows(
    # read as character bc some scores have n<10 in them
    read.csv(here::here("data-files", "abs_data_demograph.csv"), colClasses = "character"),
    read.csv(here::here("data-files", "CLASS_metrics.csv"), colClasses = "character")
    
  ) |>
    filter(Student.Group == "All Report Card Students") |>
    mutate(
      variable = recode(Metric,
                        "Chronic Absenteeism" = "Chronic Absenteeism Rates by School",
                        "Pre-K Chronic Absenteeism" = "Pre-K Chronic Absenteeism Rate",
                        "Attendance Growth" = "Attendance Growth Rate",
                        "CLASS - Pre-K Classroom Organization" = "CLASS Metric - Pre-K Classroom Organization",
                        "CLASS - Pre-K Emotional Support" = "CLASS Metric - Pre-K Emotional Support",
                        "CLASS - Pre-K Instructional Support" = "CLASS Metric - Pre-K Instructional Support"
      ),
      # n<10 making NA
      estimate = clean_score(Metric.Score),
      SCHOOL_ID = as.integer(School.Code),
      short_name = School.Name
    ) |>
    filter(!is.na(estimate)) |>
    select(variable, estimate, short_name, SCHOOL_ID) |>
    inner_join(school_locations, by = "SCHOOL_ID") |>
    st_as_sf() |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = variable %in% c("Overall Chronic Absenteeism Rate", "Pre-K Chronic Absenteeism Rate")) |>
    select(variable, estimate, short_name, SCHOOL_ID, neighborhood, tract, percent, geometry)
  
  
  school_geom_indicators <- rbind(
    prep_geom(elascores_geom,  "School Code", "3rd Grade ELA Scores"),
    prep_geom(mathscores_geom, "School Code", "8th Grade Algebra Scores"),
    prep_geom(econdis_geom,    "SCHOOL_ID",   "Student Economic Disadvantage")
  ) |>
    left_join(school_names, by = "SCHOOL_ID") |>
    mutate(short_name = coalesce(short_name, paste("School", SCHOOL_ID))) |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = TRUE) |>
    select(variable, estimate, short_name, SCHOOL_ID, neighborhood, tract, percent, geometry) 
  
  
  
  
  school_indicators <- rbind(school_indicators, school_geom_indicators)
  
  school_indicators <- school_indicators |>
    st_join(wards_projected, join = st_within)
  
  # grad + postsec
  school_grad <- read.csv(here::here("data-files", "graduation_college_enrollment.csv"), colClasses = "character") |>
    filter(
      Student.Group == "All Report Card Students",
      Metric %in% c(
        "Four-Year Graduation Rate",
        "Five-Year Graduation Rate",
        "6-Month Postsecondary Enrollment (2023-24 Graduates)",
        "12-Month Postsecondary Enrollment (2022-23 Graduates)"
      )
    ) |>
    mutate(
      variable = Metric,
      estimate = clean_score(Metric.Score),
      SCHOOL_ID = as.integer(School.Code),
      short_name = School.Name
    ) |>
    filter(!is.na(estimate)) |>
    select(variable, estimate, short_name, SCHOOL_ID) |>
    inner_join(school_locations, by = "SCHOOL_ID") |>
    st_as_sf() |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = TRUE) |>
    select(variable, estimate, short_name, SCHOOL_ID, neighborhood, tract, percent, geometry) |>
    st_join(wards_projected, join = st_within)
  
  
  # in boundary
  school_inb <- read.csv(here::here("data-files", "dcps_in_boundary.csv"), colClasses = "character") |>
    mutate(
      variable = "Percent In-Boundary Students",
      estimate = as.numeric(pct_in_boundary),
      SCHOOL_ID = as.integer(school_code)
    ) |>
    filter(!is.na(estimate)) |>
    left_join(school_names, by = "SCHOOL_ID") |>
    mutate(short_name = coalesce(short_name, school_name)) |>
    select(variable, estimate, short_name, SCHOOL_ID) |>
    inner_join(school_locations, by = "SCHOOL_ID") |>
    st_as_sf() |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = TRUE) |>
    select(variable, estimate, short_name, SCHOOL_ID, neighborhood, tract, percent, geometry) |>
    st_join(wards_projected, join = st_within)
  
  
  # scatter + map tabs
  school_all <- rbind(school_indicators, school_grad, school_inb)
  
  if (file.exists(here::here("data-files", "new_school_data"))) {
    
    # merging any school data added in future into "school_all" dataset
    
    new_school_data <- readRDS(here::here("data-files", "new_school_data"))
    # rbinding new_school_data with school_all after removing unneeded columns from new_school_data
    new_school_data1 <- new_school_data |>
      select(!c(pop, land_area))
    
    school_all <- rbind(school_all, new_school_data1)
  }
  
  # school scatter data
  school_scatter <- school_all |>
    st_drop_geometry() |>
    select(short_name, variable, estimate) |>
    pivot_wider(names_from = variable, values_from = estimate, values_fn = mean)
  
  # sector + grade band for scatter shapes
  sector_lookup <- read.csv(here::here("data-files", "sectors_data.csv")) |>
    filter(School.Year == "SY25-26") |>
    transmute(SCHOOL_ID = School.Code, school_sector = School.Sector) |>
    distinct(SCHOOL_ID, .keep_all = TRUE)
  
  band_lookup <- read.csv(here::here("data-files", "grade_bands.csv")) |>
    filter(School.year == "SY26-27") |>
    transmute(SCHOOL_ID = School.code, grade_band = Grade.range) |>
    distinct(SCHOOL_ID, .keep_all = TRUE)
  
  school_groups <- school_all |>
    st_drop_geometry() |>
    distinct(short_name, SCHOOL_ID) |>
    distinct(short_name, .keep_all = TRUE) |>
    left_join(sector_lookup, by = "SCHOOL_ID") |>
    left_join(band_lookup, by = "SCHOOL_ID")
  
  # school points
  school_points <- school_all |>
    select(short_name, neighborhood, tract, ward) |>
    distinct(short_name, .keep_all = TRUE)
  
  
  
  
  # 2.3 Variables for indicator Drop down ----
  # dropdown shows list of area type
  # filters to only that area type
  area_choices <- list(
    "Citywide"      = "Citywide",
    "Wards"         = sort(unique(na.omit(data$ward))),
    "Neighborhoods" = sort(unique(na.omit(data$neighborhood)))
  )
  
  school_points <- school_points |>
    # adding ID for use in selecting points on map
    mutate(id = 1:nrow(school_points))
  
  return(list(
    data = data, 
    block_long = block_long, 
    dc_parks_overlay = dc_parks_overlay,
    air_quality_by_sites_sf = air_quality_by_sites_sf,
    elascores_geom = elascores_geom,
    mathscores_geom = mathscores_geom,
    pts = pts,
    tract_areas = tract_areas,
    wards_projected = wards_projected,
    school_indicators = school_indicators,
    school_all = school_all,
    school_scatter = school_scatter,
    school_points = school_points,
    area_choices = area_choices,
    school_groups = school_groups,
    wards_projected = wards_projected
    )
  )
}



  
  
  # 3.1 UI for Shiny App ----
  
  # For each shiny app, need to make a ui and a server.
  # The ui tells you how to set up the page. divided in half by map1 and map2
  # *This is Alice*- I think that you can do the side by side in server but I did it in the ui part
  ui <- fluidPage(
    theme = dme_theme,
    # this fixes the HTML for the legend so the NA value part goes below the legend
    HTML(html_fix),
    titlePanel("Visualizing Educational and Upward Mobility Data in Washington D.C."),
    # list of tabs on top
    # 3.1.1 Landing Page ----
    tabsetPanel(
      id = "main_tabs",
      tabPanel(
        "Instruction Page",
        actionButton("load_data", "Load in the Newest Data"),
        textOutput("data_loading"),
        tags$p(""),
        tags$b("This dashboard can be used to explore the impact of educational factors on upward mobility across the District of Columbia. It includes aggregated disparate indicators into a unified structure across census tract, neighborhood, ward, and citywide scales. The project aims to
illustrate variations in opportunity and offers statistical analysis tools that can be used to
evaluate how targeted policy interventions can close gaps in opportunity, providing a localized
platform for public reporting, equitable resource allocation, and data-driven decision-making."),
        tags$p(""),
        fluidRow(uiOutput("tract_data"),
                 column(
                   width = 6,
                   tags$h3("Point Data:"),
                   uiOutput("point_data"),
                   tags$p(""),
                   tags$h3("Block Data:"),
                   uiOutput("block_data")
                 )
        )
        ),
      
      # 3.2.1 Side by Side Map Comparison 
      tabPanel(
        "Side by Side Map Comparison",
        
        # map control tabs - configure left Map vs. configure right Map
        bslib::navset_card_tab(
          full_screen = FALSE,
          title = "Map Controls",
          
          # configure left map
          nav_panel(
            title = "Configure Left Map",
            
            fluidRow(
              column(
                width = 12,
                wellPanel(
                  style = "border-width: 2px; border-color: black; background-color: #f8f9fa; padding: 12px; margin-bottom: 15px;",
                  tags$p("Select a geographic area below, then expand the categorized menus in the columns underneath to choose any indicator or outcome variable for the left map.", style = "color: #555; font-size: 13px; margin-bottom: 12px;"),
                  uiOutput("select4")
                )
              )
            ),
            
            fluidRow(
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("School-Level Data"),
                  uiOutput("school_buttons_left")
                )
              ),
              
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("Tract-Level Data"),
                  uiOutput("tract_vars_left")
                )
              )
            )
          ),
          
          # configure right map
          nav_panel(
            title = "Configure Right Map",
            
            fluidRow(
              column(
                width = 12,
                wellPanel(
                  style = "border-width: 2px; border-color: black; background-color: #f8f9fa; padding: 12px; margin-bottom: 15px;",
                  tags$p("Select a geographic area below, then expand the categorized menus in the columns underneath to choose any indicator or outcome variable for the right map.", style = "color: #555; font-size: 13px; margin-bottom: 12px;"),
                  uiOutput("select3")
                )
              )
            ),
            
            fluidRow(
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("School-Level Data"),
                  uiOutput("school_buttons_right")
                )
              ),
              
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("Tract-Level Data"),
                  uiOutput("tract_vars_right")
                )
              )
            )
          )
        ),
        
        # --- Bottom Section: Dual Maps and Outputs ---
        fluidRow(
          column(
            width = 6,
            leafletOutput("map_ind", height = "500px"),
            tableOutput("stats_ind"),
            plotOutput("hist_ind", height = "250px")
          ),
          column(
            width = 6,
            #checkboxInput("show_air_quality_out", "2024 Air Quality Monitoring Sites", value = FALSE),
            #checkboxInput("show_parks_out", "Parks and Recreation Locations", value = FALSE),
            leafletOutput("map_out", height = "500px"),
            textOutput("pct_out"),
            tableOutput("stats_out"),
            plotOutput("hist_out", height = "250px")
          )
        )
      ),


      # 3.1.3 Block DC Tab ----
      tabPanel(
        "Block Breakdown",
        tags$b("This page can be used to observe select variables by D.C. block."),
        fluidRow(
          column(
            width = 12,
            uiOutput("select1"),
            uiOutput("select2"),
            leafletOutput("map_block", height = "600px"),
            textOutput("pct_block"),
            tableOutput("stats_block"),
            plotOutput("hist_block", height = "250px")
          )
        )
      ),
      # 3.1.5 Mockup Scatterplot Tab ----
      # just for making scatterplots, not really for interpreting
      tabPanel(
        "Scatterplot Comparisons",
        # section 1 - tract stuff
        fluidRow(
          column(
            width = 8,
            h4("Section 1: Tract-Level Data Scatterplots")
          ),
          column(
            width = 4,
            actionButton("clear_selection", "Clear Tract Selection")
          )
        ),
        fluidRow(
          column(
            width = 4,
            uiOutput("select_tract_x")
          ),
          column(
            width = 4,
            uiOutput("select_tract_y")
            ),
          column(
            width = 4,
            selectInput("sc_tract_wards", "Select Tracts by Ward", choices = paste("Ward", 1:8), multiple = TRUE)
          )
        ),
        # scatter on left, map on right
        fluidRow(
          column(
            width = 6,
            plotly::plotlyOutput("sc_tract_plot", height = "450px")
          ),
          column(
            width = 6,
            leafletOutput("sc_tract_map", height = "450px")
          )
        ),
        # section 2 - schools
        fluidRow(
          column(
            width = 8,
            h4("Section 2: School-Level Scatterplots (Point Data)"),
          ),
          column(
            width = 4,
            actionButton("clear_school_selection", "Clear School Selection")
          )
        ),
        uiOutput("school_row"),
        # shape boxes
        fluidRow(
          column(
            width = 4,
            checkboxInput("sc_shape_sector", "Shapes by School Sector", value = FALSE)
          ),
          column(
            width = 4,
            checkboxInput("sc_shape_band", "Shapes by Grade Band", value = FALSE)
          )
        ),
        # school scatter + map
        fluidRow(
          column(
            width = 6,
            plotly::plotlyOutput("sc_school_plot", height = "450px")
          ),
          column(
            width = 6,
            leafletOutput("sc_school_map", height = "450px")
          )
        ),
        # section 3 - scatterplot matrices
        p("Scatterplot matrices show the pairwise relationships across multiple numeric relationships at once. It's a grid with every two-variable scatterplot so people can look at patterns between relationships that they see. It matters for our project because it can allow the district to look for outliers, multi-collinearilty, skews, clusters, and the general patterns and correlations they see between multiple variables at once."),
        h4("Scatterplot Matrices by Tract"),
        radioButtons("spm_tract_n", "Select the number of variables to compare", choices = c("3 Variables" = 3, "4 Variables" = 4), selected = character(0), inline = TRUE),
        conditionalPanel(
          "input.spm_tract_n",
          uiOutput("tract_row"),
          plotly::plotlyOutput("spm_tract_plot", height = "650px")
        ),
        h4("Scatterplot Matrices by School"),
        radioButtons("spm_school_n", "Select the number of variables to compare", choices = c("3 Variables" = 3, "4 Variables" = 4), selected = character(0), inline = TRUE),
        conditionalPanel(
          "input.spm_school_n",
          uiOutput("school_scatter"),
          plotly::plotlyOutput("spm_school_plot", height = "650px")
        )
      ),
      # Adding Clustering Tab ----
      
      tabPanel(
        "Demographic Clustering",
        
        tabsetPanel(
          id = "wizard",
          type = "hidden",
          
          
          tabPanel("page_1",
                   h4("Guided School Clustering Walkthrough"),
                   h5("Step 1: Visualizing School Clustering"),
                   fluidRow(
                     column(
                       width = 6,
                       selectInput("cluster_var", 
                                   "Cluster to Visualize",
                                   choices = cluster_var,
                                   selected = "All Clusters"
                       ))),
                   "Hierarchical clustering identified 4 demographic clusters in D.C. school-level data. Each of these clusters can be visualized on the map below. Using the", tags$i("Cluster to Visualize"), "dropdown, you can click on specific clusters to examine them more closely.",
                   br(),
                   uiOutput("cluster_details"),
                   leafletOutput("clusters_map", height = "450px"),
                   br(),
                   div(
                     style = "display: flex; justify-content: space-between; margin-top: 20px;",
                     span(),
                     actionButton("page_1_next", "Next")
                   )
                   
          ),
          
          
          
          tabPanel("page_2",
                   h4("Guided School Clustering Walkthrough"),
                   h5("Section 2: Summary Statistics by Cluster"),
                   fluidRow(
                     column(
                       width = 6,
                       selectInput("cluster_var", 
                                   "Cluster to Visualize",
                                   choices = cluster_var,
                                   selected = "All Clusters"
                       ))),
                   "Each cluster is distinct in its demographic makeup. Their summary statistics by fitted demographics and educational attainment can be observed below.",
                   br(),
                   uiOutput("cluster_details2"),
                   
                   fluidRow(
                     column(
                       width = 6,
                       h5("Demographic Characteristics"),
                       tableOutput("demographic_summary_rerun")
                     ),
                     column(
                       width = 6,
                       h5("School-Level Characteristics"),
                       tableOutput("school_summary")
                     ),
                     h5("Section 2.1: Cluster Makeup"),
                     tags$ul(
                       tags$li(tags$b(" Cluster 1:"), "Schools with comparatively diverse racial and ethnic populations, substantial Hispanic and English learner enrollment, and lower economic disdvantage than the other clusters."),
                       tags$li(tags$b(" Cluster 2:"), "Predominately Black/African-American student body with relatively high economic disadvantage, the highes disability enrollemnt, and the highest overage enrollment among clusters."),
                       tags$li(tags$b(" Cluster 3:"), "Predominately Black/African-American student body with high economic disadvantage, relatively low English learn enrollment, and lower disability and overage enrollment than cluster 2."),
                       tags$li(tags$b(" Cluster 4:"), "Schools with the highest percentage of Black/African-American enrollment, highest average of economic disadvanage, alongside comparatively low Hispanic, White, and English learner enrollment.")),
                     br(),
                     div(
                       style = "display: flex; justify-content: space-between; margin-top: 20px;",
                       actionButton("page_2_prev", "Prev"),
                       actionButton("page_2_next", "Next")
                     )
                     
                   ),
                   
                   
                   
          ),
          tabPanel("page_3",
                   h4("Guided School Clustering Walkthrough"),
                   h5(tags$b("Section 3: Deep Dive into Cluster 1")),
                   h6("Now, we are going to look more into each specific cluster, starting with Cluster 1."),
                   br(),
                   tags$b("Reminder:"), 
                   h6("These are schools with comparatively diverse racial and ethnic populations, substantial Hispanic and English learner enrollment, and lower economic disdvantage than the other clusters."),
                   br(),
                   fluidRow(
                     tags$b("Cluster 1's Educational Attainment Variable Summary"),
                     tableOutput("cluster1_schoolsummary")
                   ),
                   
                   
                   # I am following Alice's code for the other tab
                   
                   
                   fluidRow(
                     column(
                       width = 8,
                       h5(tags$b("Section 3.1: Individual School Performance")),
                       h6("Now, we can visualize individual schools across each educational attainment category. Select an educational attainment variable below and observe its fluctuations between different schools. You can click on individual schools on the map or graph to highlight its position on both.")
                       
                     ),
                     column(
                       width = 4,
                       actionButton("clear_school_selection_c1", "Clear School Selection")
                     )
                   ),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "Chronic Absenteeism Rates by School")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       plotly::plotlyOutput("cluster1_plot", height = "450px")
                     ),
                     column(
                       width = 6,
                       leafletOutput("cluster1_map", height = "450px")
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 8, 
                       h5(tags$b("Section 3.2: Outperforming Schools ")),
                       h6("We can see that specific schools are outperforming others with demographic likeness in terms of education attainment. To look closer and identify these schools, we want to map the schools with a greater score than the average for the cluster. Please select an educational attainment variable below to observe below."),
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "Chronic Absenteeism Rates by School")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       leafletOutput("cluster1_outperformance_map", height = "450px")
                     ),
                     column(
                       width = 6,
                       h6("Here are the schools that are outperforming:"),
                       DT::DTOutput("cluster1_outperformers")
                     )
                   ),
                   br(),
                   h5(tags$b("Section 3.3: Suggested Future Directions")),
                   h6("Below are schools that are outpeforming its demographic peers in 3 or more measures of education attainment. We suggest looking into the programs, policies, teaching, etc to see what is needed to help improve other schools with similar demographics."),
                   br(),
                   h6("Schools outperforming on 3 or more measures:"),
                   tableOutput("cluster1_mutlti_outperformers"),
                   
                   
                   
                   
                   
                   
                   div(
                     style = "display: flex; justify-content: space-between; margin-top: 20px;",
                     actionButton("page_3_prev", "Prev"),
                     actionButton("page_3_next", "Next")
                   )
                   
                   
                   
                   
          
          ),
          
          
          # page 4 ----
          
          tabPanel("page_4",
                   h4("Guided School Clustering Walkthrough"),
                   h5(tags$b("Section 4: Deep Dive into Cluster 2")),
                   h6("Let's look closer at Cluster 2."),
                   br(),
                   tags$b("Reminder:"), 
                   h6("These are schools with predominately Black/African-American student body with relatively high economic disadvantage, the highes disability enrollemnt, and the highest overage enrollment among clusters."),
                   br(),
                   fluidRow(
                     tags$b("Cluster 2's Educational Attainment Variable Summary"),
                     tableOutput("cluster2_schoolsummary")
                   ),
                   
                
                   fluidRow(
                     column(
                       width = 8,
                       h5(tags$b("Section 4.1: Individual School Performance")),
                       h6("Now, we can visualize individual schools across each educational attainment category. Select an educational attainment variable below and observe its fluctuations between different schools. You can click on individual schools on the map or graph to highlight its position on both.")
                       
                     ),
                     column(
                       width = 4,
                       actionButton("clear_school_selection_c2", "Clear School Selection")
                     )
                   ),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c2", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "CLASS PreK Classroom Organization")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       plotly::plotlyOutput("cluster2_plot", height = "450px")
                     ),
                     column(
                       width = 6,
                       leafletOutput("cluster2_map", height = "450px")
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 8, 
                       h5(tags$b("Section 4.2: Outperforming Schools ")),
                       h6("We can see that specific schools are outperforming others with demographic likeness in terms of education attainment. To look closer and identify these schools, we want to map the schools with a greater score than the average for the cluster. Please select an educational attainment variable below to observe below."),
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c2", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "Chronic Absenteeism Rates by School")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       leafletOutput("cluster2_outperformance_map", height = "450px")
                     ),
                     column(
                       width = 6,
                       h6("Here are the schools that are outperforming:"),
                       DT::DTOutput("cluster2_outperformers")
                     )
                   ),
                   br(),
                   h5(tags$b("Section 4.3: Suggested Future Directions")),
                   h6("Below are schools that are outpeforming its demographic peers in 3 or more measures of education attainment. We suggest looking into the programs, policies, teaching, etc to see what is needed to help improve other schools with similar demographics."),
                   br(),
                   h6("Schools outperforming on 3 or more measures:"),
                   tableOutput("cluster2_mutlti_outperformers"),
                   
                   
                   div(
                     style = "display: flex; justify-content: space-between; margin-top: 20px;",
                     actionButton("page_4_prev", "Prev"),
                     actionButton("page_4_next", "Next")
                   )
     
          ),
          # page 5 ----
          
          
          
          tabPanel("page_5",
                   h4("Guided School Clustering Walkthrough"),
                   h5(tags$b("Section 5: Deep Dive into Cluster 3")),
                   h6("Let's look closer at Cluster 3."),
                   br(),
                   tags$b("Reminder:"), 
                   h6("These are schools with predominately Black/African-American student body with high economic disadvantage, relatively low English learn enrollment, and lower disability and overage enrollment than cluster 2."),
                   br(),
                   fluidRow(
                     tags$b("Cluster 3's Educational Attainment Variable Summary"),
                     tableOutput("cluster3_schoolsummary")
                   ),
                   
                   
                   fluidRow(
                     column(
                       width = 8,
                       h5(tags$b("Section 5.1: Individual School Performance")),
                       h6("Now, we can visualize individual schools across each educational attainment category. Select an educational attainment variable below and observe its fluctuations between different schools. You can click on individual schools on the map or graph to highlight its position on both.")
                       
                     ),
                     column(
                       width = 4,
                       actionButton("clear_school_selection_c3", "Clear School Selection")
                     )
                   ),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c3", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "CLASS...Pre.K.Classroom.Organization")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       plotly::plotlyOutput("cluster3_plot", height = "450px")
                     ),
                     column(
                       width = 6,
                       leafletOutput("cluster3_map", height = "450px")
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 8, 
                       h5(tags$b("Section 5.2: Outperforming Schools ")),
                       h6("We can see that specific schools are outperforming others with demographic likeness in terms of education attainment. To look closer and identify these schools, we want to map the schools with a greater score than the average for the cluster. Please select an educational attainment variable below to observe below."),
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c3", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "CLASS...Pre.K.Classroom.Organization")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       leafletOutput("cluster3_outperformance_map", height = "450px")
                     ),
                     column(
                       width = 6,
                       h6("Here are the schools that are outperforming:"),
                       DT::DTOutput("cluster3_outperformers")
                     )
                   ),
                   br(),
                   h5(tags$b("Section 5.3: Suggested Future Directions")),
                   h6("Below are schools that are outpeforming its demographic peers in 3 or more measures of education attainment. We suggest looking into the programs, policies, teaching, etc to see what is needed to help improve other schools with similar demographics."),
                   br(),
                   h6("Schools outperforming on 3 or more measures:"),
                   tableOutput("cluster3_mutlti_outperformers"),
                   
                   
                   div(
                     style = "display: flex; justify-content: space-between; margin-top: 20px;",
                     actionButton("page_5_prev", "Prev"),
                     actionButton("page_5_next", "Next")
                   )
                   
          ),
          
          # page 6 ----
          
          tabPanel("page_6",
                   h4("Guided School Clustering Walkthrough"),
                   h5(tags$b("Section 6: Deep Dive into Cluster 4")),
                   h6("Let's look closer at Cluster 4."),
                   br(),
                   tags$b("Reminder:"), 
                   h6("These are schools with the highest percentage of Black/African-American enrollment, highest average of economic disadvanage, alongside comparatively low Hispanic, White, and English learner enrollment."),
                   br(),
                   fluidRow(
                     tags$b("Cluster 4's Educational Attainment Variable Summary"),
                     tableOutput("cluster4_schoolsummary")
                   ),
                   
                   
                   fluidRow(
                     column(
                       width = 8,
                       h5(tags$b("Section 6.1: Individual School Performance")),
                       h6("Now, we can visualize individual schools across each educational attainment category. Select an educational attainment variable below and observe its fluctuations between different schools. You can click on individual schools on the map or graph to highlight its position on both.")
                       
                     ),
                     column(
                       width = 4,
                       actionButton("clear_school_selection_c4", "Clear School Selection")
                     )
                   ),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c4", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "Chronic Absenteeism Rates by School")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       plotly::plotlyOutput("cluster4_plot", height = "450px")
                     ),
                     column(
                       width = 6,
                       leafletOutput("cluster4_map", height = "450px")
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 8, 
                       h5(tags$b("Section 6.2: Outperforming Schools ")),
                       h6("We can see that specific schools are outperforming others with demographic likeness in terms of education attainment. To look closer and identify these schools, we want to map the schools with a greater score than the average for the cluster. Please select an educational attainment variable below to observe below."),
                     )
                   ),
                   br(),
                   fluidRow(
                     column(
                       width = 4,
                       selectInput("clustering_school_y_c4", label = "Educational Attainment Variable:", choices = school_var_clustering, selected = "Chronic Absenteeism Rates by School")
                       
                     )
                   ),
                   fluidRow(
                     column(
                       width = 6,
                       leafletOutput("cluster4_outperformance_map", height = "450px")
                     ),
                     column(
                       width = 6,
                       h6("Here are the schools that are outperforming:"),
                       DT::DTOutput("cluster4_outperformers")
                     )
                   ),
                   br(),
                   h5(tags$b("Section 6.3: Suggested Future Directions")),
                   h6("Below are schools that are outpeforming its demographic peers in 3 or more measures of education attainment. We suggest looking into the programs, policies, teaching, etc to see what is needed to help improve other schools with similar demographics."),
                   br(),
                   h6("Schools outperforming on 3 or more measures:"),
                   tableOutput("cluster4_mutlti_outperformers"),
                   
                   
                   div(
                     style = "display: flex; justify-content: space-between; margin-top: 20px;",
                     actionButton("page_6_prev", "Prev")
                   )
          )    )
          ),

      tabPanel("Next Steps",
               wellPanel(
                 style = "border-width: 3px; border-color: #be1e2e; background-color: white; margin-bottom: 20px;",      
      tags$b("As next steps, we recommend the following:"),
        tags$ul(
          tags$li("Speaking with faculty, students, and parents involved in the outperforming schools listed in the", tags$i("Demographic Clustering"), "tab to determine potential policies and practices they employ which could lead to their unusually positive academic outcomes compared to their demographic peers. Such policies and practices could then be implemented in demographic peer schools to potentially bolster their educational achievement."),
          tags$li("To import additional school-level or Census tract-level data for display in the", tags$i("Side by Side Map Comparison"), "and", tags$i("Scatterplot Comparisons"), "tabs, additional point data for display in the", tags$i("Side by Side Map Comparison"), "tab, or additional Census block-level data for display in the", tags$i("Block/Neighborhood/School Breakdown"), "tab, use the corresponding file input button below."),
        tags$li("To import a more new year of clustering data for display in a new", tags$i("Updated Clustering"), "tab which will appear upon submission of a valid dataset, use the corresponding file input button below.")
      )
               ),
      wellPanel(
        style = "border-width: 3px; border-color: #0a2c39; background-color: white; margin-bottom: 20px;",
      fileInput("new_tract_data", tags$b("Upload new tract data here"), accept = ".csv"),
      uiOutput("tract_error"),
      "Please note: tract data must be in CSV format and must contain columns entitled `variable` (the variable name), `estimate` (the value associated with the variable), `short_name` (the name of the Census tract, formatted like \"Census Tract 1.01\"), `percent` (a boolean value indicating whether or not `estimate` is a percentage), and `dollars` (a boolean value indicating whether or not `estimate` is in dollars)."
      ),
      wellPanel(
        style = "border-width: 3px; border-color: #0a2c39; background-color: white; margin-bottom: 20px;",
      fileInput("new_school_data", tags$b("Upload new school data here"), accept = ".csv"),
      uiOutput("school_error"),
      "Please note: school data must be in CSV format and must contain columns entitled `variable` (the variable name), `estimate` (the value associated with the variable), `school_code` (the DCPS school ID), and `percent` (a boolean value indicating whether or not `estimate` is a percentage)."
      ),
      wellPanel(
        style = "border-width: 3px; border-color: #0a2c39; background-color: white; margin-bottom: 20px;",
      fileInput("new_point_data", tags$b("Upload new point data here"), accept = ".csv"),
      uiOutput("point_error"),
      "Please note: point data must be in CSV format and must contain columns entitled `variable` (the variable name, like \"Air Quality\"; this should be the same across all rows, unless you are uploading data for multiple variables at once), `estimate` (the value associated with the variable for each location), `short_name` (the name of the location), `latitude` (the latitude coordinate in WGS 84), and `longitude` (the longitude coordinate in WGS 84)."
      ),
      wellPanel(
        style = "border-width: 3px; border-color: #0a2c39; background-color: white; margin-bottom: 20px;",
      fileInput("new_block_data", tags$b("Upload new block data here"), accept = ".csv"),
      uiOutput("block_error"),
      "Please note: block data must be in CSV format and must contain columns entitled `variable` (the variable name), `estimate` (the value associated with the variable), `short_name` (the name of the Census block, formatted like \"Block 110010015004006\"), `percent` (a boolean value indicating whether or not `estimate` is a percentage), and `dollars` (a boolean value indicating whether or not `estimate` is in dollars)."
      ),
      wellPanel(
        style = "border-width: 3px; border-color: #0a2c39; background-color: white",
      fileInput("new_clustering_data", tags$b("Here, upload a new year of school data to run cluster analysis on"), accept = ".csv"),
      uiOutput("clustering_error"),
      "Please note: new clustering data must be in CSV format and must contain columns entitled `school_code` (the DCPS school ID), `variable` (the name of the variable), and `estimate` (the percent value associated with the variable). The `variable` column must include all of the following variables.",
      HTML(paste0("<ul>", paste0("<li>", updated_clustering_vars, "</li>", collapse = ""), "</ul>"))
      )
    ))
    )
  
  
  # reactive function, will continue changes
  # since its reactive, will call back
  # runs filter function, updates dataset
  
  
  # 4.1 Server Function ----
  server <- function(input, output, session) {
    
    # setting a reactive value where data reloads when a button is pressed
    listed_data <- reactive({
      if (input$load_data > 0) {
        data_return <- load(new_data = TRUE)
      } else {
        data_return <- load(new_data = FALSE)
      }
      return(data_return)
      
    }) |>
      bindEvent(input$load_data, ignoreNULL = FALSE)
    
    # adding new tract data to existing datasets when applicable
    observe({
      
      if (!is.null(input$new_tract_data)) {
      
      new_data_path <- input$new_tract_data
      
      req(input$new_tract_data)
      
      new_tract_data <- read.csv(new_data_path$datapath)
      
        # rendering text if incorrect tract input is provided
        output$tract_error <- renderUI({
          
            if ((!("variable" %in% colnames(new_tract_data))) | (!("estimate" %in% colnames(new_tract_data))) | (!("short_name" %in% colnames(new_tract_data))) | (!("percent" %in% colnames(new_tract_data))) | (!("dollars" %in% colnames(new_tract_data)))) {
              
              error_tract <- HTML("<b style=\"color: red;\">This input is not valid. Ensure that column names match those outlined below.</b><br>")
              return(error_tract)
            } else if (!is.logical(new_tract_data$percent) | !is.logical(new_tract_data$dollars)) {
              
              error_tract <- HTML("<b style=\"color: red;\">This input is not valid. Ensure that the `percent` and `dollars` columns contain boolean (i.e. TRUE/FALSE) values only.</b><br>")
              return(error_tract)
              } else if (FALSE %in% (new_tract_data$short_name %in% readRDS(here::here("data-files", "tracts_all"))$short_name)) {
              
              error_tract <- HTML("<b style=\"color: red;\">Not all tract names in `short_name` are valid. Ensure you follow the naming format described above, and only use tracts within D.C.</b><br>")
              return(error_tract)
              } else {
                
                error_tract <- HTML("<b style=\"color: green;\">This input is valid and has been integrated into the existing data. If the uploaded data do not become viewable in other tabs right away, reload the webpage.</b><br>")
                return(error_tract)
        
        tracts_all <- readRDS(here::here("data-files", "tracts_all"))
        
        # ensuring that variable formatting is correct
        new_tract_data <- new_tract_data |>
          mutate(estimate = as.numeric(estimate))
        
        new_tract_data <- right_join(tracts_all, new_tract_data)
        
        if (file.exists(here::here("data-files", "new_tract_data"))) {
          new_tract_data <- rbind(readRDS(here::here("data-files", "new_tract_data")), new_tract_data)
        }
        
        saveRDS(new_tract_data, here::here("data-files", "new_tract_data"))
        }
      })
      }
      
      # editing introduction page when new data are added in
      output$tract_data <- renderUI({
        if (!file.exists(here::here("data-files", "new_tract_data"))) {
          column(
            width = 6,
            tags$h3("Tract-Level Data:"),
            wellPanel(
              style = "border-width: 2px; border-color: black; background-color: white",
              tags$b("American Community Survey, Open Data D.C., & D.C. Board of Elections:"),
              tags$p(""),
              wellPanel(
                style = "border-width: 3px; border-color: #194d4d; background-color: white",
                tags$b("Open Data DC"),
                tags$ul(
                  tags$li("Affordable Housing Units Constructed Since 2015 Per Capita"),
                  tags$li("Land Use Diversity Score (0-1)"),
                  tags$li("Percent Positive Land Uses"),
                  tags$li("Parks Per Capita"),
                  tags$li("Child Development Centers Per Capita"),
                  tags$li("Transit Stops Per Capita"),
                  
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #0a3308; background-color: white",
                tags$b("American Community Survey (ACS)"),
                tags$ul(
                  tags$li("Percent Foreign-Born"),
                  tags$li("Percent Black/African American"),
                  tags$li("Percent Hispanic/Latino (Regardless of Race)"),
                  tags$li("Percent White (Non-Hispanic)"),
                  tags$li("Percent Asian"),
                  tags$li("Percent All Other Race"),
                  tags$li("Poverty Rate (%)"),
                  tags$li("Median Household Income"),
                  tags$li("Median Rent"),
                  tags$li("Nursery School and Preschool Enrollment"),
                  tags$li("Kindergarten Enrollment"),
                  tags$li("Employment Rate Age 20-24"),
                  tags$li("Employment Rate Age 25-29"),
                  tags$li("High School Graduation Percentage"),
                  tags$li("Bachelor's or Higher Percentage")
                  
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #401155; background-color: white",
                tags$b("Built Environment Indicators (ACS)"),
                tags$p(""),
                tags$i("Access to School"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk to School"),
                  tags$li("Percent Tract Within 15-Minute Walk to Modernized School"),
                  tags$li("Percent Tract Within 2-Minute Walk of School Crossing Guard"),
                  tags$li("Percent Tract Along Safe Route to School")
                ),
                tags$i("Parks & Recreation Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk to Playground"),
                  tags$li("Percent Tract Within 15-Minute Walk of Recreation Center"),
                  tags$li("Percent Tract Within 10-Minute Walk of Park"),
                  tags$li("Percent Tract Within ¼ Mile of Trail")
                ),
                tags$i("Safety & Wellness"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Health Care Facility"),
                  tags$li("Percent Tract Within 15-Minute Walk of Mental Health Provider"),
                  tags$li("Percent Tract Within 15-Minute Walk of Police Department"),
                  tags$li("Percent Tract Within 15-Minute Walk of Fire Station"),
                  tags$li("Percent Tract Within 250 Feet of High Injury Network Corridor"),
                  tags$li("Percent Tract Within 15-Minute Walk of Liquor Store"),
                ),
                tags$i("Access to Transit"),
                tags$ul(
                  tags$li("Percent Tract Within 2-Minute Walk of Bus Stop"),
                  tags$li("Percent Tract Within 15-Minute Walk of Metro Station"),
                  tags$li("Percent Tract Within 5-Minute Walk of Capital Bikeshare Location"),
                  tags$li("Percent Street Area With Bike Lanes"),
                  tags$li("Percent Households With Work Commute Under 45 Mins")
                ),
                tags$i("Public Safety & Tract Infrastructure"),
                tags$ul(
                  tags$li("Percent Buildings of Good Quality"),
                  tags$li("Percent Homes Built Since 1970"),
                  tags$li("Percent 311 Calls Made for Sidewalk Repair"),
                  tags$li("Percent Tract Within 2-Minute Walk of Vacant or Blighted House"),
                  tags$li("Percent Tract Within 2-Minute Walk of Vacant Lot"),
                  tags$li("Percent Sidewalks Within 30 Feet of Streetlight"),
                  tags$li("Percent Tracts Alleys and Parking Lots")
                ),
                tags$i("Digital Access & Educational Resources"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Library"),
                  tags$li("Percent Tract Within 15-Minute Walk of Wireless Hotspot"),
                  tags$li("Percent Households With Broadband Internet")
                ),
                tags$i("Economic & Financial Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Banking Institution"),
                  tags$li("Percent Tract Within 15-Minute Walk of Cash Checking Institution"),
                  tags$li("Percent Housing Units Affordable")
                ),
                tags$i("Food Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Farmers Market"),
                  tags$li("Percent Tract Within 5-Minute Walk of Restaurant"),
                  tags$li("Percent Tract Within 15-Minute Walk of Grocery Store"),
                  tags$li("Percent Tract in Low Food Access Area"),
                  tags$li("Percent Tract Within 15-Minute Walk of Healthy Corner Store"),
                ),
                tags$i("Climate Resilience"),
                tags$ul(
                  tags$li("Percent Tract With Tree Canopy"),
                  tags$li("Percent Tract Within Floodplain")
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #7a4b00; background-color: white",
                tags$b("DC Board of Elections"),
                tags$ul(
                  tags$li("2024 Voter Turnout (%)"),
                  
                )
              )
            )
          )
        } else {
          column(
            width = 6,
            tags$h3("Tract-Level Data:"),
            wellPanel(
              style = "border-width: 2px; border-color: black; background-color: white",
              tags$b("American Community Survey, Open Data D.C., & D.C. Board of Elections:"),
              tags$p(""),
              wellPanel(
                style = "border-width: 3px; border-color: #194d4d; background-color: white",
                tags$b("Open Data DC"),
                tags$ul(
                  tags$li("Affordable Housing Units Constructed Since 2015 Per Capita"),
                  tags$li("Land Use Diversity Score (0-1)"),
                  tags$li("Percent Positive Land Uses"),
                  tags$li("Parks Per Capita"),
                  tags$li("Child Development Centers Per Capita"),
                  tags$li("Transit Stops Per Capita"),
                  
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #0a3308; background-color: white",
                tags$b("American Community Survey (ACS)"),
                tags$ul(
                  tags$li("Percent Foreign-Born"),
                  tags$li("Percent Black/African American"),
                  tags$li("Percent Hispanic/Latino (Regardless of Race)"),
                  tags$li("Percent White (Non-Hispanic)"),
                  tags$li("Percent Asian"),
                  tags$li("Percent All Other Race"),
                  tags$li("Poverty Rate (%)"),
                  tags$li("Median Household Income"),
                  tags$li("Median Rent"),
                  tags$li("Nursery School and Preschool Enrollment"),
                  tags$li("Kindergarten Enrollment"),
                  tags$li("Employment Rate Age 20-24"),
                  tags$li("Employment Rate Age 25-29"),
                  tags$li("High School Graduation Percentage"),
                  tags$li("Bachelor's or Higher Percentage")
                  
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #401155; background-color: white",
                tags$b("Built Environment Indicators (ACS)"),
                tags$p(""),
                tags$i("Access to School"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk to School"),
                  tags$li("Percent Tract Within 15-Minute Walk to Modernized School"),
                  tags$li("Percent Tract Within 2-Minute Walk of School Crossing Guard"),
                  tags$li("Percent Tract Along Safe Route to School")
                ),
                tags$i("Parks & Recreation Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk to Playground"),
                  tags$li("Percent Tract Within 15-Minute Walk of Recreation Center"),
                  tags$li("Percent Tract Within 10-Minute Walk of Park"),
                  tags$li("Percent Tract Within ¼ Mile of Trail")
                ),
                tags$i("Safety & Wellness"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Health Care Facility"),
                  tags$li("Percent Tract Within 15-Minute Walk of Mental Health Provider"),
                  tags$li("Percent Tract Within 15-Minute Walk of Police Department"),
                  tags$li("Percent Tract Within 15-Minute Walk of Fire Station"),
                  tags$li("Percent Tract Within 250 Feet of High Injury Network Corridor"),
                  tags$li("Percent Tract Within 15-Minute Walk of Liquor Store"),
                ),
                tags$i("Access to Transit"),
                tags$ul(
                  tags$li("Percent Tract Within 2-Minute Walk of Bus Stop"),
                  tags$li("Percent Tract Within 15-Minute Walk of Metro Station"),
                  tags$li("Percent Tract Within 5-Minute Walk of Capital Bikeshare Location"),
                  tags$li("Percent Street Area With Bike Lanes"),
                  tags$li("Percent Households With Work Commute Under 45 Mins")
                ),
                tags$i("Public Safety & Tract Infrastructure"),
                tags$ul(
                  tags$li("Percent Buildings of Good Quality"),
                  tags$li("Percent Homes Built Since 1970"),
                  tags$li("Percent 311 Calls Made for Sidewalk Repair"),
                  tags$li("Percent Tract Within 2-Minute Walk of Vacant or Blighted House"),
                  tags$li("Percent Tract Within 2-Minute Walk of Vacant Lot"),
                  tags$li("Percent Sidewalks Within 30 Feet of Streetlight"),
                  tags$li("Percent Tracts Alleys and Parking Lots")
                ),
                tags$i("Digital Access & Educational Resources"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Library"),
                  tags$li("Percent Tract Within 15-Minute Walk of Wireless Hotspot"),
                  tags$li("Percent Households With Broadband Internet")
                ),
                tags$i("Economic & Financial Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Banking Institution"),
                  tags$li("Percent Tract Within 15-Minute Walk of Cash Checking Institution"),
                  tags$li("Percent Housing Units Affordable")
                ),
                tags$i("Food Access"),
                tags$ul(
                  tags$li("Percent Tract Within 15-Minute Walk of Farmers Market"),
                  tags$li("Percent Tract Within 5-Minute Walk of Restaurant"),
                  tags$li("Percent Tract Within 15-Minute Walk of Grocery Store"),
                  tags$li("Percent Tract in Low Food Access Area"),
                  tags$li("Percent Tract Within 15-Minute Walk of Healthy Corner Store"),
                ),
                tags$i("Climate Resilience"),
                tags$ul(
                  tags$li("Percent Tract With Tree Canopy"),
                  tags$li("Percent Tract Within Floodplain")
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #7a4b00; background-color: white",
                tags$b("DC Board of Elections"),
                tags$ul(
                  tags$li("2024 Voter Turnout (%)"),
                  
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #CC0099; background-color: white",
                tags$b("Added Tract Variables"),
                HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_tract_data"))$variable), "</li>", collapse = ""), "</ul>"))
              )
            )
          )
      }
    })
      })|>
      bindEvent(input$new_tract_data, ignoreNULL = FALSE)
    
    # adding new block data to existing datasets when applicable
    observe({
      
      if (!is.null(input$new_block_data)) {
        
        new_data_path <- input$new_block_data
        
        req(input$new_block_data)
        
        new_block_data <- read.csv(new_data_path$datapath)
        
        # rendering text if incorrect block input is provided
        output$block_error <- renderUI({
          
          if ((!("variable" %in% colnames(new_block_data))) | (!("estimate" %in% colnames(new_block_data))) | (!("short_name" %in% colnames(new_block_data))) | (!("percent" %in% colnames(new_block_data))) | (!("dollars" %in% colnames(new_block_data)))) {
            return(HTML("<b style=\"color: red;\">This input is not valid. Ensure that column names match those outlined above.</b><br>"))
          } else if (!is.logical(new_block_data$percent) | !is.logical(new_block_data$dollars)) {
            return(HTML("<b style=\"color: red;\">This input is not valid. Ensure that the `percent` and `dollars` columns contain boolean (i.e. TRUE/FALSE) values only.</b><br>"))
          } else if (FALSE %in% (new_block_data$short_name %in% listed_data()$block_long$short_name)) {
            return(HTML("<b style=\"color: red;\">Not all block names in `short_name` are valid. Ensure you follow the naming format described above, and only use blocks within D.C.</b><br>"))
          } else {
            return(HTML("<b style=\"color: green;\">This input is valid and has been integrated into the existing data. If the uploaded data do not become viewable in other tabs right away, reload the webpage.</b><br>"))
          
          blocks_all <- listed_data()$block_long |>
            select(!c(variable, estimate)) |>
            distinct(short_name, .keep_all = TRUE)
          
          # ensuring that variable formatting is correct
          new_block_data <- new_block_data |>
            mutate(estimate = as.numeric(estimate))
          
          new_block_data <- right_join(blocks_all, new_block_data)
          
          if (file.exists(here::here("data-files", "new_block_data"))) {
            new_block_data <- rbind(readRDS(here::here("data-files", "new_block_data")), new_block_data)
          }
          
          saveRDS(new_block_data, here::here("data-files", "new_block_data"))
        }
        })
      }
      
      # editing introduction page when new data are added in
      output$block_data <- renderUI({
        if (file.exists(here::here("data-files", "new_block_data"))) {
          wellPanel(
            style = "border-width: 2px; border-color: black; background-color: white",
            wellPanel(
            style = "border-width: 2px; border-color: #7a4b00; background-color: white",
            tags$b("2020 Census Data"),
            tags$p(""),
            tags$ul(
              tags$li("Total Population"),
              tags$li("Percent White Alone"),
              tags$li("Percent Black Alone"),
              tags$li("Percent Asian Alone"),
              tags$li("Percent Renter Occupied"),
              tags$li("Percent Owner Occupied")
            )
          ),
          wellPanel(
            style = "border-width: 3px; border-color: #CC0099; background-color: white",
            tags$b("Added Block Variables"),
            HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_block_data"))$variable), "</li>", collapse = ""), "</ul>"))
          )
          )
        } else {
          wellPanel(
            style = "border-width: 2px; border-color: black; background-color: white",
            wellPanel(
              style = "border-width: 2px; border-color: #7a4b00; background-color: white",
              tags$b("2020 Census Data"),
              tags$p(""),
              tags$ul(
                tags$li("Total Population"),
                tags$li("Percent White Alone"),
                tags$li("Percent Black Alone"),
                tags$li("Percent Asian Alone"),
                tags$li("Percent Renter Occupied"),
                tags$li("Percent Owner Occupied")
              )
            )
          )
        }
      })
    })|>
      bindEvent(input$new_block_data, ignoreNULL = FALSE)
    
    
    # editing introduction page when new data are added in
    output$point_data <- renderUI({
      if ((!file.exists(here::here("data-files", "new_school_data"))) & (!file.exists(here::here("data-files", "new_point_data")))) {
        wellPanel(
          style = "border-width: 2px; border-color: black; background-color: white",
            tags$b("Office of the State Superintendent of Education:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 3px; border-color: #1d497d; background-color: white",
              tags$b("Attendance (D.C. School Level)"),
              tags$ul(
                tags$li("Chronic Absenteeism Rate"),
                tags$li("Pre-K Chronic Absenteeism Rate"),
                tags$li("Attendance Growth"),
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #c0504d; background-color: white",
              tags$b("Classroom Metrics (D.C. School Level)"),
              tags$ul(
                tags$li("CLASS Framework - Pre-K Classroom Organization"),
                tags$li("CLASS Framework - Pre-K Emotional Support"),
                tags$li("CLASS Framework - Pre-K Instructional Support"),
                tags$li("3rd Grade ELA Scores"),
                tags$li("8th Grade Math Scores"),
                tags$li("School Level Economic Disadvantage")
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #401155; background-color: white",
              tags$b("Grad and Postgrad Outcomes"),
              tags$ul(
                tags$li("Four-Year Graduation Rate"),
                tags$li("Five-Year Graduation Rate"),
                tags$li("6-Month Postsecondary Enrollment"),
                tags$li("12-Month Postsecondary Enrollment")
              )
            ),
          tags$b("Open Data D.C.:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 2px; border-color: #194d4d; background-color: white",
              tags$b("Point and Polygon Data"),
              tags$p(""),
              tags$ul(
                tags$li("2024 Air Quality Monitoring Sites"),
                tags$li("Parks and Recreation Locations")
              )
            ),
          tags$b("School Profiles DC:"),
            tags$ul(
              tags$li("Percent In-Boundary Students")
            )
          )
      } else if ((file.exists(here::here("data-files", "new_school_data"))) & (!file.exists(here::here("data-files", "new_point_data")))) {
        wellPanel(
            style = "border-width: 2px; border-color: black; background-color: white",
            tags$b("Office of the State Superintendent of Education:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 3px; border-color: #1d497d; background-color: white",
              tags$b("Attendance (D.C. School Level)"),
              tags$ul(
                tags$li("Chronic Absenteeism Rate"),
                tags$li("Pre-K Chronic Absenteeism Rate"),
                tags$li("Attendance Growth"),
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #c0504d; background-color: white",
              tags$b("Classroom Metrics (D.C. School Level)"),
              tags$ul(
                tags$li("CLASS Framework - Pre-K Classroom Organization"),
                tags$li("CLASS Framework - Pre-K Emotional Support"),
                tags$li("CLASS Framework - Pre-K Instructional Support"),
                tags$li("3rd Grade ELA Scores"),
                tags$li("8th Grade Math Scores"),
                tags$li("School Level Economic Disadvantage")
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #401155; background-color: white",
              tags$b("Grad and Postgrad Outcomes"),
              tags$ul(
                tags$li("Four-Year Graduation Rate"),
                tags$li("Five-Year Graduation Rate"),
                tags$li("6-Month Postsecondary Enrollment"),
                tags$li("12-Month Postsecondary Enrollment")
              )
            ),
          tags$b("Open Data D.C.:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 2px; border-color: #194d4d; background-color: white",
              tags$b("Point and Polygon Data"),
              tags$p(""),
              tags$ul(
                tags$li("2024 Air Quality Monitoring Sites"),
                tags$li("Parks and Recreation Locations")
              )
            ),
          tags$b("School Profiles DC:"),
            tags$ul(
              tags$li("Percent In-Boundary Students")
            ),
          tags$b("Added Variables:"),
          wellPanel(
            tags$b("D.C. School-Level Data"),
            style = "border-width: 3px; border-color: #CC0099; background-color: white",
            HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_school_data"))$variable), "</li>", collapse = ""), "</ul>"))
          )
        )
      } else if ((file.exists(here::here("data-files", "new_school_data"))) & (file.exists(here::here("data-files", "new_point_data")))) {
         wellPanel(
              style = "border-width: 2px; border-color: black; background-color: white",
              tags$b("Office of the State Superintendent of Education:"),
              tags$p(""),
              wellPanel(
                style = "border-width: 3px; border-color: #1d497d; background-color: white",
                tags$b("Attendance (D.C. School Level)"),
                tags$ul(
                  tags$li("Chronic Absenteeism Rate"),
                  tags$li("Pre-K Chronic Absenteeism Rate"),
                  tags$li("Attendance Growth"),
                )
              ),
              wellPanel(
                style = "border-width: 2px; border-color: #c0504d; background-color: white",
                tags$b("Classroom Metrics (D.C. School Level)"),
                tags$ul(
                  tags$li("CLASS Framework - Pre-K Classroom Organization"),
                  tags$li("CLASS Framework - Pre-K Emotional Support"),
                  tags$li("CLASS Framework - Pre-K Instructional Support"),
                  tags$li("3rd Grade ELA Scores"),
                  tags$li("8th Grade Math Scores"),
                  tags$li("School Level Economic Disadvantage")
                )
              ),
              wellPanel(
                style = "border-width: 2px; border-color: #401155; background-color: white",
                tags$b("Grad and Postgrad Outcomes"),
                tags$ul(
                  tags$li("Four-Year Graduation Rate"),
                  tags$li("Five-Year Graduation Rate"),
                  tags$li("6-Month Postsecondary Enrollment"),
                  tags$li("12-Month Postsecondary Enrollment")
                )
              ),
            tags$b("Open Data D.C.:"),
              tags$p(""),
              wellPanel(
                style = "border-width: 2px; border-color: #194d4d; background-color: white",
                tags$b("Point and Polygon Data"),
                tags$p(""),
                tags$ul(
                  tags$li("2024 Air Quality Monitoring Sites"),
                  tags$li("Parks and Recreation Locations")
                )
              ),
            tags$b("School Profiles DC:"),
              tags$ul(
                tags$li("Percent In-Boundary Students")
              ),
            tags$b("Added Variables:"),
            wellPanel(
              tags$b("D.C. School-Level Data"),
              style = "border-width: 3px; border-color: #CC0099; background-color: white",
              HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_school_data"))$variable), "</li>", collapse = ""), "</ul>"))
            ),
            wellPanel(
              tags$b("D.C. Point Data"),
              style = "border-width: 3px; border-color: #CC0099; background-color: white",
              HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_point_data"))$variable), "</li>", collapse = ""), "</ul>"))
            )
         )
      } else if (!(file.exists(here::here("data-files", "new_school_data"))) & (file.exists(here::here("data-files", "new_point_data")))) {
        wellPanel(
            style = "border-width: 2px; border-color: black; background-color: white",
            tags$b("Office of the State Superintendent of Education:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 3px; border-color: #1d497d; background-color: white",
              tags$b("Attendance (D.C. School Level)"),
              tags$ul(
                tags$li("Chronic Absenteeism Rate"),
                tags$li("Pre-K Chronic Absenteeism Rate"),
                tags$li("Attendance Growth"),
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #c0504d; background-color: white",
              tags$b("Classroom Metrics (D.C. School Level)"),
              tags$ul(
                tags$li("CLASS Framework - Pre-K Classroom Organization"),
                tags$li("CLASS Framework - Pre-K Emotional Support"),
                tags$li("CLASS Framework - Pre-K Instructional Support"),
                tags$li("3rd Grade ELA Scores"),
                tags$li("8th Grade Math Scores"),
                tags$li("School Level Economic Disadvantage")
              )
            ),
            wellPanel(
              style = "border-width: 2px; border-color: #401155; background-color: white",
              tags$b("Grad and Postgrad Outcomes"),
              tags$ul(
                tags$li("Four-Year Graduation Rate"),
                tags$li("Five-Year Graduation Rate"),
                tags$li("6-Month Postsecondary Enrollment"),
                tags$li("12-Month Postsecondary Enrollment")
              )
            ),
          tags$b("Open Data D.C.:"),
            tags$p(""),
            wellPanel(
              style = "border-width: 2px; border-color: #194d4d; background-color: white",
              tags$b("Point and Polygon Data"),
              tags$p(""),
              tags$ul(
                tags$li("2024 Air Quality Monitoring Sites"),
                tags$li("Parks and Recreation Locations")
              )
            ),
          wellPanel(
            style = "border-width: 2px; border-color: #0a3308; background-color: white",
            tags$b("School Profiles DC:"),
            tags$ul(
              tags$li("Percent In-Boundary Students")
            )
          ),
          tags$b("Added Variables:"),
          wellPanel(
            tags$b("D.C. Point Data:"),
            style = "border-width: 3px; border-color: #CC0099; background-color: white",
            HTML(paste0("<ul>", paste0("<li>", unique(readRDS(here::here("data-files", "new_point_data"))$variable), "</li>", collapse = ""), "</ul>"))
          )
        )
      }
    })
    
    
    # adding new point data to existing datasets when applicable
    observe({
      
      if (!is.null(input$new_point_data)) {
        
        new_data_path <- input$new_point_data
        
        req(input$new_point_data)
        
        new_point_data <- read.csv(new_data_path$datapath)
        
        
        # rendering text if incorrect point input is provided
        output$point_error <- renderUI({
         
          if ((!("variable" %in% colnames(new_point_data))) | (!("estimate" %in% colnames(new_point_data))) | (!("short_name" %in% colnames(new_point_data))) | (!("latitude" %in% colnames(new_point_data))) | (!("longitude" %in% colnames(new_point_data)))) {
            return(HTML("<b style=\"color: red;\">This input is not valid. Ensure that column names match those outlined below.</b><br>"))
          } else {
            
            return(HTML("<b style=\"color: green;\">This input is valid and has been integrated into the existing data. If the uploaded data do not become viewable in other tabs right away, reload the webpage.</b><br>"))
       
        # ensuring that variable formatting is correct
        new_point_data <- new_point_data |>
          mutate(estimate = as.numeric(estimate), latitude = as.numeric(latitude), longitude = as.numeric(longitude))
        
        # converting to shapefile
        new_point_data <- st_as_sf(new_point_data, coords = c("longitude", "latitude"), crs = 4326)

          # saving the new dataset
          if (file.exists(here::here("data-files", "new_point_data"))) {
            
            new_point_data <- rbind(readRDS(here::here("data-files", "new_point_data")), new_point_data)
            
          }
         
          saveRDS(new_point_data, here::here("data-files", "new_point_data"))
        }
    })
      }
      })|>
      bindEvent(input$new_point_data, ignoreNULL = FALSE)
    
    
    # adding new school data to existing datasets when applicable
    observe({
      
      if (!is.null(input$new_school_data)) {
        
        new_data_path <- input$new_school_data
        
        req(input$new_school_data)
        
        new_school_data <- read.csv(new_data_path$datapath)
        
        # rendering text if incorrect school input is provided
        output$school_error <- renderUI({
          if ((!("variable" %in% colnames(new_school_data))) | (!("estimate" %in% colnames(new_school_data))) | (!("school_code" %in% colnames(new_school_data))) | (!("percent" %in% colnames(new_school_data)))) {
            error_school <- HTML("<b style=\"color: red;\">This input is not valid. Ensure that column names match those outlined below.</b><br>")
            return(error_school)
          } else {
            error_school <- HTML("<b style=\"color: green;\">This input is valid and has been integrated into the existing data. If the uploaded data do not become viewable in other tabs right away, reload the webpage.</b><br>")
            return(error_school)
            
            # school locations- dcps and charters from dc gis
            school_locations_new <- arc_select(arc_open("https://maps2.dcgis.dc.gov/arcgis/rest/services/DCGIS_DATA/Education_WebMercator/MapServer/25"), fields = c("SCHOOL_ID", "NAME")) |>
              st_transform(4326) |>
              mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
              select(NAME, SCHOOL_ID, geometry) |>
              distinct(SCHOOL_ID, .keep_all = TRUE) |>
              rename(short_name = NAME)
            
            # ensuring that variable formatting is correct
            new_school_data <- new_school_data |>
              rename(SCHOOL_ID = school_code) |>
              mutate(estimate = as.numeric(estimate), SCHOOL_ID = as.integer(SCHOOL_ID))
            
            if (FALSE %in% (new_school_data$SCHOOL_ID %in% school_locations_new$SCHOOL_ID)) {
              error_school <- HTML("<b style=\"color: red;\">Not all school IDs in `school_code` are valid. Ensure you are using correct school IDs, and only including schools within DC in your dataset.</b><br>")
              return(error_school)
            }  else {
          
          # joining viewer-provided data with existing school data to add school names and geospatial components
          new_school_data <- right_join(school_locations_new, new_school_data, by = join_by(SCHOOL_ID))
          
          # merging new_school_data with tract info so that all necessary columns are present for the new data to be added to existing datasets
          tracts_all <- readRDS(here::here("data-files", "tracts_all")) |>
            rename(tract = short_name)
          
          new_school_data <- st_join(new_school_data, tracts_all, join = st_within)
          
          if (file.exists(here::here("data-files", "new_school_data"))) {
            new_school_data <- rbind(readRDS(here::here("data-files", "new_school_data")), new_school_data)
          }
          
          saveRDS(new_school_data, here::here("data-files", "new_school_data"))
          }
          }
      })
      }
    
    output$school_buttons_left <- renderUI({
      
      if (!file.exists(here::here("data-files", "new_school_data"))) {
      
      radioButtons(
        selected = "Chronic Absenteeism Rates by School",
        inputId = "var_left",
        label = "",
        choiceNames = list(
          tags$span("Chronic Absenteeism Rates by School", style = "color: #1d497d"),
          tags$span("Pre-K Chronic Absenteeism Rate", style = "color: #1d497d"),
          tags$span("Attendance Growth Rate", style = "color: #1d497d"),
          tags$span("CLASS Metric - Pre-K Classroom Organization", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Emotional Support", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Instructional Support", style = "color: #c0504d"),
          tags$span("8th Grade Algebra Scores", style = "color: #c0504d"),
          tags$span("3rd Grade ELA Scores", style = "color: #c0504d"),
          tags$span("Student Economic Disadvantage", style = "color: #c0504d"),
          tags$span("Four-Year Graduation Rate", style = "color: #401155"),
          tags$span("Five-Year Graduation Rate", style = "color: #401155"),
          tags$span("6-Month Postsecondary Enrollment (2023-24 Graduates)", style = "color: #401155"),
          tags$span("12-Month Postsecondary Enrollment (2022-23 Graduates)", style = "color: #401155"),
          tags$span("Percent In-Boundary Students", style = "color: #0a3308")
        ),
        choiceValues = c(
          "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
          "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage",
          "Four-Year Graduation Rate", "Five-Year Graduation Rate", "6-Month Postsecondary Enrollment (2023-24 Graduates)", "12-Month Postsecondary Enrollment (2022-23 Graduates)",
          "Percent In-Boundary Students"
        )
      )
      } else {
        choices_list <- list(
          tags$span("Chronic Absenteeism Rates by School", style = "color: #1d497d"),
          tags$span("Pre-K Chronic Absenteeism Rate", style = "color: #1d497d"),
          tags$span("Attendance Growth Rate", style = "color: #1d497d"),
          tags$span("CLASS Metric - Pre-K Classroom Organization", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Emotional Support", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Instructional Support", style = "color: #c0504d"),
          tags$span("8th Grade Algebra Scores", style = "color: #c0504d"),
          tags$span("3rd Grade ELA Scores", style = "color: #c0504d"),
          tags$span("Student Economic Disadvantage", style = "color: #c0504d"),
          tags$span("Four-Year Graduation Rate", style = "color: #401155"),
          tags$span("Five-Year Graduation Rate", style = "color: #401155"),
          tags$span("6-Month Postsecondary Enrollment (2023-24 Graduates)", style = "color: #401155"),
          tags$span("12-Month Postsecondary Enrollment (2022-23 Graduates)", style = "color: #401155"),
          tags$span("Percent In-Boundary Students", style = "color: #0a3308")
        )
        
        new_school_vars <- unique(readRDS(here::here("data-files", "new_school_data"))$variable)
        
        for (i in 1:length(new_school_vars)) {
          choices_list[[14+i]] <- tags$span(new_school_vars[[i]], style = "color: #CC0099")
        }
        
        radioButtons(
          selected = "Chronic Absenteeism Rates by School",
          inputId = "var_left",
          label = "",
          choiceNames = choices_list,
          choiceValues = c(
            "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
            "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage",
            "Four-Year Graduation Rate", "Five-Year Graduation Rate", "6-Month Postsecondary Enrollment (2023-24 Graduates)", "12-Month Postsecondary Enrollment (2022-23 Graduates)",
            "Percent In-Boundary Students", new_school_vars)
          )
      }
    })|>
      bindEvent(input$new_school_data, ignoreNULL = FALSE)
    
    output$school_buttons_right <- renderUI({
      if (!file.exists(here::here("data-files", "new_school_data"))) {
        radioButtons(
          selected = "Chronic Absenteeism Rates by School",
          inputId = "var_right",
          label = "",
          choiceNames = list(
            tags$span("Chronic Absenteeism Rates by School", style = "color: #1d497d"),
            tags$span("Pre-K Chronic Absenteeism Rate", style = "color: #1d497d"),
            tags$span("Attendance Growth Rate", style = "color: #1d497d"),
            tags$span("CLASS Metric - Pre-K Classroom Organization", style = "color: #c0504d"),
            tags$span("CLASS Metric - Pre-K Emotional Support", style = "color: #c0504d"),
            tags$span("CLASS Metric - Pre-K Instructional Support", style = "color: #c0504d"),
            tags$span("8th Grade Algebra Scores", style = "color: #c0504d"),
            tags$span("3rd Grade ELA Scores", style = "color: #c0504d"),
            tags$span("Student Economic Disadvantage", style = "color: #c0504d"),
            tags$span("Four-Year Graduation Rate", style = "color: #401155"),
            tags$span("Five-Year Graduation Rate", style = "color: #401155"),
            tags$span("6-Month Postsecondary Enrollment (2023-24 Graduates)", style = "color: #401155"),
            tags$span("12-Month Postsecondary Enrollment (2022-23 Graduates)", style = "color: #401155"),
            tags$span("Percent In-Boundary Students", style = "color: #0a3308")
          ),
          choiceValues = c(
            "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
            "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage",
            "Four-Year Graduation Rate", "Five-Year Graduation Rate", "6-Month Postsecondary Enrollment (2023-24 Graduates)", "12-Month Postsecondary Enrollment (2022-23 Graduates)",
            "Percent In-Boundary Students"
          )
        )
      } else {
        choices_list <- list(
          tags$span("Chronic Absenteeism Rates by School", style = "color: #1d497d"),
          tags$span("Pre-K Chronic Absenteeism Rate", style = "color: #1d497d"),
          tags$span("Attendance Growth Rate", style = "color: #1d497d"),
          tags$span("CLASS Metric - Pre-K Classroom Organization", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Emotional Support", style = "color: #c0504d"),
          tags$span("CLASS Metric - Pre-K Instructional Support", style = "color: #c0504d"),
          tags$span("8th Grade Algebra Scores", style = "color: #c0504d"),
          tags$span("3rd Grade ELA Scores", style = "color: #c0504d"),
          tags$span("Student Economic Disadvantage", style = "color: #c0504d"),
          tags$span("Four-Year Graduation Rate", style = "color: #401155"),
          tags$span("Five-Year Graduation Rate", style = "color: #401155"),
          tags$span("6-Month Postsecondary Enrollment (2023-24 Graduates)", style = "color: #401155"),
          tags$span("12-Month Postsecondary Enrollment (2022-23 Graduates)", style = "color: #401155"),
          tags$span("Percent In-Boundary Students", style = "color: #0a3308")
        )
        
        new_school_vars <- unique(readRDS(here::here("data-files", "new_school_data"))$variable)
        
        for (i in 1:length(new_school_vars)) {
          choices_list[[14+i]] <- tags$span(new_school_vars[[i]], style = "color: #CC0099")
        }
        
        radioButtons(
          selected = "Chronic Absenteeism Rates by School",
          inputId = "var_right",
          label = "",
          choiceNames = choices_list,
          choiceValues = c(
            "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
            "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage",
            "Four-Year Graduation Rate", "Five-Year Graduation Rate", "6-Month Postsecondary Enrollment (2023-24 Graduates)", "12-Month Postsecondary Enrollment (2022-23 Graduates)",
            "Percent In-Boundary Students", new_school_vars
          )
        )
      }
    })
      })
    
    # saving updated clustering data when applicable
    observe({
      
      if (!is.null(input$new_clustering_data)) {
        
        new_data_path <- input$new_clustering_data
        
        req(input$new_clustering_data)
        
        new_clustering_data <- read.csv(new_data_path$datapath)
        
        error_clustering_1 <- FALSE
        error_clustering_2 <- FALSE
        error_clustering_3 <- FALSE
        
        if ((!("school_code" %in% colnames(new_clustering_data))) | (!("variable" %in% colnames(new_clustering_data))) | (!("estimate" %in% colnames(new_clustering_data)))) {
          error_clustering_1 <- TRUE
        } else {
          
          # school locations- dcps and charters from dc gis
          school_locations_new <- arc_select(arc_open("https://maps2.dcgis.dc.gov/arcgis/rest/services/DCGIS_DATA/Education_WebMercator/MapServer/25"), fields = c("SCHOOL_ID", "NAME")) |>
            st_transform(4326) |>
            mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
            select(NAME, SCHOOL_ID, geometry) |>
            distinct(SCHOOL_ID, .keep_all = TRUE) |>
            rename(short_name = NAME)
          
          # ensuring that variable formatting is correct
          new_clustering_data <- new_clustering_data |>
            rename(percent = estimate) |>
            mutate(percent = as.numeric(percent), school_code = as.integer(school_code))
          
          if (FALSE %in% (new_clustering_data$school_code %in% school_locations_new$SCHOOL_ID)) {
            error_clustering_2 <- TRUE
          } else if ((FALSE %in% (unique(new_clustering_data$variable) %in% updated_clustering_vars)) | (FALSE %in% (updated_clustering_vars %in% unique(new_clustering_data$variable)))) {
          error_clustering_3 <- TRUE
          }
        }
        
        # rendering text if incorrect school input is provided, or showing a message to say that input is valid
        output$clustering_error <- renderUI({
          if (error_clustering_1) {
            error_clustering <- HTML("<b style=\"color: red;\">This input is not valid. Ensure that column names match those outlined above.</b><br>")
          }
          
          #if (error_clustering_2) {
          #  error_clustering <- HTML("<b style=\"color: red;\">Not all school IDs in `school_code` are valid. Ensure you are using correct school IDs, and only including schools within DC in your dataset.</b><br>")
          #}
          
          if (error_clustering_3) {
            error_clustering <- HTML("<b style=\"color: red;\">The `variable` column does not contain all valid values, or is missing required values. Ensure that the values within `variable` match those listed above.</b><br>")
          }
          if (error_clustering_1 == FALSE & error_clustering_3 == FALSE) {
            error_clustering <- HTML("<b style=\"color: green;\">The input dataset is valid. It will be saved, and an `Updated Clustering` tab will appear. Click on that new tab to see your cluster analysis results.</b><br>")
          }
          
          return(error_clustering)
        })
        
        if (error_clustering_1 == FALSE  & error_clustering_3 == FALSE) {
          
          # saving new clustering data as CSV
          write.csv(new_clustering_data, here::here("data-files", "new_clustering_data.csv"))
          
          # adding the updated clustering tab
          insertTab(
            inputId = "main_tabs",
            # clustering update function tab ----
            tabPanel(
              "Updated Clustering",
              br(),
              br(),
              textOutput("clustering_status"),
              
              fluidRow(
                column(
                  width = 6,
                  h4("Section 1: Seleted Number of Clusters"),
                  textOutput("selected_clusters")
                ),
                column(
                  width = 6,
                  h4("Silhouette Score"),
                  textOutput("silhouette_score")
                )
              ),
              h4("Section 2: Silhouette Comparison"),
              DTOutput("silhouette_comparison"),
              
              h4("Section 3: Cluster Sizes"),
              DT::DTOutput("cluster_sizes"),
              
              h4("Section 4: Demographic Characteristics"),
              DT::DTOutput("demographic_summary"),
              
              h4("Section 5: Educational Outcomes"),
              DT::DTOutput("outcome_summary"),
              
              h4("Section 6: Statistical Comparisons"),
              DT::DTOutput("kruskal_results"),
              
              h4("Section 7: School-Level Results"),
              DT::DTOutput("school_results")
              
              
            ),
            target = "Demographic Clustering"
          )
        }
      }
    }) |>
      bindEvent(input$new_clustering_data)
    
    if (file.exists(here::here("data-files", "new_clustering_data.csv"))) {
      
      # adding the updated clustering tab
      insertTab(
        inputId = "main_tabs",
        # clustering update function tab ----
        tabPanel(
          "Updated Clustering",
          br(),
          br(),
          textOutput("clustering_status"),
          
          fluidRow(
            column(
              width = 6,
              h4("Section 1: Seleted Number of Clusters"),
              textOutput("selected_clusters")
            ),
            column(
              width = 6,
              h4("Silhouette Score"),
              textOutput("silhouette_score")
            )
          ),
          h4("Section 2: Silhouette Comparison"),
          DTOutput("silhouette_comparison"),
          
          h4("Section 3: Cluster Sizes"),
          DT::DTOutput("cluster_sizes"),
          
          h4("Section 4: Demographic Characteristics"),
          DT::DTOutput("demographic_summary"),
          
          h4("Section 5: Educational Outcomes"),
          DT::DTOutput("outcome_summary"),
          
          h4("Section 6: Statistical Comparisons"),
          DT::DTOutput("kruskal_results"),
          
          h4("Section 7: School-Level Results"),
          DT::DTOutput("school_results")
          
          
        ),
        target = "Demographic Clustering"
      )
    }
    
    output$data_loading <- renderText({
      if (!(input$load_data > 0)) {
        old_time <- file_info(here::here("data-files", "data"))$modification_time
        paste0("Up-to-date data were last loaded in on ", gsub("\\..*", "", old_time), ".")
      } else if (input$load_data > 0) {
        # ensuring that updated data are loaded in as soon as button is clicked
        run_reactive <- listed_data()
        old_time <- file_info(here::here("data-files", "data"))$modification_time
        paste0("Up-to-date data were last loaded in on ", gsub("\\..*", "", old_time), ".")
      }
    })
    
    
    output$select1 <- renderUI({
      selectInput("area_block", "Area", choices = listed_data()$area_choices, selected = listed_data()$area_choices[1])
    })
    
    output$select2 <- renderUI({
      selectInput("var_block", "Variable", choices = unique(listed_data()$block_long$variable), selected = unique(listed_data()$block_long$variable)[1])
    })
    
    output$select3 <- renderUI({
      selectInput("area_out", "Select Area for Right Map", choices = listed_data()$area_choices, selected = listed_data()$area_choices[1], width = "40%")
    })
    
    output$select4 <- renderUI({
      selectInput("area_ind", "Select Area for Left Map", choices = listed_data()$area_choices, width = "40%")
    })
    
    
    # 4.1.1 Reactive Filters for Maps ----
    # reactive filter for map1
    filtered1 <- reactive({
      d <- listed_data()$data |> filter(variable == input$var1)
      if (input$area1 != "Citywide") {
        # only rows where column name matches for ward
        d <- d |> filter(neighborhood == input$area1 | ward == input$area1)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born")) {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop,
              .default = NA
            ),
            summary_type = "percent pop"
          )
      } else if (substr(unique(d$variable), 1, 20) == "Percent Tract Within") {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(land_area) ~ (estimate / 100) * land_area,
              .default = NA
            ),
            summary_type = "percent land"
          )
      } else if (unique(d$variable) %in% c("Crimes Per Capita in 2025", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita")) {
        d <- d |>
          mutate(var_count = estimate * pop, summary_type = "per capita")
      } else {
        d <- d |>
          mutate(var_count = NA, summary_type = "none")
      }
      d
    })
    # same thing for filter 
    filtered2 <- reactive({
      d <- listed_data()$data |> filter(variable == input$var2)
      if (input$area2 != "Citywide") {
        d <- d |> filter(neighborhood == input$area2 | ward == input$area2)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born")) {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop,
              .default = NA
            ),
            summary_type = "percent pop"
          )
      } else if (substr(unique(d$variable), 1, 20) == "Percent Tract Within") {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * land_area,
              .default = NA
            ),
            summary_type = "percent land"
          )
      } else if (unique(d$variable) %in% c("Crimes Per Capita in 2025", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita")) {
        d <- d |>
          mutate(var_count = estimate * pop, summary_type = "per capita")
      } else {
        d <- d |>
          mutate(var_count = NA, summary_type = "none")
      }
      d
    })
    
    output$tract_vars_left <- renderUI({
      
      choices_list <- list(
        tags$span("2024 Air Quality Monitoring Sites"),
        tags$span("Parks and Recreation Locations")
      )
      
      values_vector <- c("2024 Air Quality Monitoring Sites",
                         "Parks and Recreation Locations")
      
      if (file.exists(here::here("data-files", "new_point_data"))) {
        
        new_point_vars <- unique(readRDS(here::here("data-files", "new_point_data"))$variable)
        
        for (i in 1:length(new_point_vars)) {
          choices_list[[2+i]] <- tags$span(new_point_vars[[i]], style = "color: #CC0099")
        }
        
        values_vector <- c(values_vector, new_point_vars)
        
      }
      
      if (!file.exists(here::here("data-files", "new_tract_data"))) {
        navset_bar(
          nav_menu(
            title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Demographic Diversity", style = "color: #194d4d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Foreign-Born", race_vars)))
          ),
          nav_menu(
            title = tags$b("Educational Attainment & Employment", style = "color: #7a4b00"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Employment Rate Age 20-24", "Employment Rate Age 25-29", "High School Graduation Percentage", "Bachelor's or Higher Percentage"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Civic Engagement", style = "color: green"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = "2024 Voter Turnout (%)", inline = TRUE))
          ),
          nav_panel(title = tags$b("Built Environment Indicators")),
          nav_menu(
            title = tags$i("Access to School", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
          ),
          nav_menu(
            title = tags$i("Parks & Recreation Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
          ),
          nav_menu(
            title = tags$i("Safety & Wellness", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
          ),
          nav_menu(
            title = tags$i("Access to Transit", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
          ),
          nav_menu(
            title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
          ),
          nav_menu(
            title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
          ),
          nav_menu(
            title = tags$i("Economic & Financial Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
          ),
          nav_menu(
            title = tags$i("Food Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
          ),
          nav_menu(
            title = tags$i("Climate Resilience", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
          ),
          nav_menu(
            title = tags$b("Point Data Overlays", style = "color: #1d497d"),
            nav_item(radioButtons(
              label = "", inputId = "var_left", selected = character(0),
              choiceNames = choices_list,
              choiceValues = values_vector,
              inline = TRUE
            ))
          ),
          navbar_options = navbar_options(bg = "white")
        )
      } else {
        navset_bar(
          nav_menu(
            title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Demographic Diversity", style = "color: #194d4d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Foreign-Born", race_vars)))
          ),
          nav_menu(
            title = tags$b("Educational Attainment & Employment", style = "color: #7a4b00"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Employment Rate Age 20-24", "Employment Rate Age 25-29", "High School Graduation Percentage", "Bachelor's or Higher Percentage"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Civic Engagement", style = "color: green"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = "2024 Voter Turnout (%)", inline = TRUE))
          ),
          nav_panel(title = tags$b("Built Environment Indicators")),
          nav_menu(
            title = tags$i("Access to School", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
          ),
          nav_menu(
            title = tags$i("Parks & Recreation Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
          ),
          nav_menu(
            title = tags$i("Safety & Wellness", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
          ),
          nav_menu(
            title = tags$i("Access to Transit", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
          ),
          nav_menu(
            title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
          ),
          nav_menu(
            title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
          ),
          nav_menu(
            title = tags$i("Economic & Financial Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
          ),
          nav_menu(
            title = tags$i("Food Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
          ),
          nav_menu(
            title = tags$i("Climate Resilience", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
          ),
          nav_menu(
            title = tags$b("Added Tract Variables", style = "color:#CC0099"),
            nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = unique(readRDS(here::here("data-files", "new_tract_data"))$variable)))
          ),
          nav_menu(
            title = tags$b("Point Data Overlays", style = "color: #1d497d"),
            nav_item(radioButtons(
              label = "", inputId = "var_left", selected = character(0),
              choiceNames = choices_list,
              choiceValues = values_vector,
              inline = TRUE
            ))
          ),
          navbar_options = navbar_options(bg = "white")
        )
      }
    }) |>
      bindEvent(input$new_tract_data, ignoreNULL = FALSE)
    
    output$tract_vars_right <- renderUI({
        
        choices_list <- list(
          tags$span("2024 Air Quality Monitoring Sites"),
          tags$span("Parks and Recreation Locations")
        )
        
        values_vector <- c("2024 Air Quality Monitoring Sites",
                           "Parks and Recreation Locations")
        
        if (file.exists(here::here("data-files", "new_point_data"))) {
        
        new_point_vars <- unique(readRDS(here::here("data-files", "new_point_data"))$variable)
        
        for (i in 1:length(new_point_vars)) {
          choices_list[[2+i]] <- tags$span(new_point_vars[[i]], style = "color: #CC0099")
        }
        
        values_vector <- c(values_vector, new_point_vars)
        }
      
      if (!file.exists(here::here("data-files", "new_tract_data"))) {
      navset_bar(
        nav_menu(
          title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
        ),
        nav_menu(
          title = tags$b("Demographic Diversity", style = "color: #194d4d"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Foreign-Born", race_vars)))
        ),
        nav_menu(
          title = tags$b("Educational Attainment & Employment", style = "color: #7a4b00"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Employment Rate Age 20-24", "Employment Rate Age 25-29", "High School Graduation Percentage", "Bachelor's or Higher Percentage"), inline = TRUE))
        ),
        nav_menu(
          title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita"), inline = TRUE))
        ),
        nav_menu(
          title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
        ),
        nav_menu(
          title = tags$b("Civic Engagement", style = "color: green"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = "2024 Voter Turnout (%)", inline = TRUE))
        ),
        nav_panel(title = tags$b("Built Environment Indicators")),
        nav_menu(
          title = tags$i("Access to School", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
        ),
        nav_menu(
          title = tags$i("Parks & Recreation Access", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
        ),
        nav_menu(
          title = tags$i("Safety & Wellness", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
        ),
        nav_menu(
          title = tags$i("Access to Transit", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
        ),
        nav_menu(
          title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
        ),
        nav_menu(
          title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
        ),
        nav_menu(
          title = tags$i("Economic & Financial Access", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
        ),
        nav_menu(
          title = tags$i("Food Access", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
        ),
        nav_menu(
          title = tags$i("Climate Resilience", style = "color: #401155"),
          nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
        ),
        nav_menu(
          title = tags$b("Point Data Overlays", style = "color: #1d497d"),
          nav_item(radioButtons(
            label = "", inputId = "var_right", selected = character(0),
            choiceNames = choices_list,
            choiceValues = values_vector,
            inline = TRUE
          ))
        ),
        navbar_options = navbar_options(bg = "white")
      )
      } else {
        navset_bar(
          nav_menu(
            title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Demographic Diversity", style = "color: #194d4d"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Foreign-Born", race_vars)))
          ),
          nav_menu(
            title = tags$b("Educational Attainment & Employment", style = "color: #7a4b00"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Employment Rate Age 20-24", "Employment Rate Age 25-29", "High School Graduation Percentage", "Bachelor's or Higher Percentage"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
          ),
          nav_menu(
            title = tags$b("Civic Engagement", style = "color: green"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = "2024 Voter Turnout (%)", inline = TRUE))
          ),
          nav_panel(title = tags$b("Built Environment Indicators")),
          nav_menu(
            title = tags$i("Access to School", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
          ),
          nav_menu(
            title = tags$i("Parks & Recreation Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
          ),
          nav_menu(
            title = tags$i("Safety & Wellness", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
          ),
          nav_menu(
            title = tags$i("Access to Transit", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
          ),
          nav_menu(
            title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
          ),
          nav_menu(
            title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
          ),
          nav_menu(
            title = tags$i("Economic & Financial Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
          ),
          nav_menu(
            title = tags$i("Food Access", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
          ),
          nav_menu(
            title = tags$i("Climate Resilience", style = "color: #401155"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
          ),
          nav_menu(
            title = tags$b("Added Tract Variables", style = "color:#CC0099"),
            nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = unique(readRDS(here::here("data-files", "new_tract_data"))$variable)))
          ),
          nav_menu(
            title = tags$b("Point Data Overlays", style = "color: #1d497d"),
            nav_item(radioButtons(
              label = "", inputId = "var_right", selected = character(0),
              choiceNames = choices_list,
              choiceValues = values_vector,
              inline = TRUE
            ))
          ),
          navbar_options = navbar_options(bg = "white")
        )
      }
    }) |>
      bindEvent(input$new_tract_data, ignoreNULL = FALSE)
    
    # school vars
    school_scatter_vars <- reactive({
      original_school_vector <- c(
      "3rd Grade ELA Scores",
      "12-Month Postsecondary Enrollment (2022-23 Graduates)",
      "6-Month Postsecondary Enrollment (2023-24 Graduates)",
      "8th Grade Algebra Scores",
      "Attendance Growth Rate",
      "CLASS Metric - Pre-K Classroom Organization",
      "CLASS Metric - Pre-K Emotional Support",
      "CLASS Metric - Pre-K Instructional Support",
      "Chronic Absenteeism Rates by School",
      "Five-Year Graduation Rate",
      "Four-Year Graduation Rate",
      "Percent In-Boundary Students",
      "Pre-K Chronic Absenteeism Rate",
      "Student Economic Disadvantage"
    )
if (!file.exists(here::here("data-files", "new_school_data"))) {
  return(original_school_vector)
} else {
  return(c(original_school_vector,
           unique(readRDS(here::here("data-files", "new_school_data"))$variable)))
}
  }) |>
  bindEvent(input$new_school_data, ignoreNULL = FALSE)
    
    output$school_scatter <- renderUI({
      fluidRow(
        column(3, selectInput("spm_school_1", "Variable 1", choices = c("", school_scatter_vars()))),
        column(3, selectInput("spm_school_2", "Variable 2", choices = c("", school_scatter_vars()))),
        column(3, selectInput("spm_school_3", "Variable 3", choices = c("", school_scatter_vars()))),
        column(3, conditionalPanel("input.spm_school_n == 4", selectInput("spm_school_4", "Variable 4", choices = c("", school_scatter_vars()))))
      )
    })
    
    output$school_row <- renderUI({
      fluidRow(
        column(
          width = 4,
          selectInput("sc_school_x", "X-Variable", choices = school_scatter_vars(), selected = "Student Economic Disadvantage")
        ),
        column(
          width = 4,
          selectInput("sc_school_y", "Y-Variable", choices = school_scatter_vars(), selected = "Chronic Absenteeism Rates by School")
        ),
        column(
          width = 4,
          selectInput("sc_school_wards", "Select Schools by Ward", choices = paste("Ward", 1:8), multiple = TRUE)
        ))
    })
    
    # tract vars for the scatterplot tab dropdowns
    tract_scatter_vars <- reactive({
      original_tract_vector <- c(
        "Bachelor's or Higher Percentage",
        "Child Development Centers Per Capita",
        "Employment Rate Age 20-24",
        "Employment Rate Age 25-29",
        "High School Graduation Percentage",
        "Land Use Diversity Score (0-1)",
        "Median Household Income",
        "Parks Per Capita",
        "Percent 311 Calls Made for Sidewalk Repair",
        "Percent All Other Race",
        "Percent Asian",
        "Percent Black/African American",
        "Percent Buildings of Good Quality",
        "Percent Foreign-Born",
        "Percent Hispanic/Latino (Regardless of Race)",
        "Percent Homes Built Since 1970",
        "Percent Households With Broadband Internet",
        "Percent Households With Work Commute Under 45 Mins",
        "Percent Housing Units Affordable",
        "Percent Positive Land Uses",
        "Percent Sidewalks Within 30 Feet of Streetlight",
        "Percent Street Area With Bike Lanes",
        "Percent Tract Alleys and Parking Lots",
        "Percent Tract Along Safe Route to School",
        "Percent Tract With Tree Canopy",
        "Percent Tract Within 1/4 Mile of Trail",
        "Percent Tract Within 10-Minute Walk of Park",
        "Percent Tract Within 15-Minute Walk of Banking Institution",
        "Percent Tract Within 15-Minute Walk of Cash Checking Institution",
        "Percent Tract Within 15-Minute Walk of Farmers Market",
        "Percent Tract Within 15-Minute Walk of Fire Station",
        "Percent Tract Within 15-Minute Walk of Grocery Store",
        "Percent Tract Within 15-Minute Walk of Health Care Facility",
        "Percent Tract Within 15-Minute Walk of Healthy Corner Store",
        "Percent Tract Within 15-Minute Walk of Library",
        "Percent Tract Within 15-Minute Walk of Liquor Store",
        "Percent Tract Within 15-Minute Walk of Mental Health Provider",
        "Percent Tract Within 15-Minute Walk of Metro Station",
        "Percent Tract Within 15-Minute Walk of Police Department",
        "Percent Tract Within 15-Minute Walk of Recreation Center",
        "Percent Tract Within 15-Minute Walk of Wireless Hotspot",
        "Percent Tract Within 15-Minute Walk to Modernized School",
        "Percent Tract Within 15-Minute Walk to Playground",
        "Percent Tract Within 15-Minute Walk to School",
        "Percent Tract Within 2-Minute Walk of Bus Stop",
        "Percent Tract Within 2-Minute Walk of School Crossing Guard",
        "Percent Tract Within 2-Minute Walk of Vacant Lot",
        "Percent Tract Within 2-Minute Walk of Vacant or Blighted House",
        "Percent Tract Within 250 Feet of High Injury Network Corridor",
        "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location",
        "Percent Tract Within 5-Minute Walk of Restaurant",
        "Percent Tract Within Floodplain",
        "Percent Tract in Low Food Access Area",
        "Percent White (Non-Hispanic)",
        "Poverty Rate (%)",
        "Transit Stops Per Capita",
        "2024 Voter Turnout (%)"
      )
      if (!file.exists(here::here("data-files", "new_tract_data"))) {
        return(original_tract_vector)
      } else {
        return(c(original_tract_vector,
          unique(readRDS(here::here("data-files", "new_tract_data"))$variable)))
      }
    }) |>
      bindEvent(input$new_tract_data, ignoreNULL = FALSE)
    
    output$tract_row <- renderUI({
      fluidRow(
        column(3, selectInput("spm_tract_1", "Variable 1", choices = c("", tract_scatter_vars()))),
        column(3, selectInput("spm_tract_2", "Variable 2", choices = c("", tract_scatter_vars()))),
        column(3, selectInput("spm_tract_3", "Variable 3", choices = c("", tract_scatter_vars()))),
        column(3, conditionalPanel("input.spm_tract_n == 4", selectInput("spm_tract_4", "Variable 4", choices = c("", tract_scatter_vars()))))
      )
    })
    
    output$select_tract_x <- renderUI({
      selectInput("sc_tract_x", "X-Variable", choices = tract_scatter_vars(), selected = "Poverty Rate (%)")
    })
    
    output$select_tract_y <- renderUI({
      selectInput("sc_tract_y", "Y-Variable", choices = tract_scatter_vars(), selected = "Median Household Income")
    })
  
    # 4.1.2 Make Map Function for each Dataset ====

    make_map <- function(map_data, show_air_quality = FALSE, show_parks = FALSE, show_elascores = FALSE, show_mathscores = FALSE, show_new_points = NULL) {

      pal <- colorNumeric(colorRamp(c("#F7FBFC", "#8B95C5", "#4D004A", "#140013"), interpolate = "spline"), domain = listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$estimate)


      # Una, this is Alice! I realized the problem was that the second statement was supposed to be an "if else"
      # If is a point shapefile, will show circles
      if (all(st_geometry_type(map_data) == "POINT")) {
        # Una, this is Alice! I realized the problem was that the second statement was supposed to be an "if else"
        # If is a point shapefile, will show circles
        m <- leaflet(map_data) |>
          leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
          addCircles(
            color = ~ pal(estimate), radius = 250, fillOpacity = 0.9,
            label = ~ paste0(
              short_name, " | ",
              case_when(dollars == TRUE ~ "$",
                .default = ""
              ),
              case_when(!isna(estimate) ~ format(estimate, big.mark = ",", scientific = FALSE),
                .default = "No data"
              ),
              case_when(percent == TRUE ~ "%",
                .default = ""
              )
            )
          ) |>
          addLegend(pal = pal, values = ~data[listed_data()$data$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(prefix = ifelse(TRUE %in% unique(listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$dollars), "$", ""), suffix = ifelse(TRUE %in% unique(listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
      } else {
        # If it is a polygod shapefile, will show polygons

        if (unique(map_data$variable) %in% listed_data()$data$variable) {
          m <- leaflet(map_data) |>
            leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
            addPolygons(
              color = "black", weight = 1, fillColor = ~ pal(estimate), fillOpacity = 0.7,
              label = ~ paste0(
                short_name, " | ",
                case_when(dollars == TRUE ~ "$",
                  .default = ""
                ),
                case_when(!is.na(estimate) ~ format(estimate, big.mark = ",", scientific = FALSE),
                  .default = "No data"
                ),
                case_when(percent == TRUE ~ "%",
                  .default = ""
                )
              )
            ) |>
            addLegend(pal = pal, values = ~listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(prefix = ifelse(TRUE %in% unique(listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$dollars), "$", ""), suffix = ifelse(TRUE %in% unique(listed_data()$data[listed_data()$data$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
        } else if (unique(map_data$variable) %in% listed_data()$block_long$variable) {
          m <- leaflet(map_data) |>
            leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
            addPolygons(
              color = "black", weight = 1, fillColor = ~ pal(estimate), fillOpacity = 0.7,
              label = ~ paste0(
                short_name, " | ",
                case_when(dollars == TRUE ~ "$",
                  .default = ""
                ),
                case_when(!is.na(estimate) ~ format(estimate, big.mark = ",", scientific = FALSE),
                  .default = "No data"
                ),
                case_when(percent == TRUE ~ "%",
                  .default = ""
                )
              )
            ) |>
            addLegend(pal = pal, values = ~listed_data()$block_long[listed_data()$block_long$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(suffix = ifelse(TRUE %in% unique(listed_data()$block_long[listed_data()$block_long$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
        }
      }

      if (show_parks) {
        m <- m |>
          addPolygons(
            data = listed_data()$dc_parks_overlay, group = "parks", fillColor = "forestgreen", fillOpacity = 0.6, color = "darkgreen", weight = 1,
            label = ~ paste0(NAME)
          )
      }
      if(show_elascores) {
        ela_pal <- colorNumeric(palette = "YlGn", domain = listed_data()$elascores_geom$estimate)
        
        m <- m |>
          addCircleMarkers(
            data = listed_data()$elascores_geom, radius = 6, color = "red", weight = 1,
            fillColor = ~ela_pal(estimate), fillOpacity = 0.9,
            label = ~paste0(`School Code`)
          ) |>
          addLegend(
            data = listed_data()$elascores_geom, pal = ela_pal, values = ~estimate,
            title = "Percent 3rd Graders Meeting/Exceeding ELA Requirements",
            position = "bottomright",
            label = ~ paste0(NAME)
          )
        
      }
      
      if(show_mathscores) {
        math_pal <- colorNumeric(palette = "OrRd", domain = listed_data()$mathscores_geom$estimate)
        
        m <- m |>
          addCircleMarkers(
            data = listed_data()$mathscores_geom, radius = 6, color = "red", weight = 1,
            fillColor = ~math_pal(estimate), fillOpacity = 0.9,
            label = ~paste0(`School Code`)
          ) |>
          addLegend(
            data = listed_data()$mathscores_geom, pal = math_pal, values = ~estimate,
            title = "Percent 8th Graders Meeting/Exceeding Math Requirements",
            position = "bottomright",
            label = ~ paste0(NAME)
          )
        
      }
      if (show_air_quality) {
        air_quality_pal <- colorNumeric(
          palette = c("#D9F0A3", "#78C679", "#238443", "#004529"),
          domain = listed_data()$air_quality_by_sites_sf$annual_aqi
        )
        m <- m |>
          addCircleMarkers(
            data = listed_data()$air_quality_by_sites_sf,
            radius = 7,
            color = "black",
            weight = 1,
            fillColor = ~ air_quality_pal(annual_aqi),
            fillOpacity = 0.9,
            label = ~ lapply(
              paste0(
                "<strong>", LOCAL_SITE_NAME, "</strong><br>",
                "Annual AQI: ", round(annual_aqi, 1), "<br>",
                "January: ", ifelse(is.na(January), "No data", round(January, 1)), "<br>",
                "February: ", ifelse(is.na(February), "No data", round(February, 1)), "<br>",
                "March: ", ifelse(is.na(March), "No data", round(March, 1)), "<br>",
                "April: ", ifelse(is.na(April), "No data", round(April, 1)), "<br>",
                "May: ", ifelse(is.na(May), "No data", round(May, 1)), "<br>",
                "June: ", ifelse(is.na(June), "No data", round(June, 1)), "<br>",
                "July: ", ifelse(is.na(July), "No data", round(July, 1)), "<br>",
                "August: ", ifelse(is.na(August), "No data", round(August, 1)), "<br>",
                "September: ", ifelse(is.na(September), "No data", round(September, 1)), "<br>",
                "October: ", ifelse(is.na(October), "No data", round(October, 1)), "<br>",
                "November: ", ifelse(is.na(November), "No data", round(November, 1)), "<br>",
                "December: ", ifelse(is.na(December), "No data", round(December, 1))
              ),
              htmltools::HTML
            )
          ) |>
          addLegend(
            data = listed_data()$air_quality_by_sites_sf,
            pal = air_quality_pal,
            values = ~annual_aqi,
            title = "Annual AQI",
            position = "bottomright"
          )
      }
      if (!is.null(show_new_points)) {
        new_point_data_filtered <- readRDS(here::here("data-files", "new_point_data")) |>
          filter(variable == show_new_points)
        
        new_points_pal <- colorNumeric(
          palette = c("#FF99E4", "#FF1DC4", "#B60086", "#620048"),
          domain = new_point_data_filtered$estimate
        )
        m <- m |>
          addCircleMarkers(
            data = new_point_data_filtered,
            radius = 7,
            color = "black",
            weight = 1,
            fillColor = ~ new_points_pal(estimate),
            fillOpacity = 0.9,
            label = ~short_name
          ) |>
          addLegend(
            data = new_point_data_filtered,
            pal = new_points_pal,
            values = ~estimate,
            title = show_new_points,
            position = "bottomright"
          )
      }
      m
    }
    
    # 4.1.3 Summary Stats + Histogram Function ====
    # SUMMARY STATS FUNCTION
    # takes the selected variable and calculates the n, median, mean, sd
    make_stats <- function(map_data) {
      vals <- map_data |>
        st_drop_geometry() |>
        filter(!is.na(estimate)) # drop geometry bc dont need map shapes
      data.frame(
        n      = nrow(vals),
        median = median(vals$estimate),
        mean   = mean(vals$estimate),
        sd     = sd(vals$estimate)
      )
    }

    # HISTOGRAM FUNCTION
    # takes the selected variable and makes histogram
    make_hist <- function(map_data) {
      ggplot(st_drop_geometry(map_data), aes(x = estimate)) +
        # we can change color / theme / bin width if you guys want
        geom_histogram(bins = 15, fill = "#8856a7", color = "white") +
        labs(x = unique(map_data$variable), y = "Count") +
        theme_minimal()
    }

    make_hist <- function(map_data) {
      ggplot(st_drop_geometry(map_data), aes(x = estimate)) +
        geom_histogram(bins = 15, fill = "#8856a7", color = "white") +
        labs(x = unique(map_data$variable), y = "Count") +
        theme_minimal()
    }
    
    # 4.1.4 All Outputs - Maps, Stats, Histogram, Percent ----
    # two maps output
    output$map1 <- renderLeaflet({
      make_map(filtered1(), show_air_quality = input$show_air_quality1, show_parks = input$show_parks1, show_elascores = input$show_elascores1, show_mathscores = input$show_mathscores1)
    })
    output$map2 <- renderLeaflet({
      make_map(filtered2(), show_air_quality = input$show_air_quality2, show_parks = input$show_parks2, show_elascores = input$show_elascores2, show_mathscores = input$show_mathscores2)
    })

    # two summary stats output
    output$stats1 <- renderTable({
      make_stats(filtered1())
    })
    output$stats2 <- renderTable({
      make_stats(filtered2())
    })

    # two histogram output
    output$hist1 <- renderPlot({
      make_hist(filtered1())
    })
    output$hist2 <- renderPlot({
      make_hist(filtered2())
    })

    # overall percent output
    output$pct1 <- renderText({
      if (unique(filtered1()$summary_type == "per capita")) {
        paste("Per capita statistic for overall area:", round((sum(filtered1()$var_count, na.rm = TRUE) / sum(filtered1()$pop, na.rm = TRUE)), 2))
      } else if (unique(filtered1()$summary_type == "percent land")) {
        paste0("Overall percentage for land area: ", round((sum(filtered1()$var_count, na.rm = TRUE) / sum(filtered1()$land_area, na.rm = TRUE)) * 100, 2), "%")
      } else if (unique(filtered1()$summary_type == "percent pop")) {
        paste0("Overall percentage for area population: ", round((sum(filtered1()$var_count, na.rm = TRUE) / sum(filtered1()$pop, na.rm = TRUE)) * 100, 2), "%")
      } else {
        ""
      }
    })
    output$pct2 <- renderText({
      if (unique(filtered2()$summary_type == "per capita")) {
        paste("Per capita statistic for overall area:", round((sum(filtered2()$var_count, na.rm = TRUE) / sum(filtered2()$pop, na.rm = TRUE)), 2))
      } else if (unique(filtered2()$summary_type == "percent land")) {
        paste0("Overall percentage for land area: ", round((sum(filtered2()$var_count, na.rm = TRUE) / sum(filtered2()$land_area, na.rm = TRUE)) * 100, 2), "%")
      } else if (unique(filtered2()$summary_type == "percent pop")) {
        paste0("Overall percentage for area population: ", round((sum(filtered2()$var_count, na.rm = TRUE) / sum(filtered2()$pop, na.rm = TRUE)) * 100, 2), "%")
      } else {
        ""
      }
    })
    
    # 4.1.4.1 Indicator and Outcome Comparison Tab ====
    # indicator side- school points for the attendance and CLASS scores
    filtered_ind <- reactive({
      req(input$area_ind)
      req(input$ind_var)
      d <- listed_data()$school_indicators |> filter(variable == input$ind_var)
      if (input$area_ind != "Citywide") {
        d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
      }
      req(nrow(d) > 0)
      d
    })

    # outcome side- same as filtered1 but w the outcome inputs
    filtered_out <- reactive({
      d <- listed_data()$data |> filter(variable == input$out_var)
      if (input$area_out != "Citywide") {
        d <- d |> filter(neighborhood == input$area_out | ward == input$area_out)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born")) {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop,
              .default = NA
            ),
            summary_type = "percent pop"
          )
      } else if (substr(unique(d$variable), 1, 20) == "Percent Tract Within") {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(land_area) ~ (estimate / 100) * land_area,
              .default = NA
            ),
            summary_type = "percent land"
          )
      } else if (unique(d$variable) %in% c("Crimes Per Capita in 2025", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita")) {
        d <- d |>
          mutate(var_count = estimate * pop, summary_type = "per capita")
      } else {
        d <- d |>
          mutate(var_count = NA, summary_type = "none")
      }
      d
    })

    # map for the school points, make_map uses data for the colors so needed a separate one
    make_school_map <- function(map_data) {
      # colors use all schools for that variable so they stay the same when you change area
      all_vals <- listed_data()$school_all$estimate[listed_data()$school_all$variable == unique(map_data$variable)]
      pal <- colorNumeric(colorRamp(c("#F7FBFC", "#8B95C5", "#4D004A", "#140013"), interpolate = "spline"), domain = all_vals)
      suffix <- ifelse(any(map_data$percent), "%", "")
      leaflet(map_data) |>
        leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
        addCircleMarkers(
          radius = 6, color = "black", weight = 1,
          fillColor = ~ pal(estimate), fillOpacity = 0.9,
          label = ~ paste0(short_name, " | ", estimate, suffix)
        ) |>
        addLegend(pal = pal, values = all_vals, title = unique(map_data$variable), labFormat = labelFormat(suffix = suffix))
    }

    # indicator outputs
    output$map_ind <- renderLeaflet({
      make_school_map(filtered_ind())
    })
    output$stats_ind <- renderTable({
      make_stats(filtered_ind())
    })
    output$hist_ind <- renderPlot({
      make_hist(filtered_ind())
    })

    # outcome outputs
    output$map_out <- renderLeaflet({
      make_map(filtered_out(), show_air_quality = input$show_air_quality_out, show_parks = input$show_parks_out)
    })
    output$stats_out <- renderTable({
      make_stats(filtered_out())
    })
    output$hist_out <- renderPlot({
      make_hist(filtered_out())
    })
    output$pct_out <- renderText({
      if (unique(filtered_out()$summary_type == "per capita")) {
        paste("Per capita statistic for overall area:", round((sum(filtered_out()$var_count, na.rm = TRUE) / sum(filtered_out()$pop, na.rm = TRUE)), 2))
      } else if (unique(filtered_out()$summary_type == "percent land")) {
        paste0("Overall percentage for land area: ", round((sum(filtered_out()$var_count, na.rm = TRUE) / sum(filtered_out()$land_area, na.rm = TRUE)) * 100, 2), "%")
      } else if (unique(filtered_out()$summary_type == "percent pop")) {
        paste0("Overall percentage for area population: ", round((sum(filtered_out()$var_count, na.rm = TRUE) / sum(filtered_out()$pop, na.rm = TRUE)) * 100, 2), "%")
      } else {
        ""
      }
    })
    
    # 4.1.4.2 Indicator & Outcome Comparison Tab - Alternative UI
    
    # defining indicator variables
    indicator_vars <- reactive({
      unique(listed_data()$school_all$variable)
    })
    
    
    point_overlay_outcome_vars <- reactive({
      vars_start <- c(
      "2024 Air Quality Monitoring Sites", "Parks and Recreation Locations"
    )
      if (file.exists(here::here("data-files", "new_point_data"))) {
        vars_start <- c(vars_start, unique(readRDS(here::here("data-files", "new_point_data"))$variable))
      }
      return(vars_start)
      })
    
    # left side data
    filtered_ind <- reactive({
      req(input$var_left)
      req(input$area_ind)
      var <- input$var_left
      # Fallback background map if an overlay is selected - simran is changing this eventually so they can pick background map + overlay
      if (var %in% point_overlay_outcome_vars()) {
        
        var <- "Poverty Rate (%)"
      }
      if (var %in% indicator_vars()) {
        
        d <- listed_data()$school_all |> 
          filter(variable == var)
        
        if (input$area_ind != "Citywide") {
          
          d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
        }
        validate(need(nrow(d) > 0, "No schools with data for this variable in this area."))
      } else {
        d <- listed_data()$data |> filter(variable == var)
        if (input$area_ind != "Citywide") {
          d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
        }
        
        if (var %in% c("Poverty Rate (%)", "Percent Foreign-Born")) {

          d <- d |> mutate(var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop, .default = NA), summary_type = "percent pop")
        } else if (substr(unique(d$variable), 1, 20) == "Percent Tract Within") {
          
          d <- d |> mutate(var_count = case_when(!is.na(estimate) & !is.na(land_area) ~ (estimate / 100) * land_area, .default = NA), summary_type = "percent land")
        } else if (unique(d$variable) %in% c("Crimes Per Capita in 2025", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita")) {
          
          d <- d |> mutate(var_count = estimate * pop, summary_type = "per capita")
        } else {
          
          d <- d |> mutate(var_count = NA, summary_type = "none")
        }
      }
      d
    })
    
    # right side data 
    
    filtered_out <- reactive({
      # setting area_out default value for if input$area_out has not yet been selected
      if (is.null(input$area_out)) {
        area_out <- listed_data()$area_choices[1]
      } else {
        area_out <- input$area_out
      }
      
      # setting var_right default value for if input$var_right has not yet been selected
      if (is.null(input$var_right)) {
        var <- "Chronic Absenteeism Rates by School"
      } else {
        var <- input$var_right
      }
      
      if (var %in% point_overlay_outcome_vars()) {
        var <- "Poverty Rate (%)"
      }
      
      if (var %in% indicator_vars()) {
        d <- listed_data()$school_all |> filter(variable == var)
        if (area_out != "Citywide") {
          d <- d |> filter(neighborhood == area_out | ward == area_out)
        }
        validate(need(nrow(d) > 0, "No schools with data for this variable in this area."))
      } else {
        d <- listed_data()$data |> filter(variable == var)
        if (area_out != "Citywide") {
          d <- d |> filter(neighborhood == area_out | ward == area_out)
        }
        if (var %in% c("Poverty Rate (%)", "Percent Foreign-Born")) {
          d <- d |> mutate(var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop, .default = NA), summary_type = "percent pop")
        } else if (substr(unique(d$variable), 1, 20) == "Percent Tract Within") {
          d <- d |> mutate(var_count = case_when(!is.na(estimate) & !is.na(land_area) ~ (estimate / 100) * land_area, .default = NA), summary_type = "percent land")
        } else if (unique(d$variable) %in% c("Crimes Per Capita in 2025", "Child Development Centers Per Capita", "Affordable Housing Units Constructed Since 2015 Per Capita", "Transit Stops Per Capita", "Parks Per Capita")) {
          d <- d |> mutate(var_count = estimate * pop, summary_type = "per capita")
        } else {
          d <- d |> mutate(var_count = NA, summary_type = "none")
        }
      }
      d
    })
    
    # left side outputs
    
    output$map_ind <- renderLeaflet({
      req(input$var_left)
      var <- input$var_left
      if (var %in% indicator_vars()) {
        make_school_map(filtered_ind())
      } else {
        is_air <- (var == "2024 Air Quality Monitoring Sites")
        is_parks <- (var == "Parks and Recreation Locations")

        # setting default is_new_point value to NULL
        is_new_point <- NULL
        if (file.exists(here::here("data-files", "new_point_data"))) {
          if (var %in% readRDS(here::here("data-files", "new_point_data"))$variable) {
            is_new_point <- var
          }
        }
        make_map(filtered_ind(), show_air_quality = is_air, show_parks = is_parks, show_new_points = is_new_point)
      }
    })
    
    output$stats_ind <- renderTable({ make_stats(filtered_ind()) })
    output$hist_ind <- renderPlot({ make_hist(filtered_ind()) })
    
    # right side outputs
    
    output$map_out <- renderLeaflet({
      
      # setting var_right default value for if input$var_right has not yet been selected
      if (is.null(input$var_right)) {
        var <- "Chronic Absenteeism Rates by School"
      } else {
        var <- input$var_right
      }
      
      if (var %in% indicator_vars()) {
        make_school_map(filtered_out())
      } else {
        is_air <- (var == "2024 Air Quality Monitoring Sites")
        is_parks <- (var == "Parks and Recreation Locations")

        # setting default is_new_point value to NULL
        is_new_point <- NULL
        if (file.exists(here::here("data-files", "new_point_data"))) {
          if (var %in% readRDS(here::here("data-files", "new_point_data"))$variable) {
            is_new_point <- var
          }
          }
        make_map(filtered_out(), show_air_quality = is_air, show_parks = is_parks, show_new_points = is_new_point)
      }
    })
    output$stats_out <- renderTable({ make_stats(filtered_out()) })
    output$hist_out <- renderPlot({ make_hist(filtered_out()) })
    
    # These are for background variable still! need to think about if we want summary stats for both if they select two variables on one map
    output$pct_out <- renderText({
      
      # setting var_right default value for if input$var_right has not yet been selected
      if (is.null(input$var_right)) {
        var <- "Chronic Absenteeism Rates by School"
      } else {
        var <- input$var_right
      }
      
      if (var %in% indicator_vars()) return("")
      d <- filtered_out()
      if (!("summary_type" %in% names(d))) return("")
      if (unique(d$summary_type == "per capita")) {
        paste("Per capita statistic for overall area:", round((sum(d$var_count, na.rm = TRUE) / sum(d$pop, na.rm = TRUE)), 2))
      } else if (unique(d$summary_type == "percent land")) {
        paste0("Overall percentage for land area: ", round((sum(d$var_count, na.rm = TRUE) / sum(d$land_area, na.rm = TRUE)) * 100, 2), "%")
      } else if (unique(d$summary_type == "percent pop")) {
        paste0("Overall percentage for area population: ", round((sum(d$var_count, na.rm = TRUE) / sum(d$pop, na.rm = TRUE)) * 100, 2), "%")
      } else {
        ""
      }
    })

    # 4.1.5 Function for Block DC Tab ====
    # function block by block for tab 2
    filtered3 <- reactive({
      # setting var_block value for when one isn't yet selected
      if (is.null(input$var_block)) {
        var_block <- unique(listed_data()$block_long$variable)[1]
      } else  {
        var_block <- input$var_block
      }
      # setting area_block value for when one isn't yet selected
      if (is.null(input$area_block)) {
        area_block <- listed_data()$area_choices[1]
      } else  {
        area_block <- input$area_block
      }
      d <- listed_data()$block_long |> filter(variable == var_block)
      if (area_block != "Citywide") {
        d <- d |> filter(neighborhood == area_block | ward == area_block)
      }
      if (!(unique(d$variable) == "Total Population (2020)")) {
        d <- d |>
          mutate(
            var_count = case_when(!is.na(estimate) & !is.na(pop) ~ (estimate / 100) * pop,
              .default = NA
            ),
            summary_type = "percent pop"
          )
      } else {
        d <- d |>
          mutate(var_count = pop, summary_type = "total pop")
      }
      d
    })

    # block-by-block-app maps stats hist!
    output$map_block <- renderLeaflet({
      make_map(filtered3())
    })
    output$stats_block <- renderTable({
      make_stats(filtered3())
    })
    output$hist_block <- renderPlot({
      make_hist(filtered3())
    })
    output$pct_block <- renderText({
      if (unique(filtered3()$summary_type == "percent pop")) {
        paste0("Overall percentage for area population: ", round((sum(filtered3()$var_count, na.rm = TRUE) / sum(filtered3()$pop, na.rm = TRUE)) * 100, 2), "%")
      } else if (unique(filtered3()$summary_type == "total pop")) {
        paste("Total area population:", sum(filtered3()$var_count, na.rm = TRUE))
      }
    })
    
    # 4.1.7 Mockup Scatterplot Tab ----
    # tract scatter
    # all tracts
      
      # initializing plotly_data as a reactive value so it can be accessed and updated within reactive contexts
      plotly_data <- reactiveVal(NULL)
      
      # initializing restyle_colors as a reactive value so it can be accessed and updated within reactive contexts
      restyle_colors <- reactiveVal(NULL)
      
    output$sc_tract_plot <- plotly::renderPlotly({
      
      if (is.null(input$sc_tract_x)) {
        tract_x <- "Poverty Rate (%)"
      } else {
        tract_x <- input$sc_tract_x
      }
      
      if (is.null(input$sc_tract_y)) {
        tract_y <- "Median Household Income"
      } else {
        tract_y <- input$sc_tract_y
      }
      
      d <- listed_data()$data |>
        st_drop_geometry() |>
        filter(variable %in% c(tract_x, tract_y)) |>
        select(tract = short_name, variable, estimate) |>
        pivot_wider(names_from = variable, values_from = estimate, values_fn = mean) |>
        transmute(tract,
          x = .data[[tract_x]],
          y = .data[[tract_y]]
        ) |>
        drop_na()
      
      d <- d |>
        mutate(plotly_row = 1:nrow(d)) |>
        mutate(plotly_id = paste(as.character(plotly_row), tract))
      
      plotly_data(d)
      
      # updating restyle colors according to the data
      restyle_colors(rep("#8856a7", nrow(d)))

      plotly::plot_ly(
        d, x = ~x, y = ~y, type = "scatter", mode = "markers",
        key = ~plotly_id, source = "sc_tract",
        text = ~ paste0(
          "Tract: ", sub("Census Tract ", "", tract),
          "<br>", tract_x, ": ", round(x, 2),
          "<br>", input$sc_tract_y, ": ", round(y, 2)
        ),
        hoverinfo = "text",
        marker = list(color = "#8856a7", size = 9, opacity = 0.8)
      ) |>
        plotly::layout(
          xaxis = list(title = tract_x),
          yaxis = list(title = tract_y)
        ) |>
        plotly::event_register("plotly_click")
    })

    # tract map
    sc_tracts <- reactive({
      tracts <- listed_data()$data |>
      filter(variable == "Poverty Rate (%)") |>
      select(tract = short_name, neighborhood, ward)
        # adding ID for use in selecting tracts on map
      tracts <- tracts |>
        mutate(id = 1:nrow(tracts))
      return(tracts)
    })
    
    output$sc_tract_map <- renderLeaflet({
      leaflet(sc_tracts()) |>
        leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
        addPolygons(
          color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sc_tracts()$id
        )
    })
    
    # initializing sel_old as a reactive value so it can be updated within observe
    sel_old <- reactiveVal(NULL)
    
    observe({
      event <- input$sc_tract_map_shape_click
      
      sel <- sc_tracts() |>
        filter(id == event$id)
      
      leafletProxy("sc_tract_map") |>
        addPolygons(
          data = sel, group = "selected",
          color = "#be1e2e", weight = 3, fillColor = "#be1e2e", fillOpacity = 0.6,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel$id
        )
      
      selected_tract <- sel$tract
      
      plotly_tract <- plotly_data() |>
        filter(tract == selected_tract)
      
      # modifying restyle_colors to include new red point
      restyle_colors_modify <- restyle_colors()
      restyle_colors_modify[plotly_tract$plotly_row] <- "#be1e2e"
      restyle_colors(restyle_colors_modify)
      
      plotly::plotlyProxy("sc_tract_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_colors(), size = 9, opacity = 0.8))
        )
      
      sel_old(sel)
    }) |>
      bindEvent(input$sc_tract_map_shape_click)

    # click highlight
    observeEvent(plotly::event_data("plotly_click", source = "sc_tract"), {
      clicked_id <- plotly::event_data("plotly_click", source = "sc_tract")$key
      match_id <- as.numeric(gsub(" .*", "", clicked_id))
      clicked <- substr(clicked_id, nchar(match_id) + 2, nchar(clicked_id))
      
      sel <- sc_tracts() |> filter(tract == clicked)
      
      # modifying restyle_colors to include new red point
      restyle_colors_modify <- restyle_colors()
      restyle_colors_modify[match_id] <- "#be1e2e"
      restyle_colors(restyle_colors_modify)
      
      plotly::plotlyProxy("sc_tract_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_colors(), size = 9, opacity = 0.8))
        )
      
      leafletProxy("sc_tract_map") |>
        addPolygons(
          data = sel, group = "selected",
          color = "#be1e2e", weight = 3, fillColor = "#be1e2e", fillOpacity = 0.6,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel$id
        )
      
      sel_old(sel)
    })
    
    # tracts by ward
    observe({
      req(plotly_data())
      sel <- sc_tracts() |>
        filter(ward %in% input$sc_tract_wards)

      restyle_colors(ifelse(plotly_data()$tract %in% sel$tract, "#be1e2e", "#8856a7"))
      plotly::plotlyProxy("sc_tract_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_colors(), size = 9, opacity = 0.8))
        )

      m <- leafletProxy("sc_tract_map") |>
        clearShapes() |>
        addPolygons(
          data = sc_tracts(),
          color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sc_tracts()$id
        )
      if (nrow(sel) > 0) {
        m |>
          addPolygons(
            data = sel, group = "selected",
            color = "#be1e2e", weight = 3, fillColor = "#be1e2e", fillOpacity = 0.6,
            label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
            layerId = sel$id
          )
      }
    }) |>
      bindEvent(input$sc_tract_wards, ignoreNULL = FALSE, ignoreInit = TRUE)

    # empty ward box on reset
    observe({
      updateSelectizeInput(session, "sc_tract_wards", selected = character(0))
    }) |>
      bindEvent(input$sc_tract_x, input$sc_tract_y, input$clear_selection, ignoreInit = TRUE)

    # initializing plotly_school_data as a reactive value so it can be accessed and updated within reactive contexts
    plotly_school_data <- reactiveVal(NULL)
    
    # initializing restyle_school_colors as a reactive value so it can be accessed and updated within reactive contexts
    restyle_school_colors <- reactiveVal(NULL)
    
    # only one box at a time
    observeEvent(input$sc_shape_sector, {
      if (input$sc_shape_sector) updateCheckboxInput(session, "sc_shape_band", value = FALSE)
    })
    observeEvent(input$sc_shape_band, {
      if (input$sc_shape_band) updateCheckboxInput(session, "sc_shape_sector", value = FALSE)
    })

    # school scatter
    output$sc_school_plot <- plotly::renderPlotly({
      
      if (is.null(input$sc_school_x)) {
        school_x <- "Student Economic Disadvantage"
      } else {
        school_x <- input$sc_school_x
      }
      
      if (is.null(input$sc_school_y)) {
        school_y <- "Chronic Absenteeism Rates by School"
      } else {
        school_y <- input$sc_school_y
      }
      
      d <- listed_data()$school_scatter |>
        transmute(short_name,
          x = .data[[school_x]],
          y = .data[[school_y]]
        ) |>
        drop_na() |>
        left_join(listed_data()$school_groups, by = "short_name")
      req(nrow(d) > 0)
      
      d <- d |>
        mutate(plotly_row = 1:nrow(d)) |>
        mutate(plotly_id = paste(as.character(plotly_row), short_name))
      
      # which shapes
      shape_by <- if (input$sc_shape_sector) "school_sector" else if (input$sc_shape_band) "grade_band" else NULL
      shape_list <- c("circle", "square", "diamond", "triangle-up", "triangle-down", "cross", "x", "star", "pentagon")
      if (is.null(shape_by)) {
        groups <- character(0)
        d$group <- NA
        d$shape <- "circle"
      } else {
        groups <- sort(unique(na.omit(listed_data()$school_groups[[shape_by]])))
        d$group <- d[[shape_by]]
        d$shape <- shape_list[match(d$group, groups)]
        # no match = open circle
        d$shape[is.na(d$shape)] <- "circle-open"
      }
      
      plotly_school_data(d)
      
      # updating restyle colors according to the data
      restyle_school_colors(rep("#8856a7", nrow(d)))

      p <- plotly::plot_ly(
        d, x = ~x, y = ~y, type = "scatter", mode = "markers",
        key = ~plotly_id, source = "sc_school",
        text = ~ paste0(
          short_name,
          ifelse(is.na(group), "", paste0("<br>", group)),
          "<br>", school_x, ": ", round(x, 2),
          "<br>", school_y, ": ", round(y, 2)
        ),
        hoverinfo = "text", showlegend = FALSE,
        marker = list(color = "#8856a7", symbol = d$shape, size = 9, opacity = 0.8)
      )
      
      # legend, one empty trace per shape
      for (g in groups[groups %in% d$group]) {
        p <- p |>
          plotly::add_trace(
            x = list(NA), y = list(NA), type = "scatter", mode = "markers", inherit = FALSE,
            name = g, hoverinfo = "none", showlegend = TRUE,
            marker = list(color = "#8856a7", symbol = shape_list[match(g, groups)], size = 9)
          )
      }
      
      p |>
        plotly::layout(
          xaxis = list(title = input$sc_school_x),
          yaxis = list(title = input$sc_school_y)
        ) |>
        plotly::event_register("plotly_click")
      
    })

    # school map
    output$sc_school_map <- renderLeaflet({
      leaflet(listed_data()$school_points) |>
        leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
        # wards under points
        addMapPane("ward_pane", zIndex = 380) |>
        addCircleMarkers(
          radius = 5, color = "white", weight = 1, fillColor = "#8856a7", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = listed_data()$school_points$id
        )
    })
    
    # initializing sel_school_old as a reactive value so it can be updated within observe
    sel_school_old <- reactiveVal(NULL)
    
    # click one school
    observe({
      event <- input$sc_school_map_marker_click
      
      
      sel_school <- listed_data()$school_points |>
        filter(id == event$id)
      
      
      leafletProxy("sc_school_map") |>
        addCircleMarkers(
          data = sel_school, group = "selected",
          radius = 5, color = "white", weight = 1, fillColor = "#be1e2e", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel_school$id
        )
      
      selected_school <- sel_school$short_name
      
      plotly_school <- plotly_school_data() |>
        filter(short_name == selected_school)
      
      # modifying restyle_school_colors to include new red point
      restyle_school_colors_modify <- restyle_school_colors()
      restyle_school_colors_modify[plotly_school$plotly_row] <- "#be1e2e"
      restyle_school_colors(restyle_school_colors_modify)
      
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "restyle",
          list("marker.color" = list(restyle_school_colors())), list(0)
        )
      
      sel_school_old(sel_school)
    }) |>
      bindEvent(input$sc_school_map_marker_click)
    
    # schools by ward
    observe({
      req(plotly_school_data())
      sel <- listed_data()$school_points |>
        filter(ward %in% input$sc_school_wards)
      
      restyle_school_colors(ifelse(plotly_school_data()$short_name %in% sel$short_name, "#be1e2e", "#8856a7"))
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "restyle",
          list("marker.color" = list(restyle_school_colors())), list(0)
        )
      
      m <- leafletProxy("sc_school_map") |>
        clearShapes() |>
        clearMarkers() |>
        addCircleMarkers(
          data = listed_data()$school_points,
          radius = 5, color = "white", weight = 1, fillColor = "#8856a7", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = listed_data()$school_points$id
        )
      if (nrow(sel) > 0) {
        m |>
          addPolygons(
            data = filter(listed_data()$wards_projected, ward %in% input$sc_school_wards),
            color = "grey", weight = 1, fillColor = "grey", fillOpacity = 0.1,
            label = ~ward, layerId = ~ward,
            options = pathOptions(pane = "ward_pane")
          ) |>
          addCircleMarkers(
            data = sel, group = "selected",
            radius = 5, color = "white", weight = 1, fillColor = "#be1e2e", fillOpacity = 0.8,
            label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
            layerId = sel$id
          )
      }
    }) |>
      bindEvent(input$sc_school_wards, ignoreNULL = FALSE, ignoreInit = TRUE)

    # click a ward to unpick it
    observe({
      updateSelectizeInput(session, "sc_school_wards", selected = setdiff(input$sc_school_wards, input$sc_school_map_shape_click$id))
    }) |>
      bindEvent(input$sc_school_map_shape_click)

    # empty ward box on reset
    observe({
      updateSelectizeInput(session, "sc_school_wards", selected = character(0))
    }) |>
      bindEvent(input$sc_school_x, input$sc_school_y, input$sc_shape_sector, input$sc_shape_band, input$clear_school_selection, ignoreInit = TRUE)

    # school highlight
    observeEvent(plotly::event_data("plotly_click", source = "sc_school"), {
      clicked_id <- plotly::event_data("plotly_click", source = "sc_school")$key
      match_id <- as.numeric(gsub(" .*", "", clicked_id))
      clicked <- substr(clicked_id, nchar(match_id) + 2, nchar(clicked_id))
      
      sel_school <- listed_data()$school_points |> filter(short_name == clicked)
      
      # modifying restyle_colors to include new red point
      restyle_school_colors_modify <- restyle_school_colors()
      restyle_school_colors_modify[match_id] <- "#be1e2e"
      restyle_school_colors(restyle_school_colors_modify)
      
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "restyle",
          list("marker.color" = list(restyle_school_colors())), list(0)
        )

      leafletProxy("sc_school_map") |>
        addCircleMarkers(
          data = sel_school, group = "selected",
          radius = 5, color = "white", weight = 1, fillColor = "#be1e2e", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel_school$id
        )
      
      sel_school_old(sel_school)
    })
    
    # resetting map if needed when x or y is changed, or when selection is cleared
    observe({
        
      if (!(is.null(sel_old()))) {
      
        leafletProxy("sc_tract_map") |>
        clearGroup("selected") |>
        addPolygons(data = sel_old(),
                    color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                    label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
                    layerId = sel_old()$id
        )
      }
    }) |>
      bindEvent(input$sc_tract_x, input$sc_tract_y, input$clear_selection, ignoreInit = TRUE)
    
    # resetting graph when selection is cleared
    observe({
      restyle_colors(rep("#8856a7", nrow(plotly_data())))
      
      plotly::plotlyProxy("sc_tract_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_colors(), size = 9, opacity = 0.8))
        )
    }) |>
      bindEvent(input$clear_selection)
    
    # resetting map if needed when x or y is changed, or when selection is cleared
    observe({
      
      if (!(is.null(sel_school_old()))) {
      
      leafletProxy("sc_school_map") |>
        clearGroup("selected") |>
        addCircleMarkers(
          data = sel_school_old(),
          radius = 5, color = "white", weight = 1, fillColor = "#8856a7", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel_school_old()$id
        )
      }
    }) |>
      bindEvent(input$sc_school_x, input$sc_school_y, input$sc_shape_sector, input$sc_shape_band, input$clear_school_selection, ignoreInit = TRUE)
    
    # resetting graph when selection is cleared
    observe({
      restyle_school_colors(rep("#8856a7", nrow(plotly_school_data())))
      
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "restyle",
          list("marker.color" = list(restyle_school_colors())), list(0)
        )
    }) |>
      bindEvent(input$clear_school_selection)

    # splits a label onto two lines
    wrap2 <- function(x) {
      spaces <- gregexpr(" ", x)[[1]]
      cut <- spaces[which.min(abs(spaces - nchar(x) / 2))]
      paste0(substr(x, 1, cut - 1), "<br>", substr(x, cut + 1, nchar(x)))
    }

    # room for two-line x labels
    ax <- list(automargin = TRUE, title = list(standoff = 10))

    # tract matrix
    output$spm_tract_plot <- plotly::renderPlotly({
      req(input$spm_tract_n)
      vars <- c(input$spm_tract_1, input$spm_tract_2, input$spm_tract_3, input$spm_tract_4)[1:as.numeric(input$spm_tract_n)]
      req(all(vars != ""))
      d <- listed_data()$data |>
        st_drop_geometry() |>
        filter(variable %in% vars) |>
        select(short_name, variable, estimate) |>
        pivot_wider(names_from = variable, values_from = estimate, values_fn = mean)
      plotly::plot_ly(
        type = "splom",
        dimensions = lapply(vars, function(v) list(label = wrap2(v), values = d[[v]])),
        text = d$short_name,
        marker = list(color = "#8856a7", size = 6),
        showupperhalf = FALSE, diagonal = list(visible = FALSE)
      ) |>
        plotly::layout(dragmode = "lasso", xaxis = ax, xaxis2 = ax, xaxis3 = ax)
    })

    # school matrix, one trace per sector
    output$spm_school_plot <- plotly::renderPlotly({
      req(input$spm_school_n)
      vars <- c(input$spm_school_1, input$spm_school_2, input$spm_school_3, input$spm_school_4)[1:as.numeric(input$spm_school_n)]
      req(all(vars != ""))
      d <- listed_data()$school_scatter |>
        left_join(listed_data()$school_groups, by = "short_name") |>
        filter(!is.na(school_sector))
      p <- plotly::plot_ly()
      for (s in sort(unique(d$school_sector))) {
        ds <- filter(d, school_sector == s)
        p <- p |>
          plotly::add_trace(
            type = "splom", name = s,
            dimensions = lapply(vars, function(v) list(label = wrap2(v), values = ds[[v]])),
            text = ds$short_name,
            marker = list(size = 6),
            showupperhalf = FALSE, diagonal = list(visible = FALSE)
          )
      }
      p |>
        plotly::layout(dragmode = "lasso", xaxis = ax, xaxis2 = ax, xaxis3 = ax)
    })
    
    # 4.1.7 Mockup Clusters Tab ----
    
    
    # data needed for this portion of the server
    
      
    # Wizard Navigation
    
    switch_page <- function(i) {
      updateTabsetPanel(session, inputId = "wizard", selected = paste0("page_", i))
    }
    
    observeEvent(input$page_1_next, switch_page(2))
    observeEvent(input$page_2_prev, switch_page(1))
    observeEvent(input$page_2_next, switch_page(3))
    observeEvent(input$page_3_prev, switch_page(2))
    observeEvent(input$page_3_next, switch_page(4))
    observeEvent(input$page_4_prev, switch_page(3))
    observeEvent(input$page_4_next, switch_page(5))
    observeEvent(input$page_5_prev, switch_page(4))
    observeEvent(input$page_5_next, switch_page(6))
    observeEvent(input$page_6_prev, switch_page(5))
  
    
    # Shared Reactive Data  
      clusters_data <- reactive ({
        d <- listed_data()$pts 
        if (input$cluster_var != "All Clusters"){
          selected_cluster <- as.numeric(
            gsub("Cluster ", "", input$cluster_var)
          ) -1
          d <- d |>
            filter(cluster == selected_cluster)
        }
        d
      })
      
      cluster1_data <- reactive ({
        listed_data()$pts |>
        filter(cluster == 0)
      
      })
      
      cluster2_data <- reactive ({
        listed_data()$pts |>
          filter(cluster == 1)
      })
      
      cluster3_data <- reactive({
        listed_data()$pts |>
          filter(cluster == 2)
      })
      
      cluster4_data <- reactive({
        listed_data()$pts |>
          filter(cluster == 3)
      })
      
      
      # Page 1 Outputs
      
      output$cluster_details <- renderUI({
        extra_info <- switch(
          input$cluster_var,
          "Cluster 1" = tagList(
            p("Schools with comparatively diverse racial and ethnic populations, substantial Hispanic and English learner enrollment, and lower economic disdvantage than the other clusters.")),
          "Cluster 2" = tagList(
            p("Predominately Black/African-American student body with relatively high economic disadvantage, the highes disability enrollemnt, and the highest overage enrollment among clusters.")),
          "Cluster 3" = tagList(
            p("Predominately Black/African-American student body with high economic disadvantage, relatively low English learn enrollment, and lower disability and overage enrollment than cluster 2.")
          ),
          "Cluster 4" = tagList(
            p("Schools with the highest percentage of Black/African-American enrollment, highest average of economic disadvanage, alongside comparatively low Hispanic, White, and English learner enrollment.")
          ),
          "All Clusters" = tagList(
            p("All D.C. Schools.")
          ))
        tagList(
          br(),
          tags$b(paste0("You selected ", input$cluster_var,":")),
          extra_info
        )
        
      })
      
      # Page 1 Outputs
      
      output$clusters_map <- renderLeaflet({
        d <- clusters_data()
      
        leaflet(d) |>
         addProviderTiles("Stadia.StamenTonerLite") |>
          addCircleMarkers(
            radius      = 5,
            weight      = 1,
            fillColor   = ~ unname(cluster_colors[as.character(cluster)]),
            fillOpacity = 0.8,
            label       = ~ paste0("School: ", SCHOOL_NAM, " | Cluster: ", cluster + 1),
            layerId     = ~ SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors   = unname(cluster_colors),
            labels   = paste("Cluster", 1:4),
           title    = "Cluster Assignments",
            opacity  = 0.9
          )
      })
      
      
      # Page 2 Outputs:----
      
      output$cluster_details2 <- renderUI({
        extra_info <- switch(
          input$cluster_var,
          "Cluster 1" = tagList(
            p("Schools with comparatively diverse racial and ethnic populations, substantial Hispanic and English learner enrollment, and lower economic disdvantage than the other clusters.")),
          "Cluster 2" = tagList(
            p("Predominately Black/African-American student body with relatively high economic disadvantage, the highes disability enrollemnt, and the highest overage enrollment among clusters.")),
          "Cluster 3" = tagList(
            p("Predominately Black/African-American student body with high economic disadvantage, relatively low English learn enrollment, and lower disability and overage enrollment than cluster 2.")
          ),
          "Cluster 4" = tagList(
            p("Schools with the highest percentage of Black/African-American enrollment, highest average of economic disadvanage, alongside comparatively low Hispanic, White, and English learner enrollment.")
          ),
          "All Clusters" = tagList(
            p("All D.C. Schools.")
          ))
        tagList(
          br(),
          tags$b(paste0("You selected ", input$cluster_var,":")),
          extra_info
        )
        
      })
      
      # Demographic summary statistics
      output$demographic_summary <- renderTable({
        summary_stats_cluster(clusters_data(), demographic_var_clustering)
      })
      
      # School-level summary statistics
      output$school_summary <- renderTable({
        summary_stats_cluster(clusters_data(), school_var_clustering)
      })
      
      # Page 3 Outputs ----
      
      output$cluster1_schoolsummary <- renderTable(
        summary_stats_cluster(cluster1_data(), school_var_clustering)
      )
      
      # COPIED FROM ALICE's CODE - INTERACTIVE PLOT + MAP 
      
      
      base_col <- "#8856a7"
      sel_col  <- "#be1e2e"
      
      # Cluster 1 schools only (cluster == 0 in the data)
      c1_pts <- reactive({
        listed_data()$pts |> 
          filter(cluster == 0)
      })
      
      
      selected_c1 <- reactiveVal(character(0))
      
      point_colors <- function(school_names, selected) {
        ifelse(school_names %in% selected, sel_col, base_col)
      }
      
      
      c1_plot_data <- reactive({
        req(input$clustering_school_y)
        c1_pts() |>
          sf::st_drop_geometry() |>
          transmute(SCHOOL_NAM, y = .data[[input$clustering_school_y]]) |>
          drop_na() |>
          arrange(desc(y))
      })
      
      
      add_c1_markers <- function(map, d, selected) {
        map |>
          addCircleMarkers(
            data = d,
            radius = 5, color = "white", weight = 1,
            fillColor = point_colors(d$SCHOOL_NAM, selected),
            fillOpacity = 0.8,
            label = ~ paste0("School: ", SCHOOL_NAM, " | Cluster: ", cluster + 1),
            layerId = ~SCHOOL_NAM
          )
      }
      
      
      output$cluster1_plot <- plotly::renderPlotly({
        d <- c1_plot_data()
        
        plotly::plot_ly(
          d, x = ~SCHOOL_NAM, y = ~y, type = "scatter",
          key = ~SCHOOL_NAM, source = "c1_school",
          hovertext = ~ paste0(SCHOOL_NAM, "<br>", var_label(input$clustering_school_y), ": ", round(y, 2)),
          hoverinfo = "text",
          marker = list(color = point_colors(d$SCHOOL_NAM, isolate(selected_c1())),
                        opacity = 0.8)
        ) |>
          plotly::layout(
            xaxis = list(title = "School", showticklabels = FALSE,
                         categoryorder = "array", categoryarray = d$SCHOOL_NAM),
            yaxis = list(title = var_label(input$clustering_school_y))
          ) |>
          plotly::event_register("plotly_click")
      })
      
      output$cluster1_map <- renderLeaflet({
        leaflet(c1_pts()) |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          add_c1_markers(c1_pts(), character(0))
      })
      
      
      toggle_school <- function(nm) {
        cur <- selected_c1()
        selected_c1(if (nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      observeEvent(
        plotly::event_data("plotly_click", source = "c1_school", priority = "event"), {
          clicked <- plotly::event_data("plotly_click", source = "c1_school",
                                        priority = "event")$key
          toggle_school(clicked)
        })
      
      observeEvent(input$cluster1_map_marker_click, {
        toggle_school(input$cluster1_map_marker_click$id)
      })
      
      observeEvent(input$clear_school_selection_c1, {
        selected_c1(character(0))
      })
      
      
      observe({
        d <- c1_plot_data()
        plotly::plotlyProxy("cluster1_plot") |>
          plotly::plotlyProxyInvoke(
            method = "update",
            list(marker = list(color = point_colors(d$SCHOOL_NAM, selected_c1()),
                               opacity = 0.8))
          )
      }) |>
        bindEvent(selected_c1(), ignoreInit = TRUE)
      
      observe({
        leafletProxy("cluster1_map") |>
          clearMarkers() |>
          add_c1_markers(c1_pts(), selected_c1())
      }) |>
        bindEvent(selected_c1(), ignoreInit = TRUE)
      
      # OUTPERFORMANCE SIDE BY SIDE: TABLE AND MAP ----
      
      lower_score_better <- c(
        "Chronically.Absent..K.12.",
        "Chronically.Truant..Compulsory.Age."
      )
      
      highlight_col <- "#8856a7"
      normal_col    <- "#bdbdbd"
      
      
      c1_outperformance_data <- reactive({
        req(input$clustering_school_y)
        v <- input$clustering_school_y
        
        d <- listed_data()$pts |>
          filter(cluster == 0) |>
          mutate(value = .data[[v]]) |>
          filter(!is.na(value))
        
        avg <- mean(d$value)
        
        d |>
          mutate(
            avg    = avg,
            better = if (v %in% lower_score_better) value < avg else value > avg
          )
      })   
      
      selected_schools <- reactiveVal(character(0))
      
      toggle_outperformer <- function(nm) {
        cur <- selected_schools()
        selected_schools(if(nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      draw_c1_outperformance_map <- function(map, d, v, sel_names = character(0)) {
        map <- map |>
          clearMarkers() |>
          clearControls() |>
          addCircleMarkers(
            data = d,
            radius      = ~ ifelse(better, 7, 4),
            color       = "white", weight = 1,
            fillColor   = ~ ifelse(better, highlight_col, normal_col),
            fillOpacity = ~ ifelse(better, 0.9, 0.6),
            label = ~ paste0(
              SCHOOL_NAM, " | ", var_label(v), ": ", round(value, 2),
              " (avg: ", round(avg, 2), ")"
            ),
            layerId = ~SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors   = c(highlight_col, normal_col),
            labels   = c(paste0("Better than average (", sum(d$better), ")"),
                         paste0("Not better (", sum(!d$better), ")")),
            title    = gsub("\n", "<br>", stringr::str_wrap(var_label(v), 28)),
            opacity  = 0.9
          )
        
        sel <- d |>
          filter(SCHOOL_NAM %in% sel_names)
        if (nrow(sel) > 0){
          map <- map |>
            addCircleMarkers(
              data = sel,
              radius = 12,
              color = "#be1e2e",
              weight = 3,
              fill = FALSE,
              options = pathOptions(interactive = FALSE)
            )
        }
        map
      }   
      
      
      output$cluster1_outperformance_map <- renderLeaflet({
        d <- isolate(c1_outperformance_data())
        
        leaflet() |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          draw_c1_outperformance_map(d, isolate(input$clustering_school_y), isolate(selected_schools()))
      })
      
      observe({
        leafletProxy("cluster1_outperformance_map") |>
          draw_c1_outperformance_map(
            c1_outperformance_data(), 
            input$clustering_school_y,
            selected_schools())
      }) |>
        bindEvent(input$clustering_school_y, selected_schools(), ignoreInit = TRUE)
      
      
      # adding a list of the school names that outperform ----
      
      
      
      c1_outperformance_table <- reactive({
        v <- input$clustering_school_y
        c1_outperformance_data() |>
          sf::st_drop_geometry() |>
          filter(better) |>
          arrange(if (v %in% lower_score_better) value else desc(value)) |>
          transmute(School = SCHOOL_NAM, !!var_label(v) := value)
      })
      
      
      output$cluster1_outperformers <- DT::renderDT({
        DT::datatable(
          c1_outperformance_table(),
          selection = "multiple",
          rownames  = FALSE,
          options   = list(pageLength = 10)
        ) |>
          DT::formatRound(columns = 2, digits = 2)
      })
      
      table_proxy <- DT::dataTableProxy("cluster1_outperformers")
      
      
      observeEvent(input$cluster1_outperformance_map_marker_click, {
        toggle_outperformer(input$cluster1_outperformance_map_marker_click$id)
      })
      
      
      observeEvent(input$cluster1_outperformers_rows_selected, ignoreNULL = FALSE, ignoreInit = TRUE, {
        tbl  <- c1_outperformance_table()
        rows <- input$cluster1_outperformers_rows_selected
        rows <- rows[rows <= nrow(tbl)]          # guard against stale row numbers
        cur  <- selected_schools()
        
        new <- union(setdiff(cur, tbl$School), tbl$School[rows])
        if (!setequal(new, cur)) selected_schools(new)
      })
      
      observeEvent(selected_schools(), ignoreInit = TRUE, {
        rows <- which(c1_outperformance_table()$School %in% selected_schools())
        DT::selectRows(table_proxy, if (length(rows) == 0) NULL else rows)
      })
      
      
      observeEvent(input$clear_outperformers_selection, selected_schools(character(0)))
      observeEvent(input$clustering_school_y, selected_schools(character(0)), ignoreInit = TRUE)
      
      
      
      # adding table that contains all the schools outperforming by 3 or more measures
      
      # minimum number of measures a school must beat the average on
      min_measures <- 3
      
      c1_multi_data <- reactive({
        vars <- unname(school_var_clustering)
        
        d <- listed_data()$pts |>
          filter(cluster == 0) |>
          sf::st_drop_geometry()
        
        flags <- sapply(vars, function(v) {
          x   <- d[[v]]
          avg <- mean(x, na.rm = TRUE)
          if (v %in% lower_score_better) x < avg else x > avg
        })
        colnames(flags) <- vars
        
        d |>
          transmute(
            School = SCHOOL_NAM,
            `Measures Outperforming:` = as.integer(rowSums(flags, na.rm = TRUE)),
            `Which Measures:` = apply(flags, 1, function(r) {
              paste(var_label(vars[which(r)]), collapse = "; ")
            })
          )
      })
      
      output$cluster1_mutlti_outperformers <- renderTable({
        c1_multi_data() |>
          filter(`Measures Outperforming:` >= min_measures) |>
          arrange(desc(`Measures Outperforming:`), School)
      })
      
      
      
      
      
      
      
      
      
      
      
      # page 4 server section ----
      
      output$cluster2_schoolsummary <- renderTable(
        summary_stats_cluster(cluster2_data(), school_var_clustering)
      )
      
      # COPIED FROM ALICE's CODE - INTERACTIVE PLOT + MAP 
      

      
      # Cluster 1 schools only (cluster == 0 in the data)
      c2_pts <- reactive({
        listed_data()$pts |> 
          filter(cluster == 1)
      })
      
      
      selected_c2 <- reactiveVal(character(0))
      
      
      c2_plot_data <- reactive({
        req(input$clustering_school_y_c2)
        c2_pts() |>
          sf::st_drop_geometry() |>
          transmute(SCHOOL_NAM, y = .data[[input$clustering_school_y_c2]]) |>
          drop_na() |>
          arrange(desc(y))
      })
      
      
      add_c2_markers <- function(map, d, selected) {
        map |>
          addCircleMarkers(
            data = d,
            radius = 5, color = "white", weight = 1,
            fillColor = point_colors(d$SCHOOL_NAM, selected),
            fillOpacity = 0.8,
            label = ~ paste0("School: ", SCHOOL_NAM, " | Cluster: ", cluster + 1),
            layerId = ~SCHOOL_NAM
          )
      }
      
      
      output$cluster2_plot <- plotly::renderPlotly({
        d <- c2_plot_data()
        
        plotly::plot_ly(
          d, x = ~SCHOOL_NAM, y = ~y, type = "scatter",mode = "markers",
          key = ~SCHOOL_NAM, source = "c2_school",
          hovertext = ~ paste0(SCHOOL_NAM, "<br>", var_label(input$clustering_school_y_c2), ": ", round(y, 2)),
          hoverinfo = "text",
          marker = list(color = point_colors(d$SCHOOL_NAM, isolate(selected_c2())),
                        opacity = 0.8)
        ) |>
          plotly::layout(
            xaxis = list(title = "School", showticklabels = FALSE,
                         categoryorder = "array", categoryarray = d$SCHOOL_NAM),
            yaxis = list(title = var_label(input$clustering_school_y_c2))
          ) |>
          plotly::event_register("plotly_click")
      })
      
      output$cluster2_map <- renderLeaflet({
        leaflet(c2_pts()) |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          add_c2_markers(c2_pts(), character(0))
      })
      
      
      toggle_c2 <- function(nm) {
        cur <- selected_c2()
        selected_c2(if (nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      observeEvent(
        plotly::event_data("plotly_click", source = "c2_school", priority = "event"), {
          clicked <- plotly::event_data("plotly_click", source = "c2_school",
                                        priority = "event")$key
          toggle_c2(clicked)
        })
      
      observeEvent(input$cluster2_map_marker_click, {
        toggle_c2(input$cluster2_map_marker_click$id)
      })
      
      observeEvent(input$clear_school_selection_c2, {
        selected_c2(character(0))
      })
      
      
      observe({
        d <- c2_plot_data()
        plotly::plotlyProxy("cluster2_plot") |>
          plotly::plotlyProxyInvoke(
            method = "update",
            list(marker = list(color = point_colors(d$SCHOOL_NAM, selected_c2()),
                               opacity = 0.8))
          )
      }) |>
        bindEvent(selected_c2(), ignoreInit = TRUE)
      
      observe({
        leafletProxy("cluster2_map") |>
          clearMarkers() |>
          add_c2_markers(c2_pts(), selected_c2())
      }) |>
        bindEvent(selected_c2(), ignoreInit = TRUE)
      
      # OUTPERFORMANCE SIDE BY SIDE: TABLE AND MAP ---
      
      
      c2_outperformance_data <- reactive({
        req(input$clustering_school_y_c2)
        v <- input$clustering_school_y_c2
        
        d <- listed_data()$pts |>
          filter(cluster == 1) |>
          mutate(value = .data[[v]]) |>
          filter(!is.na(value))
        
        avg <- mean(d$value)
        
        d |>
          mutate(
            avg    = avg,
            better = if (v %in% lower_score_better) value < avg else value > avg
          )
      })   
      
      selected_schools_c2 <- reactiveVal(character(0))
      
      toggle_outperformer_c2 <- function(nm) {
        cur <- selected_schools_c2()
        selected_schools_c2(if(nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      draw_c2_outperformance_map <- function(map, d, v, sel_names = character(0)) {
        map <- map |>
          clearMarkers() |>
          clearControls() |>
          addCircleMarkers(
            data = d,
            radius      = ~ ifelse(better, 7, 4),
            color       = "white", weight = 1,
            fillColor   = ~ ifelse(better, highlight_col, normal_col),
            fillOpacity = ~ ifelse(better, 0.9, 0.6),
            label = ~ paste0(
              SCHOOL_NAM, " | ", var_label(v), ": ", round(value, 2),
              " (avg: ", round(avg, 2), ")"
            ),
            layerId = ~SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors   = c(highlight_col, normal_col),
            labels   = c(paste0("Better than average (", sum(d$better), ")"),
                         paste0("Not better (", sum(!d$better), ")")),
            title    = gsub("\n", "<br>", stringr::str_wrap(var_label(v), 28)),
            opacity  = 0.9
          )
        
        sel <- d |>
          filter(SCHOOL_NAM %in% sel_names)
        if (nrow(sel) > 0){
          map <- map |>
            addCircleMarkers(
              data = sel,
              radius = 12,
              color = "#be1e2e",
              weight = 3,
              fill = FALSE,
              options = pathOptions(interactive = FALSE)
            )
        }
        map
      }   
      
      
      output$cluster2_outperformance_map <- renderLeaflet({
        d <- isolate(c2_outperformance_data())
        
        leaflet() |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          draw_c2_outperformance_map(d, isolate(input$clustering_school_y_c2), isolate(selected_schools_c2()))
      })
      
      observe({
        leafletProxy("cluster2_outperformance_map") |>
          draw_c2_outperformance_map(
            c2_outperformance_data(), 
            input$clustering_school_y_c2,
            selected_schools_c2())
      }) |>
        bindEvent(input$clustering_school_y_c2, selected_schools_c2(), ignoreInit = TRUE)
      
      
      # adding a list of the school names that outperform ----
      
      
      
      c2_outperformance_table <- reactive({
        v <- input$clustering_school_y_c2
        c2_outperformance_data() |>
          sf::st_drop_geometry() |>
          filter(better) |>
          arrange(if (v %in% lower_score_better) value else desc(value)) |>
          transmute(School = SCHOOL_NAM, !!var_label(v) := value)
      })
      
      
      output$cluster2_outperformers <- DT::renderDT({
        DT::datatable(
          c2_outperformance_table(),
          selection = "multiple",
          rownames  = FALSE,
          options   = list(pageLength = 10)
        ) |>
          DT::formatRound(columns = 2, digits = 2)
      })
      
      table_proxy_c2 <- DT::dataTableProxy("cluster2_outperformers")
      
      
      observeEvent(input$cluster2_outperformance_map_marker_click, {
        toggle_outperformer_c2(input$cluster2_outperformance_map_marker_click$id)
      })
      
      
      observeEvent(input$cluster2_outperformers_rows_selected, ignoreNULL = FALSE, ignoreInit = TRUE, {
        tbl  <- c2_outperformance_table()
        rows <- input$cluster2_outperformers_rows_selected
        rows <- rows[rows <= nrow(tbl)]         
        cur  <- selected_schools_c2()
        
        new <- union(setdiff(cur, tbl$School), tbl$School[rows])
        if (!setequal(new, cur)) selected_schools_c2(new)
      })
      
      observeEvent(selected_schools_c2(), ignoreInit = TRUE, {
        rows <- which(c2_outperformance_table()$School %in% selected_schools_c2())
        DT::selectRows(table_proxy_c2, if (length(rows) == 0) NULL else rows)
      })
      
      
      observeEvent(input$clear_outperformers_selection_c2, selected_schools_c2(character(0)))
      observeEvent(input$clustering_school_y_c2, selected_schools_c2(character(0)), ignoreInit = TRUE)
      
      
      
      # adding table that contains all the schools outperforming by 3 or more measures
      
      # minimum number of measures a school must beat the average on
      min_measures <- 3
      
      c2_multi_data <- reactive({
        vars <- unname(school_var_clustering)
        
        d <- listed_data()$pts |>
          filter(cluster == 1) |>
          sf::st_drop_geometry()
        
        flags <- sapply(vars, function(v) {
          x   <- d[[v]]
          avg <- mean(x, na.rm = TRUE)
          if (v %in% lower_score_better) x < avg else x > avg
        })
        colnames(flags) <- vars
        
        d |>
          transmute(
            School = SCHOOL_NAM,
            `Measures Outperforming:` = as.integer(rowSums(flags, na.rm = TRUE)),
            `Which Measures:` = apply(flags, 1, function(r) {
              paste(var_label(vars[which(r)]), collapse = "; ")
            })
          )
      })
      
      output$cluster2_mutlti_outperformers <- renderTable({
        c2_multi_data() |>
          filter(`Measures Outperforming:` >= min_measures) |>
          arrange(desc(`Measures Outperforming:`), School)
      })
   
      # page 5 ====
      
      output$cluster3_schoolsummary <- renderTable(
        summary_stats_cluster(cluster3_data(), school_var_clustering)
      )
      
      # COPIED FROM ALICE's CODE - INTERACTIVE PLOT + MAP 
      
      
      
      # Cluster 1 schools only (cluster == 0 in the data)
      c3_pts <- reactive({
        listed_data()$pts |> 
          filter(cluster == 2)
      })
      
      
      selected_c3 <- reactiveVal(character(0))
      
      
      c3_plot_data <- reactive({
        req(input$clustering_school_y_c3)
        c3_pts() |>
          sf::st_drop_geometry() |>
          transmute(SCHOOL_NAM, y = .data[[input$clustering_school_y_c3]]) |>
          drop_na() |>
          arrange(desc(y))
      })
      
      
      add_c3_markers <- function(map, d, selected) {
        map |>
          addCircleMarkers(
            data = d,
            radius = 5, color = "white", weight = 1,
            fillColor = point_colors(d$SCHOOL_NAM, selected),
            fillOpacity = 0.8,
            label = ~ paste0("School: ", SCHOOL_NAM, " | Cluster: ", cluster + 1),
            layerId = ~SCHOOL_NAM
          )
      }
      
      
      output$cluster3_plot <- plotly::renderPlotly({
        d <- c3_plot_data()
        
        plotly::plot_ly(
          d, x = ~SCHOOL_NAM, y = ~y, type = "scatter",mode = "markers",
          key = ~SCHOOL_NAM, source = "c3_school",
          hovertext = ~ paste0(SCHOOL_NAM, "<br>", var_label(input$clustering_school_y_c3), ": ", round(y, 2)),
          hoverinfo = "text",
          marker = list(color = point_colors(d$SCHOOL_NAM, isolate(selected_c3())),
                        opacity = 0.8)
        ) |>
          plotly::layout(
            xaxis = list(title = "School", showticklabels = FALSE,
                         categoryorder = "array", categoryarray = d$SCHOOL_NAM),
            yaxis = list(title = var_label(input$clustering_school_y_c3))
          ) |>
          plotly::event_register("plotly_click")
      })
      
      output$cluster3_map <- renderLeaflet({
        leaflet(c3_pts()) |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          add_c3_markers(c3_pts(), character(0))
      })
      
      
      toggle_c3 <- function(nm) {
        cur <- selected_c3()
        selected_c3(if (nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      observeEvent(
        plotly::event_data("plotly_click", source = "c3_school", priority = "event"), {
          clicked <- plotly::event_data("plotly_click", source = "c3_school",
                                        priority = "event")$key
          toggle_c3(clicked)
        })
      
      observeEvent(input$cluster3_map_marker_click, {
        toggle_c3(input$cluster3_map_marker_click$id)
      })
      
      observeEvent(input$clear_school_selection_c3, {
        selected_c3(character(0))
      })
      
      
      observe({
        d <- c3_plot_data()
        plotly::plotlyProxy("cluster3_plot") |>
          plotly::plotlyProxyInvoke(
            method = "update",
            list(marker = list(color = point_colors(d$SCHOOL_NAM, selected_c3()),
                               opacity = 0.8))
          )
      }) |>
        bindEvent(selected_c3(), ignoreInit = TRUE)
      
      observe({
        leafletProxy("cluster3_map") |>
          clearMarkers() |>
          add_c3_markers(c3_pts(), selected_c3())
      }) |>
        bindEvent(selected_c3(), ignoreInit = TRUE)
      
      # OUTPERFORMANCE SIDE BY SIDE: TABLE AND MAP ---
      
      
      c3_outperformance_data <- reactive({
        req(input$clustering_school_y_c3)
        v <- input$clustering_school_y_c3
        
        d <- listed_data()$pts |>
          filter(cluster == 2) |>
          mutate(value = .data[[v]]) |>
          filter(!is.na(value))
        
        avg <- mean(d$value)
        
        d |>
          mutate(
            avg    = avg,
            better = if (v %in% lower_score_better) value < avg else value > avg
          )
      })   
      
      selected_schools_c3 <- reactiveVal(character(0))
      
      toggle_outperformer_c3 <- function(nm) {
        cur <- selected_schools_c3()
        selected_schools_c3(if(nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      draw_c3_outperformance_map <- function(map, d, v, sel_names = character(0)) {
        map <- map |>
          clearMarkers() |>
          clearControls() |>
          addCircleMarkers(
            data = d,
            radius      = ~ ifelse(better, 7, 4),
            color       = "white", weight = 1,
            fillColor   = ~ ifelse(better, highlight_col, normal_col),
            fillOpacity = ~ ifelse(better, 0.9, 0.6),
            label = ~ paste0(
              SCHOOL_NAM, " | ", var_label(v), ": ", round(value, 2),
              " (avg: ", round(avg, 2), ")"
            ),
            layerId = ~SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors   = c(highlight_col, normal_col),
            labels   = c(paste0("Better than average (", sum(d$better), ")"),
                         paste0("Not better (", sum(!d$better), ")")),
            title    = gsub("\n", "<br>", stringr::str_wrap(var_label(v), 28)),
            opacity  = 0.9
          )
        
        sel <- d |>
          filter(SCHOOL_NAM %in% sel_names)
        if (nrow(sel) > 0){
          map <- map |>
            addCircleMarkers(
              data = sel,
              radius = 12,
              color = "#be1e2e",
              weight = 3,
              fill = FALSE,
              options = pathOptions(interactive = FALSE)
            )
        }
        map
      }   
      
      
      output$cluster3_outperformance_map <- renderLeaflet({
        d <- isolate(c3_outperformance_data())
        
        leaflet() |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          draw_c3_outperformance_map(d, isolate(input$clustering_school_y_c3), isolate(selected_schools_c3()))
      })
      
      observe({
        leafletProxy("cluster3_outperformance_map") |>
          draw_c3_outperformance_map(
            c3_outperformance_data(), 
            input$clustering_school_y_c3,
            selected_schools_c3())
      }) |>
        bindEvent(input$clustering_school_y_c3, selected_schools_c3(), ignoreInit = TRUE)
      
      
      # adding a list of the school names that outperform ----
      
      
      
      c3_outperformance_table <- reactive({
        v <- input$clustering_school_y_c3
        c3_outperformance_data() |>
          sf::st_drop_geometry() |>
          filter(better) |>
          arrange(if (v %in% lower_score_better) value else desc(value)) |>
          transmute(School = SCHOOL_NAM, !!var_label(v) := value)
      })
      
      
      output$cluster3_outperformers <- DT::renderDT({
        DT::datatable(
          c3_outperformance_table(),
          selection = "multiple",
          rownames  = FALSE,
          options   = list(pageLength = 10)
        ) |>
          DT::formatRound(columns = 2, digits = 2)
      })
      
      table_proxy_c3 <- DT::dataTableProxy("cluster3_outperformers")
      
      
      observeEvent(input$cluster3_outperformance_map_marker_click, {
        toggle_outperformer_c3(input$cluster3_outperformance_map_marker_click$id)
      })
      
      
      observeEvent(input$cluster3_outperformers_rows_selected, ignoreNULL = FALSE, ignoreInit = TRUE, {
        tbl  <- c3_outperformance_table()
        rows <- input$cluster3_outperformers_rows_selected
        rows <- rows[rows <= nrow(tbl)]         
        cur  <- selected_schools_c3()
        
        new <- union(setdiff(cur, tbl$School), tbl$School[rows])
        if (!setequal(new, cur)) selected_schools_c3(new)
      })
      
      observeEvent(selected_schools_c3(), ignoreInit = TRUE, {
        rows <- which(c3_outperformance_table()$School %in% selected_schools_c3())
        DT::selectRows(table_proxy_c3, if (length(rows) == 0) NULL else rows)
      })
      
      
      observeEvent(input$clear_outperformers_selection_c3, selected_schools_c3(character(0)))
      observeEvent(input$clustering_school_y_c3, selected_schools_c3(character(0)), ignoreInit = TRUE)
      
      
      
      # adding table that contains all the schools outperforming by 3 or more measures
      
      # minimum number of measures a school must beat the average on
      min_measures <- 3
      
      c3_multi_data <- reactive({
        vars <- unname(school_var_clustering)
        
        d <- listed_data()$pts |>
          filter(cluster == 2) |>
          sf::st_drop_geometry()
        
        flags <- sapply(vars, function(v) {
          x   <- d[[v]]
          avg <- mean(x, na.rm = TRUE)
          if (v %in% lower_score_better) x < avg else x > avg
        })
        colnames(flags) <- vars
        
        d |>
          transmute(
            School = SCHOOL_NAM,
            `Measures Outperforming:` = as.integer(rowSums(flags, na.rm = TRUE)),
            `Which Measures:` = apply(flags, 1, function(r) {
              paste(var_label(vars[which(r)]), collapse = "; ")
            })
          )
      })
      
      output$cluster3_mutlti_outperformers <- renderTable({
        c3_multi_data() |>
          filter(`Measures Outperforming:` >= min_measures) |>
          arrange(desc(`Measures Outperforming:`), School)
      })
      
    # page 6 ----
      
      
      output$cluster4_schoolsummary <- renderTable(
        summary_stats_cluster(cluster4_data(), school_var_clustering)
      )
      
      # COPIED FROM ALICE's CODE - INTERACTIVE PLOT + MAP 
      
      
      
      # Cluster 1 schools only (cluster == 0 in the data)
      c4_pts <- reactive({
        listed_data()$pts |> 
          filter(cluster == 3)
      })
      
      
      selected_c4 <- reactiveVal(character(0))
      
      
      c4_plot_data <- reactive({
        req(input$clustering_school_y_c4)
        c4_pts() |>
          sf::st_drop_geometry() |>
          transmute(SCHOOL_NAM, y = .data[[input$clustering_school_y_c4]]) |>
          drop_na() |>
          arrange(desc(y))
      })
      
      
      add_c4_markers <- function(map, d, selected) {
        map |>
          addCircleMarkers(
            data = d,
            radius = 5, color = "white", weight = 1,
            fillColor = point_colors(d$SCHOOL_NAM, selected),
            fillOpacity = 0.8,
            label = ~ paste0("School: ", SCHOOL_NAM, " | Cluster: ", cluster + 1),
            layerId = ~SCHOOL_NAM
          )
      }
      
      
      output$cluster4_plot <- plotly::renderPlotly({
        d <- c4_plot_data()
        
        plotly::plot_ly(
          d, x = ~SCHOOL_NAM, y = ~y, type = "scatter",mode = "markers",
          key = ~SCHOOL_NAM, source = "c4_school",
          hovertext = ~ paste0(SCHOOL_NAM, "<br>", var_label(input$clustering_school_y_c4), ": ", round(y, 2)),
          hoverinfo = "text",
          marker = list(color = point_colors(d$SCHOOL_NAM, isolate(selected_c4())),
                        opacity = 0.8)
        ) |>
          plotly::layout(
            xaxis = list(title = "School", showticklabels = FALSE,
                         categoryorder = "array", categoryarray = d$SCHOOL_NAM),
            yaxis = list(title = var_label(input$clustering_school_y_c4))
          ) |>
          plotly::event_register("plotly_click")
      })
      
      output$cluster4_map <- renderLeaflet({
        leaflet(c4_pts()) |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          add_c4_markers(c4_pts(), character(0))
      })
      
      
      toggle_c4 <- function(nm) {
        cur <- selected_c4()
        selected_c4(if (nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      observeEvent(
        plotly::event_data("plotly_click", source = "c4_school", priority = "event"), {
          clicked <- plotly::event_data("plotly_click", source = "c4_school",
                                        priority = "event")$key
          toggle_c4(clicked)
        })
      
      observeEvent(input$cluster4_map_marker_click, {
        toggle_c4(input$cluster4_map_marker_click$id)
      })
      
      observeEvent(input$clear_school_selection_c4, {
        selected_c4(character(0))
      })
      
      
      observe({
        d <- c4_plot_data()
        plotly::plotlyProxy("cluster4_plot") |>
          plotly::plotlyProxyInvoke(
            method = "update",
            list(marker = list(color = point_colors(d$SCHOOL_NAM, selected_c4()),
                               opacity = 0.8))
          )
      }) |>
        bindEvent(selected_c4(), ignoreInit = TRUE)
      
      observe({
        leafletProxy("cluster4_map") |>
          clearMarkers() |>
          add_c4_markers(c4_pts(), selected_c4())
      }) |>
        bindEvent(selected_c4(), ignoreInit = TRUE)
      
      # OUTPERFORMANCE SIDE BY SIDE: TABLE AND MAP ---
      
      
      c4_outperformance_data <- reactive({
        req(input$clustering_school_y_c4)
        v <- input$clustering_school_y_c4
        
        d <- listed_data()$pts |>
          filter(cluster == 3) |>
          mutate(value = .data[[v]]) |>
          filter(!is.na(value))
        
        avg <- mean(d$value)
        
        d |>
          mutate(
            avg    = avg,
            better = if (v %in% lower_score_better) value < avg else value > avg
          )
      })   
      
      selected_schools_c4 <- reactiveVal(character(0))
      
      toggle_outperformer_c4 <- function(nm) {
        cur <- selected_schools_c4()
        selected_schools_c4(if(nm %in% cur) setdiff(cur, nm) else c(cur, nm))
      }
      
      draw_c4_outperformance_map <- function(map, d, v, sel_names = character(0)) {
        map <- map |>
          clearMarkers() |>
          clearControls() |>
          addCircleMarkers(
            data = d,
            radius      = ~ ifelse(better, 7, 4),
            color       = "white", weight = 1,
            fillColor   = ~ ifelse(better, highlight_col, normal_col),
            fillOpacity = ~ ifelse(better, 0.9, 0.6),
            label = ~ paste0(
              SCHOOL_NAM, " | ", var_label(v), ": ", round(value, 2),
              " (avg: ", round(avg, 2), ")"
            ),
            layerId = ~SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors   = c(highlight_col, normal_col),
            labels   = c(paste0("Better than average (", sum(d$better), ")"),
                         paste0("Not better (", sum(!d$better), ")")),
            title    = gsub("\n", "<br>", stringr::str_wrap(var_label(v), 28)),
            opacity  = 0.9
          )
        
        sel <- d |>
          filter(SCHOOL_NAM %in% sel_names)
        if (nrow(sel) > 0){
          map <- map |>
            addCircleMarkers(
              data = sel,
              radius = 12,
              color = "#be1e2e",
              weight = 3,
              fill = FALSE,
              options = pathOptions(interactive = FALSE)
            )
        }
        map
      }   
      
      
      output$cluster4_outperformance_map <- renderLeaflet({
        d <- isolate(c4_outperformance_data())
        
        leaflet() |>
          addProviderTiles("Stadia.StamenTonerLite") |>
          draw_c4_outperformance_map(d, isolate(input$clustering_school_y_c4), isolate(selected_schools_c4()))
      })
      
      observe({
        leafletProxy("cluster4_outperformance_map") |>
          draw_c4_outperformance_map(
            c4_outperformance_data(), 
            input$clustering_school_y_c4,
            selected_schools_c4())
      }) |>
        bindEvent(input$clustering_school_y_c4, selected_schools_c4(), ignoreInit = TRUE)
      
      
      # adding a list of the school names that outperform ----
      
      
      
      c4_outperformance_table <- reactive({
        v <- input$clustering_school_y_c4
        c4_outperformance_data() |>
          sf::st_drop_geometry() |>
          filter(better) |>
          arrange(if (v %in% lower_score_better) value else desc(value)) |>
          transmute(School = SCHOOL_NAM, !!var_label(v) := value)
      })
      
      
      output$cluster4_outperformers <- DT::renderDT({
        DT::datatable(
          c4_outperformance_table(),
          selection = "multiple",
          rownames  = FALSE,
          options   = list(pageLength = 10)
        ) |>
          DT::formatRound(columns = 2, digits = 2)
      })
      
      table_proxy_c4 <- DT::dataTableProxy("cluster4_outperformers")
      
      
      observeEvent(input$cluster4_outperformance_map_marker_click, {
        toggle_outperformer_c4(input$cluster4_outperformance_map_marker_click$id)
      })
      
      
      observeEvent(input$cluster4_outperformers_rows_selected, ignoreNULL = FALSE, ignoreInit = TRUE, {
        tbl  <- c4_outperformance_table()
        rows <- input$cluster4_outperformers_rows_selected
        rows <- rows[rows <= nrow(tbl)]         
        cur  <- selected_schools_c4()
        
        new <- union(setdiff(cur, tbl$School), tbl$School[rows])
        if (!setequal(new, cur)) selected_schools_c4(new)
      })
      
      observeEvent(selected_schools_c4(), ignoreInit = TRUE, {
        rows <- which(c4_outperformance_table()$School %in% selected_schools_c4())
        DT::selectRows(table_proxy_c4, if (length(rows) == 0) NULL else rows)
      })
      
      
      observeEvent(input$clear_outperformers_selection_c4, selected_schools_c4(character(0)))
      observeEvent(input$clustering_school_y_c4, selected_schools_c4(character(0)), ignoreInit = TRUE)
      
      
      
      # adding table that contains all the schools outperforming by 3 or more measures
      
      # minimum number of measures a school must beat the average on
      min_measures <- 3
      
      c4_multi_data <- reactive({
        vars <- unname(school_var_clustering)
        
        d <- listed_data()$pts |>
          filter(cluster == 3) |>
          sf::st_drop_geometry()
        
        flags <- sapply(vars, function(v) {
          x   <- d[[v]]
          avg <- mean(x, na.rm = TRUE)
          if (v %in% lower_score_better) x < avg else x > avg
        })
        colnames(flags) <- vars
        
        d |>
          transmute(
            School = SCHOOL_NAM,
            `Measures Outperforming:` = as.integer(rowSums(flags, na.rm = TRUE)),
            `Which Measures:` = apply(flags, 1, function(r) {
              paste(var_label(vars[which(r)]), collapse = "; ")
            })
          )
      })
      
      output$cluster4_mutlti_outperformers <- renderTable({
        c4_multi_data() |>
          filter(`Measures Outperforming:` >= min_measures) |>
          arrange(desc(`Measures Outperforming:`), School)
      })
      
      
      # clustering update function server ====
      
      clustering_results <- reactive({
        run_clustering(here::here("data-files", "new_clustering_data.csv"))
      })
      
      pts_clustering <- reactive({
        req(clustering_results())
        
        schools_clustered <- as.data.frame(
          clustering_results()$schools
        )
        
        pts <- st_as_sf(schools_clustering_cleaned_ind)
        
        pts <- pts |>
          select(-any_of("cluster")) |>
          left_join(
            schools_clustered |>
              select(school_code, cluster),
            by = "school_code"
          )
        
        pts
        
      })
      
      output$selected_clusters <- renderText({
        
        req(clustering_results())
        
        clustering_results()$n_clusters
        
      })
      
      output$silhouette_score <- renderText({
        
        req(clustering_results())
        
        round(
          clustering_results()$silhouette,
          3
        )
        
      })
      
      output$silhouette_comparison <- DT::renderDT({
        
        req(clustering_results())
        
        silhouette_comparison <- clustering_results()$silhouette_results |>
          rename("Number of Clusters" = n_clusters, "Silhouette Score" = silhouette_score)
        
        DT::datatable(
          silhouette_comparison,
          options = list(
            pageLength = 10,
            dom = "t"
          ),
          rownames = FALSE
        ) |>
          formatRound(columns = 2, digits = 2)
          
        
      })
      
      output$cluster_sizes <- DT::renderDT({
        
        req(clustering_results())
        
        cluster_sizes <- clustering_results()$cluster_sizes |>
          rename("Cluster" = cluster, "Number of Schools" = n_schools)
        
        DT::datatable(
          cluster_sizes,
          options = list(
            dom = "t"
          ),
          rownames = FALSE
        )
        
      })
      
      
      output$demographic_summary_rerun <- DT::renderDT({
        
        req(clustering_results())
        
        demographic_summary <- clustering_results()$demographic_summary_rerun |>
          rename("Cluster" = cluster, "Variables" = variables, "Mean" = mean, "Median" = median, "Std. Dev." = std, "Count" = count)
        
        DT::datatable(
          demographic_summary,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE
        ) |>
          formatRound(columns = c(3:5), digits = 2)
        
      })
      
      output$outcome_summary <- DT::renderDT({
        
        req(clustering_results())
        
        outcome_summary <- clustering_results()$outcome_summary |>
          rename("Cluster" = cluster, "Variables" = variables, "Mean" = mean, "Median" = median, "Std. Dev." = std, "Count" = count)
        
        DT::datatable(
          outcome_summary,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE
        ) |>
          formatRound(columns = c(3:5), digits = 2)
        
      })
      
      output$kruskal_results <- DT::renderDT({
        
        req(clustering_results())
        
        kruskal_results <- clustering_results()$kruskal_results |>
          rename("Outcome" = outcome, "H Statistic" = H_statistic, "P Value" = p_value)
        
        DT::datatable(
          kruskal_results,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE
        ) |>
          formatRound(columns = c(2:3), digits = 2)
        
      })
      
      output$school_results <- DT::renderDT({
        
        req(clustering_results())
        
        schools_updated <- clustering_results()$schools |>
          select(any_of(updated_clustering_vars))
        
       DT::datatable(
          schools_updated,
          options = list(
            pageLength = 15,
            scrollX = TRUE
          ),
          rownames = FALSE
        )
      })
      # need to add stuff here to run when the button is clicked but they also need to be able to add csv
  }

    # 5.1 Run App ----
  # this is what runs shiny app
  shinyApp(ui = ui, server = server)
