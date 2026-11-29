# run in console - shiny::runApp("demo-apps/alice_side_by_side.R")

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
library(see)
library(performance)

# 2. Loading Function ----
load <- function(new_data = FALSE) {
  # 2.1 Local Data ====
  if (new_data == FALSE) {
    data <- readRDS(here::here("data-files", "data"))
    block_long <- readRDS(here::here("data-files", "block_long"))
    tract_data <- readRDS(here::here("data-files", "tract_data"))
    geo_abs_joined <- readRDS(here::here("data-files", "geo_abs_joined"))
    dc_parks_overlay <- readRDS(here::here("data-files", "dc_parks_overlay"))
    air_quality_by_sites_sf <- readRDS(here::here("data-files", "air_quality_by_sites_sf"))
    elascores_geom <- readRDS(here::here("data-files", "elascores_geom"))
    mathscores_geom <- readRDS(here::here("data-files", "mathscores_geom"))
    econdis_geom <- readRDS(here::here("data-files", "econdis_geom"))
    wards_projected <- readRDS(here::here("data-files", "wards_2022_wgs84"))
    tract_election_geo <- readRDS(here::here("data-files", "dc_turnout_by_tract_2024"))
    schools_clustering_cleaned_ind <- readRDS(here::here("data-files", "schools_clustering_cleaned_ind"))
  }
  
  cluster_var <- c("All Clusters", "Cluster 1", "Cluster 2", "Cluster 3", "Cluster 4")
  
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
    "Four.Year.Graduation.Rate",
    "Five.Year.Graduation.Rate",
    "X6.Month.Postsecondary.Enrollment..2023.24.Graduates.",
    "Percent.3rd.Graders.Meeting.or.Exceeding.ELA.Requirements",
    "Percent.8th.Graders.Meeting.or.Exceeding.Algebra.Requirements",
    "Chronically.Absent..K.12.",
    "Chronically.Truant..Compulsory.Age.",
    "CLASS...Pre.K.Classroom.Organization",
    "CLASS...Pre.K.Emotional.Support",
    "CLASS...Pre.K.Instructional.Support"
  )
  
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
  # 2.2 Remote Data ----
    if (new_data == TRUE) {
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
    
  # 2.2.2.2 School Attendance Zones (elementary) ===
    
    attend_zones <- st_read(here::here("data-files", "elementary_school_attendance_zones"))
    
  # 2.2.3 Getting ACS Data ====
    
    # Names of variables that your pulling
    # Geometry- shapefile instead of dataset
    # variable called shortname- shortens name of census tract like tract 1 etc
    # st transform from sf package, transforming everything to default coordinates
    data <- get_acs(geography = "tract", variables = c("Median Household Income" = "S1901_C01_012", "Median Rent" = "DP04_0134", "Poverty Rate (%)" = "S1701_C03_001", "Percent White Only" = "DP05_0037P", "Percent Foreign-Born" = "DP02_0094P"), year = 2024, state = "DC", geometry = TRUE, survey = "acs5") |>
      mutate(TRACTCE = substr(GEOID, nchar(GEOID) - 5, nchar(GEOID))) |>
      mutate(short_name = substr(NAME, 1, nchar(NAME) - 44)) |>
      st_transform(crs = 4326) |>
      select(c(variable, estimate, short_name, TRACTCE, geometry))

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

    # point data for school absentee checkbox (below in absenteeism chunk)
    
    
    # 2.2.8 Absenteeism and Attendance Data
    # Loading in the absenteeism by school data
    absentee <- read.csv(here::here("data-files", "absenteeism_ds.csv"))

    ## Cleaning absenteeism data
    # Change column names (col 4 to match shapefile name)
    names(absentee)[1] <- "year"
    names(absentee)[4] <- "SCHOOL_ID"
    names(absentee)[6] <- "percent_abs"
    # Filter school year to 2024-25
    # Remove percent sign from percent_abs and make it a numeric variable
    abs_clean <-
      absentee |>
      filter(year == "2024-25") |>
      mutate(
        percent_abs = as.numeric(sub("%", "", percent_abs)),
        SCHOOL_ID = as.integer(SCHOOL_ID)
      )

    # Joining shapefile and csv! Going to be honest I copied some of Una's code for this part!
    geo_abs_joined <- left_join(schools_shapefile, abs_clean, by = "SCHOOL_ID") |>
      filter(!is.na(percent_abs)) |>
      st_transform(crs = "WGS84") |>
      mutate(
        variable = "% of Students Chronically Absent, 24-25",
        estimate = percent_abs,
        short_name = SCHOOL_NAM
      ) |>
      select(variable, estimate, short_name, geometry)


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

    # joining with neighborhood and ward
    neighborhood_join_abs <- neighborhood_polygons |>
      rename(neighborhood = NEIGHBORHOOD) |>
      st_transform(st_crs(geo_abs_joined))

    ward_join_abs <- st_transform(wards_projected, st_crs(geo_abs_joined))

    geo_abs_joined <- geo_abs_joined |>
      st_join(neighborhood_join_abs, join = st_within) |>
      st_join(ward_join_abs, join = st_within) |>
      select(variable, estimate, short_name, neighborhood, ward, geometry)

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
    
    clean_3rd_ela$Percent <- as.integer(gsub("[<>%]", "", clean_3rd_ela$Percent))
   
    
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
    
    clean_8th_math$Percent <- as.integer(gsub("[<>%]", "", clean_8th_math$Percent))
    
    
    
    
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
    data <- rbind(data, crime_tracts, geo_abs_joined, built_environment_tracts, child_development_tracts, affordable_housing_tracts, park_tracts, transit_tracts, preK_enrollment, tract_election_geo)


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
    
    cluster_var <- c("All Clusters", "Cluster 1", "Cluster 2", "Cluster 3")
    
    
    demographic_var_clustering = c('American Indian/Alaskan Native Enrolled',
                                   'Asian Enrolled',
                                   'Black/African-American Enrolled',
                                   'Children in Foster Care Enrolled',
                                   'Economically Disadvantaged Enrolled',
                                   'English Learners Enrolled',
                                   'Hispanic/Latino of Any Race Enrolled',
                                   'Homeless Enrolled',
                                   'Native Hawaiian/Other Pacific Islander Enrolled',
                                   'Students with Disabilities Enrolled',
                                   'Two or More Races Enrolled',
                                   'White Enrolled',
                                   "Overage Enrolled")
    
    school_var_clustering = c(
      'Four-Year Graduation Rate',
      'Five-Year Graduation Rate',
      '6-Month Postsecondary Enrollment (2023-24 Graduates)',
      'Percent 3rd Graders Meeting or Exceeding ELA Requirements',
      'Percent 8th Graders Meeting or Exceeding Algebra Requirements',
      'Chronically Absent (K-12)',
      'Chronically Truant (Compulsory Age)',
      'CLASS - Pre-K Classroom Organization',
      'CLASS - Pre-K Emotional Support',
      'CLASS - Pre-K Instructional Support'
    )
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

    # this part is iffy but i did mean absenteeism of the schools in each tract for NOW
    tract_abs <- geo_abs_joined |>
      st_join(select(tracts, tract = NAMELSAD), join = st_within) |>
      st_drop_geometry() |>
      filter(!is.na(tract)) |>
      group_by(tract) |>
      summarize(
        `Absentee Rate` = mean(estimate, na.rm = TRUE),
        n_schools = n(),
        .groups = "drop"
      )

    # tract vars -> one value per tract (average of its tracts)
    tract_vars <- data |>
      st_drop_geometry() |>
      filter(variable != unique(geo_abs_joined$variable), !is.na(short_name)) |>
      group_by(tract = short_name, variable) |>
      summarize(estimate = mean(estimate, na.rm = TRUE), .groups = "drop") |>
      pivot_wider(names_from = variable, values_from = estimate)

    # theres only one row for tract- join by tract
    tract_data <- left_join(tract_abs, tract_vars, by = "tract")


    # i tried to save everything to data files so make sure it works when u run
    saveRDS(data, file = here::here("data-files", "data"))
    saveRDS(block_long, file = here::here("data-files", "block_long"))
    saveRDS(tract_data, file = here::here("data-files", "tract_data"))
    saveRDS(geo_abs_joined, file = here::here("data-files", "geo_abs_joined"))
    saveRDS(dc_parks_overlay, file = here::here("data-files", "dc_parks_overlay"))
    saveRDS(air_quality_by_sites_sf, file = here::here("data-files", "air_quality_by_sites_sf"))
    saveRDS(elascores_geom, file = here::here("data-files", "elascores_geom"))
    saveRDS(mathscores_geom, file = here::here("data-files", "mathscores_geom"))
    saveRDS(econdis_geom, file = here::here("data-files", "econdis_geom"))
    saveRDS(schools_clustering_cleaned_ind, file = here::here("data-files", "schools_clustering_cleaned_ind"))
  }
  # 2.2.16 School Indicator Data (attendance + pre-k CLASS scores) ====

  # all report card students only, by school (dcps and charter)

  # school locations- dcps from the shapefile, charters from dc gis
  dcps_locations <- st_read(here::here("data-files", "school_geospatial"), quiet = TRUE) |>
    st_transform(4326) |>
    mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
    select(SCHOOL_ID, geometry)

  charter_locations <- arc_select(arc_open("https://maps2.dcgis.dc.gov/dcgis/rest/services/DCGIS_DATA/Education_WebMercator/MapServer/1"), fields = "SCHOOL_ID") |>
    st_transform(4326) |>
    mutate(SCHOOL_ID = as.integer(SCHOOL_ID)) |>
    select(SCHOOL_ID, geometry)

  school_locations <- rbind(dcps_locations, charter_locations) |>
    distinct(SCHOOL_ID, .keep_all = TRUE)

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
      estimate = suppressWarnings(as.numeric(Metric.Score)),
      SCHOOL_ID = as.integer(School.Code),
      short_name = School.Name
    ) |>
    filter(!is.na(estimate)) |>
    select(variable, estimate, short_name, SCHOOL_ID) |>
    inner_join(school_locations, by = "SCHOOL_ID") |>
    st_as_sf() |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = variable %in% c("Overall Chronic Absenteeism Rate", "Pre-K Chronic Absenteeism Rate")) |>
    select(variable, estimate, short_name, neighborhood, tract, percent, geometry)
  
  school_names <- read.csv(here::here("data-files", "abs_data_demograph.csv"), colClasses = "character") |>
    transmute(SCHOOL_ID = as.integer(School.Code), short_name = School.Name) |>
    distinct(SCHOOL_ID, .keep_all = TRUE)
  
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
  
  school_geom_indicators <- rbind(
    prep_geom(elascores_geom,  "School Code", "3rd Grade ELA Scores"),
    prep_geom(mathscores_geom, "School Code", "8th Grade Algebra Scores"),
    prep_geom(econdis_geom,    "SCHOOL_ID",   "Student Economic Disadvantage")
  ) |>
    left_join(school_names, by = "SCHOOL_ID") |>
    mutate(short_name = coalesce(short_name, paste("School", SCHOOL_ID))) |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = TRUE) |>
    select(variable, estimate, short_name, neighborhood, tract, percent, geometry) 
    
    
  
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
      estimate = suppressWarnings(as.numeric(Metric.Score)),
      SCHOOL_ID = as.integer(School.Code),
      short_name = School.Name
    ) |>
    filter(!is.na(estimate)) |>
    select(variable, estimate, short_name, SCHOOL_ID) |>
    inner_join(school_locations, by = "SCHOOL_ID") |>
    st_as_sf() |>
    st_join(tract_areas, join = st_within) |>
    mutate(percent = TRUE) |>
    select(variable, estimate, short_name, neighborhood, tract, percent, geometry) |>
    st_join(wards_projected, join = st_within)

  # scatter tab only
  school_all <- rbind(school_indicators, school_grad)

  # school scatter data
  school_scatter <- school_all |>
    st_drop_geometry() |>
    select(short_name, variable, estimate) |>
    pivot_wider(names_from = variable, values_from = estimate, values_fn = mean)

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

  abs_var <- unique(geo_abs_joined$variable)

  # filtering variables to exclude indicator variables
  outcome_vars <- colnames(tract_data)
  
  outcome_vars <- outcome_vars[!(outcome_vars %in% c("tract", "n_schools", "Absentee Rate", "PreK Enrollment 2023-24"))]
  
  # filtering variables to exclude outcome variables
  indicator_vars <- colnames(tract_data)
  
  indicator_vars <- indicator_vars[indicator_vars %in% c("Absentee Rate", "PreK Enrollment 2023-24")]

  ## not relevant to map. renaming variables for the regression tab, do you guys like the 10-point thing?
  reg_steps <- c(
    "PreK Enrollment 2023-24" = 10,
    "Absentee Rate" = 10
  )
  reg_step_text <- c(
    "PreK Enrollment 2023-24" = "10-person increase",
    "Absentee Rate" = "10-point increase"
  )

  # this is for fixing the legend so the NA value part goes below the legend
  css_fix <- "div.info.legend.leaflet-control br {clear: both;}"
  html_fix <- as.character(htmltools::tags$style(type = "text/css", css_fix))

  # tract vars for the scatterplot tab dropdowns
  tract_scatter_vars <- c(
    "Child Development Centers Per Capita",
    "Crimes Per Capita in 2025",
    "Land Use Diversity Score (0-1)",
    "Median Household Income",
    "Parks Per Capita",
    "Percent 311 Calls Made for Sidewalk Repair",
    "Percent Buildings of Good Quality",
    "Percent Foreign-Born",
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
    "Percent White Only",
    "Poverty Rate (%)",
    "Transit Stops Per Capita",
    "2024 Voter Turnout (%)"
  )

  # school vars
  school_scatter_vars <- c(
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
    "Pre-K Chronic Absenteeism Rate",
    "Student Economic Disadvantage"
  )
  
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
    # montserrat for headings/everything else, open sans for paragraphs, jetbrains mono for code
    # see rory style guide
  dme_theme <- bs_theme(
    version = 5,
    preset = "bootstrap",
    bg = "#FFFFFF", # white
    fg = "#0a2c39", # blue
    primary = "#be1e2e", # red
    secondary = "#9e9e9e", # gray
    base_font = font_google("Montserrat", wght = c(400, 500, 700)),
    heading_font = font_google("Montserrat", wght = c(400, 500, 700)),
    code_font = font_google("JetBrains Mono"),
    "font-family-p" = font_google("Open Sans", wght = c(400, 700))
  ) |>
    # wanted the labels inside the p tags to still be montserrart
    bs_add_rules("p { font-family: $font-family-p; } label p { font-family: inherit; }") |>
    # text wrap in longer category names (like built enviro) don't go off the panel thingy
    bs_add_rules(".dropdown-toggle { white-space: normal; }")

  
  
  # 3.1 UI for Shiny App ----
  
  # For each shiny app, need to make a ui and a server.
  # The ui tells you how to set up the page. divided in half by map1 and map2
  # *This is Alice*- I think that you can do the side by side in server but I did it in the ui part
  ui <- fluidPage(
    theme = dme_theme,
    # this fixes the HTML for the legend so the NA value part goes below the legend
    HTML(html_fix),
    titlePanel("Washington, D.C. Census Tract Demographics"),
    # list of tabs on top
    # 3.1.1 Landing Page ----
    tabsetPanel(
      id = "main_tabs",
      tabPanel(
        "Instruction Page",
        tags$p(""),
        tags$b("This dashboard can be used to explore the impact of educational factors on upward mobility across the District of Columbia. It includes aggregated disparate indicators into a unified structure across census tract, neighborhood, ward, and citywide scales. The project aims to
illustrate variations in opportunity and offers statistical analysis tools that can be used to
evaluate how targeted policy interventions can close gaps in opportunity, providing a localized
platform for public reporting, equitable resource allocation, and data-driven decision-making."),
        tags$p(""),
        fluidRow(
          column(
            width = 6,
            tags$h3("Tract-Level Data:"),
            wellPanel(
              style = "border-width: 2px; border-color: black; background-color: white",
              tags$b("American Community Survey, Open Data D.C., & D.C. Board of Elections"),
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
                  tags$li("Crimes Per Capita in 2025"),
                  tags$li("Transit Stops Per Capita"),
          
                )
              ),
              wellPanel(
                style = "border-width: 3px; border-color: #0a3308; background-color: white",
                tags$b("American Community Survey (ACS)"),
                tags$ul(
                  tags$li("Percent Foreign-Born"),
                  tags$li("Percent White Only"),
                  tags$li("Poverty Rate (%)"),
                  tags$li("Median Household Income"),
                  tags$li("Median Rent"),
                  tags$li("Nursery School and Preschool Enrollment"),
                  tags$li("Kindergarten Enrollment"),
                  tags$li("Four-Year Graduation Rate"),
                  tags$li("Five-Year Graduation Rate"),
                  tags$li("6-Month Postsecondary Enrollment"),
                  tags$li("12-Month Postsecondary Enrollment"),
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
                style = "border-width: 3px; border-color: #194d4d; background-color: white",
                tags$b("DC Board of Elections"),
                tags$ul(
                  tags$li("2024 Voter Turnout (%)"),
                  
                )
              ),
            ),
        
          ),
          column(
            width = 6,
            tags$h3("Point Data"),
            wellPanel(
              style = "border-width: 2px; border-color: black; background-color: white",
              tags$b("Open Data D.C.:"),
              tags$p(""),
              wellPanel(
                style = "border-width: 3px; border-color: #1d497d; background-color: white",
                tags$b("Attendance (D.C. School Level):"),
                tags$ul(
                  tags$li("Chronic Absenteeism Rate"),
                  tags$li("Pre-K Chronic Absenteeism Rate"),
                  tags$li("Attendance Growth"),
                )
              ),
              wellPanel(
                style = "border-width: 2px; border-color: #1d497d; background-color: white",
                tags$b("Classroom Metrics (D.C. School Level):"),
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
                  style = "border-width: 2px; border-color: black; background-color: white",
                  tags$b("Point and Polygon Data:"),
                  tags$p(""),
                  tags$ul(
                    tags$li("% of Students Chronically Absent by School"),
                    tags$li("2024 Air Quality Monitoring Sites"),
                    tags$li("Parks and Recreation Locations")
                  )
                )
                ),
                tags$b("Block Level Data"),
                wellPanel(
                  style = "border-width: 2px; border-color: black; background-color: white",
                  tags$b("2020 Census Data:"),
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
        )
          ),
      
      # 3.1.2 Side by Side Maps and Comparison Statistics ----
      tabPanel(
        "Compare Maps and Visualizations",
        # fluidRow so the 4 columns stay side by side w bootstrap 5
        fluidRow(
        column(
          width = 2,
          wellPanel(
            style = "border-width: 3px; border-color: black; background-color: white",
            tags$h4("Variable to Display on Left"),
            navset_bar(
              nav_menu(
                title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Demographic Diversity", style = "color: #194d4d"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Foreign-Born", "Percent White Only"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita", "Crimes Per Capita in 2025"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Civic Engagement", style = "color: green"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = "2024 Voter Turnout (%)", inline = TRUE))
              ),
              nav_panel(title = tags$b("Built Environment Indicators")),
              nav_menu(
                title = tags$i("Access to School", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
              ),
              nav_menu(
                title = tags$i("Parks & Recreation Access", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
              ),
              nav_menu(
                title = tags$i("Safety & Wellness", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
              ),
              nav_menu(
                title = tags$i("Access to Transit", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
              ),
              nav_menu(
                title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
              ),
              nav_menu(
                title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
              ),
              nav_menu(
                title = tags$i("Economic & Financial Access", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
              ),
              nav_menu(
                title = tags$i("Food Access", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
              ),
              nav_menu(
                title = tags$i("Climate Resilience", style = "color: #401155"),
                nav_item(radioButtons(label = "", inputId = "var1", choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
              ),
              navbar_options = navbar_options(bg = "white")
            )
          )
        ),
        # i put 6 for width cuz half the page but we could change - alice
        column(
          width = 4,
          selectInput("area1", "Area 1", choices = area_choices),
          checkboxInput("show_schools1", "% of Students Chronically Absent by School", value = FALSE),
          checkboxInput("show_air_quality1", "2024 Air Quality Monitoring Sites", value = FALSE),
          checkboxInput("show_parks1", "Parks and Recreation Locations", value = FALSE),
          checkboxInput("show_elascores1", "3rd Grade ELA Scores", value = FALSE),
          checkboxInput("show_mathscores1", "8th Grade Algebra Scores", value = FALSE),
          leafletOutput("map1", height = "500px"),
          # added summary stats and histogram to output
          textOutput("pct1"),
          tableOutput("stats1"),
          plotOutput("hist1", height = "250px")
        ),
        column(
          width = 4,
          selectInput("area2", "Area 2", choices = area_choices),
          checkboxInput("show_schools2", "% of Students Chronically Absent by School", value = FALSE),
          checkboxInput("show_air_quality2", "2024 Air Quality Monitoring Sites", value = FALSE),
          checkboxInput("show_parks2", "Parks and Recreation Locations", value = FALSE),
          checkboxInput("show_elascores2", "3rd Grade ELA Scores", value = FALSE),
          checkboxInput("show_mathscores2", "8th Grade Algebra Scores", value = FALSE),
          leafletOutput("map2", height = "500px"),
          # added summary stats and histogram to output (2nd side)
          textOutput("pct2"),
          tableOutput("stats2"),
          plotOutput("hist2", height = "250px")
        ),
        column(
          width = 2,
          wellPanel(
            style = "border-width: 3px; border-color: black; background-color: white",
            tags$h4("Variable to Display on Right", .noWS = "after"),
            navset_bar(
              nav_menu(
                title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
                nav_item(radioButtons(label = "", inputId = "var2", choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Demographic Diversity", style = "color: #194d4d"),
                nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Foreign-Born", "Percent White Only"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
                nav_item(radioButtons(label = "", inputId = "var2", choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita", "Crimes Per Capita in 2025"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Transportation & Recreational Access", style = "color: #1d497d"),
                nav_item(radioButtons(label = "", inputId = "var2", choices = c("Child Development Centers Per Capita", "Transit Stops Per Capita"), inline = TRUE))
              ),
              nav_menu(
                title = tags$b("Civic Engagement", style = "color: green"),
                nav_item(radioButtons(label = "", inputId = "var2", choices = "2024 Voter Turnout (%)", inline = TRUE))
              ),
              nav_panel(title = tags$b("Built Environment Indicators")),
              nav_menu(
                                                         title = tags$i("Access to School", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk to School", "Percent Tract Within 15-Minute Walk to Modernized School", "Percent Tract Within 2-Minute Walk of School Crossing Guard", "Percent Tract Along Safe Route to School")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Parks & Recreation Access", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk to Playground", "Percent Tract Within 15-Minute Walk of Recreation Center", "Percent Tract Within 10-Minute Walk of Park", "Percent Tract Within 1/4 Mile of Trail")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Safety & Wellness", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk of Health Care Facility", "Percent Tract Within 15-Minute Walk of Mental Health Provider", "Percent Tract Within 15-Minute Walk of Police Department", "Percent Tract Within 15-Minute Walk of Fire Station", "Percent Tract Within 250 Feet of High Injury Network Corridor", "Percent Tract Within 15-Minute Walk of Liquor Store")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Access to Transit", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 2-Minute Walk of Bus Stop", "Percent Tract Within 15-Minute Walk of Metro Station", "Percent Tract Within 5-Minute Walk of Capital Bikeshare Location", "Percent Street Area With Bike Lanes", "Percent Households With Work Commute Under 45 Mins")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Public Safety & Tract Infrastructure", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Buildings of Good Quality", "Percent Homes Built Since 1970", "Percent 311 Calls Made for Sidewalk Repair", "Percent Tract Within 2-Minute Walk of Vacant or Blighted House", "Percent Tract Within 2-Minute Walk of Vacant Lot", "Percent Sidewalks Within 30 Feet of Streetlight", "Percent Tract Alleys and Parking Lots")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Digital Access & Educational Resources", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk of Library", "Percent Tract Within 15-Minute Walk of Wireless Hotspot", "Percent Households With Broadband Internet")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Economic & Financial Access", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk of Banking Institution", "Percent Tract Within 15-Minute Walk of Cash Checking Institution", "Percent Housing Units Affordable")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Food Access", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract Within 15-Minute Walk of Farmers Market", "Percent Tract Within 5-Minute Walk of Restaurant", "Percent Tract Within 15-Minute Walk of Grocery Store", "Percent Tract in Low Food Access Area", "Percent Tract Within 15-Minute Walk of Healthy Corner Store")))
                                                     ),
                                                   nav_menu(
                                                         title = tags$i("Climate Resilience", style = "color: #401155"),
                                                         nav_item(radioButtons(label = "", inputId = "var2", choices = c("Percent Tract With Tree Canopy", "Percent Tract Within Floodplain")))
                                                     ),
                                             navbar_options = navbar_options(bg = "white")
                                         )
                                   )
                             )
            )
        ),
      
      # 3.2.1 Indicator and Outcome Comparison- Alternative UI 
      tabPanel(
        "Indicator and Outcome Comparison- Alternative UI",
        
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
                  selectInput("area_ind", "Select Area for Left Map", choices = area_choices, width = "40%")
                )
              )
            ),
            
            fluidRow(
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("School Level Data"),
                  radioButtons(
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
                      tags$span("Student Economic Disadvantage", style = "color: #c0504d")
                      
                    ),
                    choiceValues = c(
                      "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
                      "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage"
                    )
                  )
                )
              ),
              
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("Tract-Level Data"),
                  navset_bar(
                    nav_menu(
                      title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
                      nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
                    ),
                    nav_menu(
                      title = tags$b("Demographic Diversity", style = "color: #194d4d"),
                      nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Percent Foreign-Born", "Percent White Only"), inline = TRUE))
                    ),
                    nav_menu(
                      title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
                      nav_item(radioButtons(label = "", inputId = "var_left", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita", "Crimes Per Capita in 2025"), inline = TRUE))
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
                        choices = c(
                          "Chronic Absenteeism Rates by School",
                          "2024 Air Quality Monitoring Sites",
                          "Parks and Recreation Locations"
                        ),
                        inline = TRUE
                      ))
                    ),
                    navbar_options = navbar_options(bg = "white")
                  )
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
                  selectInput("area_out", "Select Area for Right Map", choices = area_choices, width = "40%")
                )
              )
            ),
            
            fluidRow(
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("School Level Data"),
                  radioButtons(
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
                      tags$span("Student Economic Disadvantage", style = "color: #c0504d")
                    ),
                    choiceValues = c(
                      "Chronic Absenteeism Rates by School", "Pre-K Chronic Absenteeism Rate", "Attendance Growth Rate",
                      "CLASS Metric - Pre-K Classroom Organization", "CLASS Metric - Pre-K Emotional Support", "CLASS Metric - Pre-K Instructional Support", "8th Grade Algebra Scores", "3rd Grade ELA Scores", "Student Economic Disadvantage"
                    )
                  )
                )
              ),
              
              column(
                width = 6,
                wellPanel(
                  style = "border-width: 3px; border-color: black; background-color: white",
                  tags$h4("Tract Level Data"),
                  navset_bar(
                    nav_menu(
                      title = tags$b("Economic Opportunity & Housing Affordability", style = "color: #0a3308"),
                      nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Poverty Rate (%)", "Median Household Income"), inline = TRUE))
                    ),
                    nav_menu(
                      title = tags$b("Demographic Diversity", style = "color: #194d4d"),
                      nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Percent Foreign-Born", "Percent White Only"), inline = TRUE))
                    ),
                    nav_menu(
                      title = tags$b("Public Safety & Neighborhood Quality", style = "color: #c0504d"),
                      nav_item(radioButtons(label = "", inputId = "var_right", selected = character(0), choices = c("Land Use Diversity Score (0-1)", "Percent Positive Land Uses", "Parks Per Capita", "Crimes Per Capita in 2025"), inline = TRUE))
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
                        choices = c(
                          "Chronic Absenteeism Rates by School",
                          "2024 Air Quality Monitoring Sites",
                          "Parks and Recreation Locations"
                        ),
                        inline = TRUE
                      ))
                    ),
                    navbar_options = navbar_options(bg = "white")
                  )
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
            #checkboxInput("show_schools_out", "% of Students Chronically Absent by School", value = FALSE),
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
        "Block/Neighborhood/School Breakdown",
        tags$b("This page can be used to observe select variables by D.C. block."),
        fluidRow(
          column(
            width = 12,
            selectInput("area_block", "Area", choices = area_choices),
            selectInput("var_block", "Variable", choices = unique(block_long$variable)),
            leafletOutput("map_block", height = "600px"),
            textOutput("pct_block"),
            tableOutput("stats_block"),
            plotOutput("hist_block", height = "250px")
          )
        )
      ),
      # 3.1.4 Regression Tab ----
      # title explanation
      tabPanel(
        "Regression",
        p("What is the impact of Variable 1 on the outcome variable, while controlling for Variable 2?"),
        fluidRow(
          # drop down to select var1
          column(
            width = 6,
            selectInput("var_reg1", "Indicator Variable 1",
              choices = indicator_vars,
              selected = "Chronic Absenteeism Rates by School"
            )
          ),
          # dropdonw to select var2
          column(
            width = 6,
            selectInput("var_reg2", "Indicator Variable 2",
              choices = indicator_vars,
              selected = "PreK Enrollment 2023-24"
            )
          ),
          # dropdown to select var3 (outcome var)
          column(
            width = 6,
            selectInput("var_reg3", "Outcome Variable",
                        choices = outcome_vars
            )
          )
        ),
        # super quick label- need to change
        h4("Simple Linear Regression Between Variables"),
        # text description
        textOutput("reg_interpretation"),
        # coef table
        h4("Coefficient table"),
        # regression table
        tableOutput("reg_table"),
        # scatterplot with var 1 and chronic abs, fitted value lined is
        # plotly so you can hover over points and lines
        plotly::plotlyOutput("reg_scatter", height = "400px"),
        # residual plot
        textOutput("assumptions_text"),
        plotOutput("reg_assumptions", height = "400px")
      ),
      # 3.1.5 Mockup Scatterplot Tab ----
      # just for making scatterplots, not really for interpreting
      tabPanel(
        "Mockup Scatterplot Tab",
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
            width = 6,
            selectInput("sc_tract_x", "X-Variable", choices = tract_scatter_vars, selected = "Poverty Rate (%)")
          ),
          column(
            width = 6,
            selectInput("sc_tract_y", "Y-Variable", choices = tract_scatter_vars, selected = "Median Household Income")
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
        fluidRow(
          column(
            width = 4,
            selectInput("sc_school_x", "X-Variable", choices = school_scatter_vars, selected = "Student Economic Disadvantage")
          ),
          column(
            width = 4,
            selectInput("sc_school_y", "Y-Variable", choices = school_scatter_vars, selected = "Chronic Absenteeism Rates by School")
          ),
          column(
            width = 4,
            selectInput("school_areas", "Select Schools by Tract or Ward", choices = c("No", "Select by Tract", "Select by Ward"), selected = "No")
          )),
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
        )
      ),
      # Adding Clustering Tab ----
      
      tabPanel(
        "Mockup Clustering",
        fluidRow(
          column(
            width = 6,
            selectInput("cluster_var", 
                        "Cluster to Visualize",
            choices = cluster_var,
            selected = "All Clusters"
          )),
        ),
        fluidRow(
          column(
            width = 12,
            h4("Section 1: Visualizing School Clustering"),
            leafletOutput("clusters_map", height = "450px")
          )
      ),
      fluidRow(
        column(
          width = 12,
          h4("Section 2: Summary Statistics")
        )
      ),
      fluidRow(
        column(
          width = 6,
          h5("Demographic Characteristics"),
          tableOutput("demographic_summary")
        ),
        column(
          width = 6,
          h5("School-Level Characteristics"),
          tableOutput("school_summary")
        )
      )
      
      
    )
    )
  )
  
  # reactive function, will continue changes
  # since its reactive, will call back
  # runs filter function, updates dataset
  
  
  # 4.1 Server Function ----
  server <- function(input, output) {
    print(input)
    # 4.1.1 Reactive Filters for Maps ----
    # reactive filter for map1
    filtered1 <- reactive({
      d <- data |> filter(variable == input$var1)
      if (input$area1 != "Citywide") {
        # only rows where column name matches for ward
        d <- d |> filter(neighborhood == input$area1 | ward == input$area1)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born", "Percent White Only")) {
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
    # same thing for filter 2
    filtered2 <- reactive({
      d <- data |> filter(variable == input$var2)
      if (input$area2 != "Citywide") {
        d <- d |> filter(neighborhood == input$area2 | ward == input$area2)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born", "Percent White Only")) {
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
  
    # 4.1.2 Make Map Function for each Dataset ====
    make_map <- function(map_data, show_schools = FALSE, show_air_quality = FALSE, show_parks = FALSE, show_elascores = FALSE, show_mathscores = FALSE) {
      pal <- colorNumeric(colorRamp(c("#F7FBFC", "#8B95C5", "#4D004A", "#140013"), interpolate = "spline"), domain = data[data$variable == unique(map_data$variable), ]$estimate)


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
              case_when(!is.na(estimate) ~ format(estimate, big.mark = ",", scientific = FALSE),
                .default = "No data"
              ),
              case_when(percent == TRUE ~ "%",
                .default = ""
              )
            )
          ) |>
          addLegend(pal = pal, values = ~data[data$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(prefix = ifelse(TRUE %in% unique(data[data$variable == unique(map_data$variable), ]$dollars), "$", ""), suffix = ifelse(TRUE %in% unique(data[data$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
      } else {
        # If it is a polygod shapefile, will show polygons

        if (unique(map_data$variable) %in% data$variable) {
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
            addLegend(pal = pal, values = ~data[data$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(prefix = ifelse(TRUE %in% unique(data[data$variable == unique(map_data$variable), ]$dollars), "$", ""), suffix = ifelse(TRUE %in% unique(data[data$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
        } else if (unique(map_data$variable) %in% block_long$variable) {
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
            addLegend(pal = pal, values = ~block_long[block_long$variable == unique(map_data$variable), ]$estimate, title = unique(map_data$variable), labFormat = labelFormat(suffix = ifelse(TRUE %in% unique(block_long[block_long$variable == unique(map_data$variable), ]$percent), "%", "")), na.label = "No data")
        }
      }

      if (show_schools) { # if they check the school checkbox
        school_pal <- colorNumeric(palette = "YlOrRd", domain = geo_abs_joined$estimate) # yellow color to contrast w purple
        m <- m |>
          addCircleMarkers(
            data = geo_abs_joined, radius = 6, color = "black", weight = 1, # circle markers instead of circle
            fillColor = ~ school_pal(estimate), fillOpacity = 0.9,
            label = ~ paste0(short_name, " | ", estimate, "% chronically absent")
          ) |>
          addLegend(
            data = geo_abs_joined, pal = school_pal, values = ~estimate,
            title = "% Chronically Absent", position = "bottomleft"
          )
      }
      if (show_parks) {
        m <- m |>
          addPolygons(
            data = dc_parks_overlay, group = "parks", fillColor = "forestgreen", fillOpacity = 0.6, color = "darkgreen", weight = 1,
            label = ~ paste0(NAME)
          )
      }
      if(show_elascores) {
        ela_pal <- colorNumeric(palette = "YlGn", domain = elascores_geom$estimate)
        
        m <- m |>
          addCircleMarkers(
            data = elascores_geom, radius = 6, color = "red", weight = 1,
            fillColor = ~ela_pal(estimate), fillOpacity = 0.9,
            label = ~paste0(`School Code`)
          ) |>
          addLegend(
            data = elascores_geom, pal = ela_pal, values = ~estimate,
            title = "Percent 3rd Graders Meeting/Exceeding ELA Requirements",
            position = "bottomright",
            label = ~ paste0(NAME)
          )
        
      }
      
      if(show_mathscores) {
        math_pal <- colorNumeric(palette = "OrRd", domain = mathscores_geom$estimate)
        
        m <- m |>
          addCircleMarkers(
            data = mathscores_geom, radius = 6, color = "red", weight = 1,
            fillColor = ~math_pal(estimate), fillOpacity = 0.9,
            label = ~paste0(`School Code`)
          ) |>
          addLegend(
            data = mathscores_geom, pal = math_pal, values = ~estimate,
            title = "Percent 8th Graders Meeting/Exceeding Math Requirements",
            position = "bottomright",
            label = ~ paste0(NAME)
          )
        
      }
      if (show_air_quality) {
        air_quality_pal <- colorNumeric(
          palette = c("#D9F0A3", "#78C679", "#238443", "#004529"),
          domain = air_quality_by_sites_sf$annual_aqi
        )
        m <- m |>
          addCircleMarkers(
            data = air_quality_by_sites_sf,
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
            data = air_quality_by_sites_sf,
            pal = air_quality_pal,
            values = ~annual_aqi,
            title = "Annual AQI",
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
      make_map(filtered1(), show_air_quality = input$show_air_quality1, show_schools = input$show_schools1, show_parks = input$show_parks1, show_elascores = input$show_elascores1, show_mathscores = input$show_mathscores1)
    })
    output$map2 <- renderLeaflet({
      make_map(filtered2(), show_air_quality = input$show_air_quality2, show_schools = input$show_schools2, show_parks = input$show_parks2, show_elascores = input$show_elascores2, show_mathscores = input$show_mathscores2)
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
      d <- school_indicators |> filter(variable == input$ind_var)
      if (input$area_ind != "Citywide") {
        d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
      }
      req(nrow(d) > 0)
      d
    })

    # outcome side- same as filtered1 but w the outcome inputs
    filtered_out <- reactive({
      d <- data |> filter(variable == input$out_var)
      if (input$area_out != "Citywide") {
        d <- d |> filter(neighborhood == input$area_out | ward == input$area_out)
      }
      if (unique(d$variable) %in% c("Poverty Rate (%)", "Percent Foreign-Born", "Percent White Only")) {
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
      all_vals <- school_indicators$estimate[school_indicators$variable == unique(map_data$variable)]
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
      make_map(filtered_out(), show_air_quality = input$show_air_quality_out, show_schools = input$show_schools_out, show_parks = input$show_parks_out)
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
    indicator_vars <- unique(school_indicators$variable)
    
    
    point_overlay_outcome_vars <- c(
      "2024 Air Quality Monitoring Sites", "Parks and Recreation Locations"
    )
    
    # left side data
    filtered_ind <- reactive({
      req(input$var_left)
      var <- input$var_left
      
      # Fallback background map if an overlay is selected - simran is changing this eventually so they can pick background map + overlay
      if (var %in% point_overlay_outcome_vars) {
        var <- "Poverty Rate (%)"
      }
      
      if (var %in% indicator_vars) {
        d <- school_indicators |> 
          filter(variable == var)
        if (input$area_ind != "Citywide") {
          d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
        }
        validate(need(nrow(d) > 0, "No schools with data for this variable in this area."))
      } else {
        d <- data |> filter(variable == var)
        if (input$area_ind != "Citywide") {
          d <- d |> filter(neighborhood == input$area_ind | ward == input$area_ind)
        }
        if (var %in% c("Poverty Rate (%)", "Percent Foreign-Born", "Percent White Only")) {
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
      req(input$var_right)
      var <- input$var_right
      
      if (var %in% point_overlay_outcome_vars) {
        var <- "Poverty Rate (%)"
      }
      
      if (var %in% indicator_vars) {
        d <- school_indicators |> filter(variable == var)
        if (input$area_out != "Citywide") {
          d <- d |> filter(neighborhood == input$area_out | ward == input$area_out)
        }
        validate(need(nrow(d) > 0, "No schools with data for this variable in this area."))
      } else {
        d <- data |> filter(variable == var)
        if (input$area_out != "Citywide") {
          d <- d |> filter(neighborhood == input$area_out | ward == input$area_out)
        }
        if (var %in% c("Poverty Rate (%)", "Percent Foreign-Born", "Percent White Only")) {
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
      if (var %in% indicator_vars) {
        make_school_map(filtered_ind())
      } else {
        is_air <- (var == "2024 Air Quality Monitoring Sites")
        is_parks <- (var == "Parks and Recreation Locations")
        make_map(filtered_ind(), show_air_quality = is_air, show_schools = FALSE, show_parks = is_parks)
      }
    })
    
    output$stats_ind <- renderTable({ make_stats(filtered_ind()) })
    output$hist_ind <- renderPlot({ make_hist(filtered_ind()) })
    
    # right side outputs
    
    output$map_out <- renderLeaflet({
      req(input$var_right)
      var <- input$var_right
      if (var %in% indicator_vars) {
        make_school_map(filtered_out())
      } else {
        is_air <- (var == "2024 Air Quality Monitoring Sites")
        is_parks <- (var == "Parks and Recreation Locations")
        make_map(filtered_out(), show_air_quality = is_air, show_schools = FALSE, show_parks = is_parks)
      }
    })
    output$stats_out <- renderTable({ make_stats(filtered_out()) })
    output$hist_out <- renderPlot({ make_hist(filtered_out()) })
    
    # These are for background variable still! need to think about if we want summary stats for both if they select two variables on one map
    output$pct_out <- renderText({
      req(input$var_right)
      if (input$var_right %in% indicator_vars) return("")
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
      d <- block_long |> filter(variable == input$var_block)
      if (input$area_block != "Citywide") {
        d <- d |> filter(neighborhood == input$area_block | ward == input$area_block)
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
    
    # 4.1.6 Regression Server Functions/Outputs ----
    
    # tab 3 (regression)
    # one row per tract (y = absenteeism, x1 = var 1, x2 = var 2)
    reg_data <- reactive({
      validate(need(input$var_reg1 != input$var_reg2, "Pick different variables."))
      d <- tract_data |>
        transmute(tract,
          y  = .data[[input$var_reg3]],
          x1 = .data[[input$var_reg1]],
          x2 = .data[[input$var_reg2]]
        ) |>
        drop_na()
      validate(need(nrow(d) > 3, "Not enough tracts with data for this pair of variables.")) # SWAP: neighborhoods
      d
    })

    # multiple linear regression, fit by ordinary least squares (OLS)
    reg_model <- reactive({
      lm(y ~ x1 + x2, data = reg_data())
    })

    # coefficient table
    output$reg_table <- renderTable(
      {
        broom::tidy(reg_model()) |>
          mutate(term = recode(term,
            "(Intercept)" = "Intercept",
            x1 = input$var_reg1, x2 = input$var_reg2
          )) |>
          select(Term = term, Estimate = estimate, `Std. Error` = std.error, `p-value` = p.value)
      },
      digits = 3
    )

      # scatterplot: points are tracts (SWAP: neighborhoods), lines are the model's fit at low / median / high var 2
      output$reg_scatter <- plotly::renderPlotly({
        d <- reg_data()
        m <- reg_model()
        # predicted value and residual for each tract, for hovering
        d <- d |>
          mutate(
            fitted = fitted(m),
            resid = resid(m),
            hover = paste0(
              "Tract: ", sub("Census Tract ", "", tract),
              "<br>", input$var_reg1, ": ", round(x1, 2),
              "<br>", input$var_reg3, ": ", round(y, 2),
              "<br>Predicted: ", round(fitted, 2),
              "<br>Residual: ", round(resid, 2)
            )
          )
        lvls <- c("Low (25th percentile)", "Median", "High (75th percentile)")
        x2_vals <- unname(quantile(d$x2, c(0.25, 0.5, 0.75)))
        lines_df <- expand_grid(
          x1 = seq(min(d$x1), max(d$x1), length.out = 50),
          level = lvls
        ) |>
          mutate(x2 = x2_vals[match(level, lvls)])
        lines_df$fit <- predict(m, newdata = lines_df)
        lines_df$level <- factor(lines_df$level, levels = lvls)

        # hover text for the lines
        lines_df <- lines_df |>
          mutate(hover = paste0(
            input$var_reg2, ": ", level, " (", round(x2, 2), ")",
            "<br>", input$var_reg1, ": ", round(x1, 2),
            "<br>Predicted ", input$var_reg3, ": ", round(fit, 2)
          ))

        # same colors as before (purple points, Dark2 lines)
        plotly::plot_ly(colors = c("#1B9E77", "#D95F02", "#7570B3")) |>
          plotly::add_markers(
            data = d, x = ~x1, y = ~y, text = ~hover, hoverinfo = "text",
            marker = list(color = "#8856a7", size = 9, opacity = 0.8), name = "Tracts"
          ) |>
          plotly::add_lines(
            data = lines_df, x = ~x1, y = ~fit, color = ~level, text = ~hover, hoverinfo = "text",
            line = list(width = 2)
          ) |>
          plotly::layout(
            xaxis = list(title = input$var_reg1),
            yaxis = list(title = input$var_reg3),
            legend = list(title = list(text = paste0(input$var_reg2, ":")))
          )
      })

      # qq plot - to test for normality
      output$reg_assumptions <- renderPlot({
        m <- reg_model()
        check_model(reg_model(), check = c("linearity", "qq"))
  
      })
      # interpretation of the coefficient table (shown right under the dropdowns in the ui)
      reg_interpretation <- reactive({
        b <- coef(reg_model())[["x1"]]
        change <- b * reg_steps[[input$var_reg1]]
        paste0(
          "For every ", reg_step_text[[input$var_reg1]], " in a tract's ",
          input$var_reg1, ", the ", input$var_reg3, " is (hypothetically) predicted to ",
          if (change >= 0) "increase" else "decrease", " by ", round(abs(change), 2),
          " percentage points, compared to tracts with the same level of ",
          input$var_reg2, "."
        )
      })
      output$reg_interpretation <- renderText({
        reg_interpretation()
      })

      assumptions_text <- reactive({
        paste0("Plots for assessing assumptions of linear regression:")
      })
      output$assumptions_text <- renderText({
        assumptions_text()
      })

    # 4.1.7 Mockup Scatterplot Tab ----
    # tract scatter
    # all tracts
      
      # initializing plotly_data as a reactive value so it can be accessed and updated within reactive contexts
      plotly_data <- reactiveVal(NULL)
      
      # initializing restyle_colors as a reactive value so it can be accessed and updated within reactive contexts
      restyle_colors <- reactiveVal(NULL)
      
    output$sc_tract_plot <- plotly::renderPlotly({
      d <- data |>
        st_drop_geometry() |>
        filter(variable %in% c(input$sc_tract_x, input$sc_tract_y)) |>
        select(tract = short_name, variable, estimate) |>
        pivot_wider(names_from = variable, values_from = estimate, values_fn = mean) |>
        transmute(tract,
          x = .data[[input$sc_tract_x]],
          y = .data[[input$sc_tract_y]]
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
          "<br>", input$sc_tract_x, ": ", round(x, 2),
          "<br>", input$sc_tract_y, ": ", round(y, 2)
        ),
        hoverinfo = "text",
        marker = list(color = "#8856a7", size = 9, opacity = 0.8)
      ) |>
        plotly::layout(
          xaxis = list(title = input$sc_tract_x),
          yaxis = list(title = input$sc_tract_y)
        ) |>
        plotly::event_register("plotly_click")
    })

    # tract map
    sc_tracts <- data |>
      filter(variable == "Poverty Rate (%)") |>
      select(tract = short_name, neighborhood, ward)
    
    sc_tracts <- sc_tracts |>
      # adding ID for use in selecting tracts on map
      mutate(id = 1:nrow(sc_tracts))
    
    output$sc_tract_map <- renderLeaflet({
      leaflet(sc_tracts) |>
        leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
        addPolygons(
          color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sc_tracts$id
        )
    })
    
    # initializing sel_old as a reactive value so it can be updated within observe
    sel_old <- reactiveVal(NULL)
    
    observe({
      event <- input$sc_tract_map_shape_click
      
      sel <- sc_tracts |>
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
      
      sel <- sc_tracts |> filter(tract == clicked)
      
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
    
    # initializing plotly_school_data as a reactive value so it can be accessed and updated within reactive contexts
    plotly_school_data <- reactiveVal(NULL)
    
    # initializing restyle_school_colors as a reactive value so it can be accessed and updated within reactive contexts
    restyle_school_colors <- reactiveVal(NULL)

    # school scatter
    output$sc_school_plot <- plotly::renderPlotly({
      d <- school_scatter |>
        transmute(short_name,
          x = .data[[input$sc_school_x]],
          y = .data[[input$sc_school_y]]
        ) |>
        drop_na()
      req(nrow(d) > 0)
      
      d <- d |>
        mutate(plotly_row = 1:nrow(d)) |>
        mutate(plotly_id = paste(as.character(plotly_row), short_name))
      
      plotly_school_data(d)
      
      # updating restyle colors according to the data
      restyle_school_colors(rep("#8856a7", nrow(d)))

      plotly::plot_ly(
        d, x = ~x, y = ~y, type = "scatter", mode = "markers",
        key = ~plotly_id, source = "sc_school",
        text = ~ paste0(
          short_name,
          "<br>", input$sc_school_x, ": ", round(x, 2),
          "<br>", input$sc_school_y, ": ", round(y, 2)
        ),
        hoverinfo = "text",
        marker = list(color = "#8856a7", size = 9, opacity = 0.8)
      ) |>
        plotly::layout(
          xaxis = list(title = input$sc_school_x),
          yaxis = list(title = input$sc_school_y)
        ) |>
        plotly::event_register("plotly_click")
    })
    
    school_points <- school_points |>
      # adding ID for use in selecting points on map
      mutate(id = 1:nrow(school_points))

    # school map
    output$sc_school_map <- renderLeaflet({
      leaflet(school_points) |>
        leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
        addCircleMarkers(
          radius = 5, color = "white", weight = 1, fillColor = "#8856a7", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = school_points$id
        )
    })
    
    # initializing sel_school_old as a reactive value so it can be updated within observe
    sel_school_old <- reactiveVal(NULL)
    
    observe({
      
      leafletProxy("sc_school_map") |>
        clearGroup("school_areas")
    
    if (input$school_areas == "Select by Tract") {
      leafletProxy("sc_school_map") |>
        addPolygons(data = tract_areas,
          color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
          label = ~ paste0("Tract: ", sub("Census Tract ", "", tract)),
          layerId = tract_areas$tract, group = "school_areas"
        )
      
      observe({
        event <- input$sc_school_map_shape_click
        
        sel_school <- school_points |>
          filter(tract == event$id)
        
        if (nrow(sel_school) > 0) {
          
          tracts_re_add <- tract_areas |>
            filter(tract == event$id)
        
        leafletProxy("sc_school_map") |>
            removeShape(event$id) |>
          addCircleMarkers(
            data = sel_school, group = "selected",
            radius = 5, color = "white", weight = 1, fillColor = "#be1e2e", fillOpacity = 0.8,
            label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
            layerId = sel_school$id
          ) |>
            addPolygons(data = tracts_re_add,
                        color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                        label = ~ paste0("Tract: ", sub("Census Tract ", "", tract)),
                        layerId = tracts_re_add$tract, group = "school_areas"
            )
        
        selected_school <- sel_school$short_name
        
        plotly_school <- plotly_school_data() |>
          filter(short_name %in% selected_school)
        
        # modifying restyle_school_colors to include new red point
        restyle_school_colors_modify <- restyle_school_colors()
        restyle_school_colors_modify[plotly_school$plotly_row] <- "#be1e2e"
        restyle_school_colors(restyle_school_colors_modify)
        
        plotly::plotlyProxy("sc_school_plot") |>
          plotly::plotlyProxyInvoke(
            method = "update",
            list(marker = list(color = restyle_school_colors(), size = 9, opacity = 0.8))
          )
        
        sel_school_old(sel_school)
        }
      }) |>
        bindEvent(input$sc_school_map_shape_click)
    }
      
      if (input$school_areas == "Select by Ward") {
        leafletProxy("sc_school_map") |>
          addPolygons(data = wards_projected,
                      color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                      label = ~ paste0("Ward: ", sub("Ward ", "", ward)),
                      layerId = wards_projected$ward, group = "school_areas"
          )
        
        observe({
          event <- input$sc_school_map_shape_click
          
          sel_school <- school_points |>
            filter(ward == event$id)
          
          if (nrow(sel_school) > 0) {
            
            wards_re_add <- wards_projected |>
              filter(ward == event$id)
            
            leafletProxy("sc_school_map") |>
              removeShape(event$id) |>
              addCircleMarkers(
                data = sel_school, group = "selected",
                radius = 5, color = "white", weight = 1, fillColor = "#be1e2e", fillOpacity = 0.8,
                label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
                layerId = sel_school$id
              ) |>
              addPolygons(data = wards_re_add,
                          color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                          label = ~ paste0("Ward: ", sub("Ward ", "", ward)),
                          layerId = wards_re_add$ward, group = "school_areas"
              )
            
            selected_school <- sel_school$short_name
            
            plotly_school <- plotly_school_data() |>
              filter(short_name %in% selected_school)
            
            # modifying restyle_school_colors to include new red point
            restyle_school_colors_modify <- restyle_school_colors()
            restyle_school_colors_modify[plotly_school$plotly_row] <- "#be1e2e"
            restyle_school_colors(restyle_school_colors_modify)
            
            plotly::plotlyProxy("sc_school_plot") |>
              plotly::plotlyProxyInvoke(
                method = "update",
                list(marker = list(color = restyle_school_colors(), size = 9, opacity = 0.8))
              )
            
            sel_school_old(sel_school)
          }
        }) |>
          bindEvent(input$sc_school_map_shape_click)
      }
      
      if (input$school_areas == "No") {
        observe({
          event <- input$sc_school_map_marker_click
          
          print(event$id)
          
          sel_school <- school_points |>
            filter(id == event$id)
          
          print(sel_school)
          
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
              method = "update",
              list(marker = list(color = restyle_school_colors(), size = 9, opacity = 0.8))
            )
          
          sel_school_old(sel_school)
        }) |>
          bindEvent(input$sc_school_map_marker_click)
      }
    }) |>
      bindEvent(input$school_areas)

    # school highlight
    observeEvent(plotly::event_data("plotly_click", source = "sc_school"), {
      clicked_id <- plotly::event_data("plotly_click", source = "sc_school")$key
      match_id <- as.numeric(gsub(" .*", "", clicked_id))
      clicked <- substr(clicked_id, nchar(match_id) + 2, nchar(clicked_id))
      
      sel_school <- school_points |> filter(short_name == clicked)
      
      # modifying restyle_colors to include new red point
      restyle_school_colors_modify <- restyle_school_colors()
      restyle_school_colors_modify[match_id] <- "#be1e2e"
      restyle_school_colors(restyle_school_colors_modify)
      
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_school_colors(), size = 9, opacity = 0.8))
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
          clearGroup("school_areas") |>
        addCircleMarkers(
          data = sel_school_old(),
          radius = 5, color = "white", weight = 1, fillColor = "#8856a7", fillOpacity = 0.8,
          label = ~ paste0(short_name, " | ", "Tract: ", sub("Census Tract ", "", tract), " | ", neighborhood, ", ", ward),
          layerId = sel_school_old()$id
        )
        
        if (input$school_areas == "Select by Tract") {
          
          leafletProxy("sc_school_map") |>
            addPolygons(data = tract_areas,
                        color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                        label = ~ paste0("Tract: ", sub("Census Tract ", "", tract)),
                        layerId = tract_areas$tract, group = "school_areas"
            )
        }
        
        if (input$school_areas == "Select by Ward") {
          
          leafletProxy("sc_school_map") |>
            addPolygons(data = wards_projected,
                        color = "white", weight = 1, fillColor = "grey", fillOpacity = 0.5,
                        label = ~ paste0("Ward: ", sub("Ward ", "", ward)),
                        layerId = wards_projected$ward, group = "school_areas"
            )
        }
      }
    }) |>
      bindEvent(input$sc_school_x, input$sc_school_y, input$clear_school_selection, ignoreInit = TRUE)
    
    # resetting graph when selection is cleared
    observe({
      restyle_school_colors(rep("#8856a7", nrow(plotly_school_data())))
      
      plotly::plotlyProxy("sc_school_plot") |>
        plotly::plotlyProxyInvoke(
          method = "update",
          list(marker = list(color = restyle_school_colors(), size = 9, opacity = 0.8))
        )
    }) |>
      bindEvent(input$clear_school_selection)
    
    # 4.1.7 Mockup Clusters Tab ----
    # Pass the full sf object, or convert sfc back using st_as_sf()
      pts <- st_as_sf(schools_clustering_cleaned_ind) 
      
      clusters_data <- reactive ({
        d <- pts 
        if (input$cluster_var != "All Clusters"){
          selected_cluster <- as.numeric(
            gsub("Cluster ", "", input$cluster_var)
          ) -1
          d <- d |>
            filter(cluster == selected_cluster)
        }
        d
      })
      output$clusters_map <- renderLeaflet({
        d <- clusters_data()
        cluster_colors <- c(
          "0" = "#FOFFFF",
          "1" = "#B0E2FF",
          "2" = "#AB82FF",
          "3" = "#5D478B"
          
        )
        
        leaflet(d) |>
          leaflet::addProviderTiles("Stadia.StamenTonerLite") |>
          addCircleMarkers(

            radius = 5, 
            weight = 1, 
            #color = "black",
            fillColor = ~case_when(
              cluster == 0 ~ "#B9DDF2",
              cluster == 1 ~ "#8CBAE8",
              cluster == 2 ~ "#9279C5",
              cluster == 3 ~ "#593A91",
              TRUE ~ "#808080"
            ), 
            fillOpacity = 0.8, 
            label = ~ paste0("School: ", SCHOOL_NAM,
                             " | Cluster: ", cluster + 1),
            layerId = ~SCHOOL_NAM
          ) |>
          addLegend(
            position = "bottomright",
            colors = c(
              "#B9DDF2",
              "#8CBAE8",
              "#9279C5",
              "#593A91"),
            labels = paste("Cluster", 1:4),
            title = "Cluster Assignments",
            opacity = 0.9
          )
      })
      
    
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
      # Demographic summary statistics
      output$demographic_summary <- renderTable({
        summary_stats_cluster(clusters_data(), demographic_var_clustering)
      })
      
      # School-level summary statistics
      output$school_summary <- renderTable({
        summary_stats_cluster(clusters_data(), school_var_clustering)
      })
      
    
    
  }

    # 5.1 Run App ----
  # this is what runs shiny app
  shinyApp(ui = ui, server = server)
}

# una is it cool if we include this? to call load function 
load(new_data = FALSE)
