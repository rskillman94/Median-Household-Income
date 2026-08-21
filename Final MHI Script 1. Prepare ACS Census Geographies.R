# ======================================================================================================
# Script: 1. Prepare ACS Census Geographies.R
# Author: Rachel Skillman
# Date Created: 2026-07-31
# Date Updated: 2026-08-03
#
# Description:
# This script downloads and prepares American Community Survey (ACS) Median Household Income 
# (MHI) and population data for California Census geographies, including Block Groups, Census 
# Tracts, Places, and ZIP Code Tabulation Areas (ZCTAs). Current geographic boundaries are 
# paired with the most recent available ACS estimates (2024-2020), using the latest non-missing 
# MHI value when data are unavailable in the current year. The resulting dataset contains all 4 
# census types and serves as an input for subsequent scripts that estimate water system-level MHI.
# The output data set is called census_geographies.rds or census_geographies.gpkg.
# ======================================================================================================

# Give Chat the full set of code and see if all packages listed are necessary
# Find a better Working Directory - set up Git but that's all down the road, you learned so much but now you forgot
# Maybe you should start with this in Git? idk
# Are there any downsides to tidycensus 
# Have the code set up for tidycensus but have separate instructions and script for downloading manually 
# Still open question whether or not to use cb = F/T? Do we need this level of detail? run code both ways and see if you get the same results - also compare the files sizes
# are all the object/variable names as intuitive as they can be?
# Do better commenting code 
# Update the descriptions of what functions are doing

#### SET-UP ENVIRONMENT ####

# Set Working Directory

setwd("C:/Users/RSkillman/Downloads") 

# Load Libraries

# List of required packages
packages <- c(
  "here",        # find project root for version control 
  "keyring",     # securely store and retrieve API keys or passwords
  "openxlsx",    # write excel files
  "purrr",       # for iterating over lists and columns
  "readxl",      # read Excel files (.xls and .xlsx)
  "readr",       # read/write CSV and other delimited files efficiently
  "rstudioapi",  # for GUI-style pop-up user input responses
  "sf",          # handle spatial vector data (shapefiles, geojson, etc.)
  "spdep",       # spatial dependence and spatial econometrics tools
  "tidycensus",  # access US Census and ACS data easily
  "tictoc",      # measure how long code takes to run
  "tidyverse",   # collection of data wrangling and visualization packages (dplyr, ggplot2, etc.)
  "tigris"       # download and work with US Census TIGER/Line shapefiles
)

# Install and load required packages
for (pkg in packages) {
  
  # Install package if missing
  if (!requireNamespace(pkg, quietly = TRUE)) {
    try(install.packages(pkg), silent = TRUE)  # won't stop script if install fails
  }
  
  # Load the package
  library(pkg, character.only = TRUE)
}

tic("MHI Script 1. Prepare ACS Census Geographies")

# Define projection (EPSG:3310 – NAD83 / California Albers)
projection_crs <- 3310 #ca_albers

# Check whether a Census API key is already available
if (Sys.getenv("CENSUS_API_KEY") == "") {
  
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    census_key <- rstudioapi::askForPassword(
      "Enter your Census API key"
    )
  } else {
    census_key <- readline("Enter your Census API key: ")
  }
  
  tidycensus::census_api_key(
    census_key,
    install = TRUE,
    overwrite = TRUE
  )
  
  message("Census API key installed. Restart R before rerunning the script.") #should we edit this message so it doesn't make you think you need to restart
}

# Prevents you from needing to restart R
readRenviron("~/.Renviron")

options(
  tigris_use_cache = TRUE,
  tigris_class = "sf"
)

cat("Environment ready ✅\n")


#### WRITE FUNCTION TO GET ACS DATA FROM TIDYCENSUS ####

years <- 2024:2020

# Function to get ACS data
get_acs_geography <- function(
    
  #function arguments
    geography,
    year,
    geometry = FALSE,
    prefix = toupper(gsub(" ", "_", geography))
) {
  
  id_columns <- c("GEOID", "NAME")
  if (geometry) id_columns <- c(id_columns, "geometry")
  
  data <- tidycensus::get_acs(
    geography = geography,
    variables = c(
      total_pop = "B01003_001",
      MHI = "B19013_001"
    ),
    state = "CA",
    year = year,
    survey = "acs5",
    geometry = geometry
  ) %>%
    tidyr::pivot_wider(
      id_cols = all_of(id_columns),
      names_from = variable,
      values_from = c(estimate, moe)
    )
  
  if (geometry) {
    data %>%
      dplyr::transmute(
        GEOID,
        GEO_NAME = NAME,
        geometry,
        POP = estimate_total_pop,
        POP_MOE = moe_total_pop,
        MHI = case_when(
          estimate_MHI == 250001 ~ 250000,
          estimate_MHI == 2499 ~ 2500,
          TRUE ~ estimate_MHI
        ),
        MHI_MOE = moe_MHI
      ) %>%
      sf::st_transform(projection_crs)
    
  } else {
    data %>%
      dplyr::transmute(
        GEOID,
        GEO_NAME = NAME,
        POP = estimate_total_pop,
        POP_MOE = moe_total_pop,
        MHI = case_when(
          estimate_MHI == 250001 ~ 250000,
          estimate_MHI == 2499 ~ 2500,
          TRUE ~ estimate_MHI
        ),
        MHI_MOE = moe_MHI
      )
  }
}

get_acs_geography <- function(
    geography,
    year,
    geometry = FALSE,
    state = "CA"
) {
  
  id_columns <- c("GEOID", "NAME")
  if (geometry) id_columns <- c(id_columns, "geometry")
  
  acs_args <- list(
    geography = geography,
    variables = c(
      total_pop = "B01003_001",
      MHI = "B19013_001"
    ),
    year = year,
    survey = "acs5",
    geometry = geometry
  )
  
  # Only add state for geographies that support it
  if (!is.null(state)) {
    acs_args$state <- state
  }
  
  data <- do.call(tidycensus::get_acs, acs_args) %>%
    tidyr::pivot_wider(
      id_cols = all_of(id_columns),
      names_from = variable,
      values_from = c(estimate, moe)
    )
  
  if (geometry) {
    data %>%
      dplyr::transmute(
        GEOID,
        GEO_NAME = NAME,
        geometry,
        POP = estimate_total_pop,
        POP_MOE = moe_total_pop,
        MHI = case_when(
          estimate_MHI == 250001 ~ 250000,
          estimate_MHI == 2499 ~ 2500,
          TRUE ~ estimate_MHI
        ),
        MHI_MOE = moe_MHI
      ) %>%
      sf::st_transform(projection_crs)
    
  } else {
    data %>%
      dplyr::transmute(
        GEOID,
        GEO_NAME = NAME,
        POP = estimate_total_pop,
        POP_MOE = moe_total_pop,
        MHI = case_when(
          estimate_MHI == 250001 ~ 250000,
          estimate_MHI == 2499 ~ 2500,
          TRUE ~ estimate_MHI
        ),
        MHI_MOE = moe_MHI
      )
  }
}
#### LOAD ACS PLACE DATA ####

# Current geography reference (2024 boundaries + geometry)
place_geom_2024 <- get_acs_geography(
  geography = "place",
  year = 2024,
  geometry = TRUE
) %>%
  mutate(CENSUS_AREA = as.numeric(st_area(geometry)) / 1e6)

# Historical ACS data (no geometry)
place_all <- map_dfr(
  years,
  ~get_acs_geography(
    geography = "place",
    year = .x
  ) %>%
    mutate(YEAR = .x)
)


# Get the 2024 pop and boundary
place_pop_2024 <- place_geom_2024 %>%
  select(
    GEOID,
    CENSUS_POP = POP,
    CENSUS_AREA
  )

# Get the most recent MHI
place_mhi_final <- place_all %>%
  arrange(GEOID, desc(YEAR)) %>%
  group_by(GEOID) %>%
  filter(!is.na(MHI)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    GEOID,
    MHI,
    MOE = MHI_MOE,
    MHI_SOURCE = paste0(YEAR, " PLACE")
  )

fullplace_data_final <- place_pop_2024 %>%
  left_join(place_mhi_final, by = "GEOID") %>%
  mutate(MHI_SOURCE = ifelse(is.na(MHI_SOURCE), "PLACE MHI MISSING", MHI_SOURCE),
         MOE = ifelse(is.na(MOE) & MHI_SOURCE != "PLACE MHI MISSING", 0, MOE)) %>%
  dplyr::select(
    GEOID,
    CENSUS_AREA,
    CENSUS_POP,
    MHI,
    MOE,
    MHI_SOURCE,
    geometry
  ) %>%
  arrange(GEOID) %>%
  mutate(CENSUS_TYPE = "PLACE")
#compared to the old version of the data, this no longer has Crane Creek CDP (0616886) - so 1618 instead of 1619

place_missing_mhi <- fullplace_data_final %>%
  filter(is.na(MHI)) %>% 
  mutate(MISSING_MHI = 1) %>%
  dplyr::select(GEOID, MISSING_MHI) %>%
  st_drop_geometry()


#### LOAD ACS TRACT DATA ####

# Current geography reference (2024 boundaries + geometry)
tract_geom_2024 <- get_acs_geography(
  geography = "tract",
  year = 2024,
  geometry = TRUE
) %>%
  mutate(CENSUS_AREA = as.numeric(st_area(geometry)) / 1e6)

# Historical ACS data (no geometry)
tract_all <- map_dfr(
  years,
  ~get_acs_geography(
    geography = "tract",
    year = .x
  ) %>%
    mutate(YEAR = .x)
)

# Get the 2024 pop and boundary
tract_pop_2024 <- tract_geom_2024 %>%
  select(
    GEOID,
    CENSUS_POP = POP,
    CENSUS_AREA
  )

# Get the most recent MHI
tract_mhi_final <- tract_all %>%
  arrange(GEOID, desc(YEAR)) %>%
  group_by(GEOID) %>%
  filter(!is.na(MHI)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    GEOID,
    MHI,
    MOE = MHI_MOE,
    MHI_SOURCE = paste0(YEAR, " TRACT")
  )

fulltract_data_final <- tract_pop_2024 %>%
  left_join(tract_mhi_final, by = "GEOID") %>%
  mutate(MHI_SOURCE = ifelse(is.na(MHI_SOURCE), "TRACT MHI MISSING", MHI_SOURCE),
         MOE = ifelse(is.na(MOE) & MHI_SOURCE != "TRACT MHI MISSING", 0, MOE)) %>%
  dplyr::select(
    GEOID,
    CENSUS_AREA,
    CENSUS_POP,
    MHI,
    MOE,
    MHI_SOURCE,
    geometry
  ) %>%
  arrange(GEOID) %>%
  mutate(CENSUS_TYPE = "TRACT")

tract_missing_mhi <- fulltract_data_final %>%
  filter(is.na(MHI)) %>% 
  mutate(MISSING_MHI = 1) %>%
  dplyr::select(GEOID, MISSING_MHI) %>%
  st_drop_geometry()


#### LOAD ACS BLOCK GROUP DATA ####

# Current geography reference (2024 boundaries + geometry)
bg_geom_2024 <- get_acs_geography(
  geography = "block group",
  year = 2024,
  geometry = TRUE
) %>%
  mutate(CENSUS_AREA = as.numeric(st_area(geometry)) / 1e6)

# Historical ACS data (no geometry)
bg_all <- map_dfr(
  years,
  ~get_acs_geography(
    geography = "block group",
    year = .x
  ) %>%
    mutate(YEAR = .x)
)

# Get the 2024 pop and boundary
bg_pop_2024 <- bg_geom_2024 %>%
  select(
    GEOID,
    CENSUS_POP = POP,
    CENSUS_AREA
  )

# Get the most recent MHI
bg_mhi_final <- bg_all %>%
  arrange(GEOID, desc(YEAR)) %>%
  group_by(GEOID) %>%
  filter(!is.na(MHI)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    GEOID,
    MHI,
    MOE = MHI_MOE,
    MHI_SOURCE = paste0(YEAR, " BLOCKGROUP")
  )

fullbg_data_final <- bg_pop_2024 %>%
  left_join(bg_mhi_final, by = "GEOID") %>%
  mutate(MHI_SOURCE = ifelse(is.na(MHI_SOURCE), "BLOCKGROUP MHI MISSING", MHI_SOURCE),
         MOE = ifelse(is.na(MOE) & MHI_SOURCE != "BLOCKGROUP MHI MISSING", 0, MOE)) %>%
  dplyr::select(
    GEOID,
    CENSUS_AREA,
    CENSUS_POP,
    MHI,
    MOE,
    MHI_SOURCE,
    geometry
  ) %>%
  arrange(GEOID) %>%
  mutate(CENSUS_TYPE = "BLOCKGROUP")

bg_missing_mhi <- fullbg_data_final %>%
  filter(is.na(MHI)) %>% 
  mutate(MISSING_MHI = 1) %>%
  dplyr::select(GEOID, MISSING_MHI) %>%
  st_drop_geometry()


#### LOAD ACS ZCTA DATA ####

# Get CA boundary from tracts to limit ZCTA
ca_boundary <- tract_geom_2024 %>%
  st_make_valid() %>%
  summarise(geometry = st_union(geometry)) %>%
  st_as_sf()

# Current geography reference (2024 boundaries + geometry)

# Use 2020 ZCTA to get only the GEOIDs you need and do the filtering that way (explain the cb situation)
zcta_ca_geoids <- tigris::zctas(
  year = 2020,
  cb = TRUE
) %>%
  st_transform(projection_crs) %>%
  st_filter(ca_boundary, .predicate = st_intersects) %>% 
  st_drop_geometry() %>%
  dplyr::select(GEOID = GEOID20) %>%
  pull(GEOID)


#two options - not using the function to get this OR you could update function - for now just get it alone
zcta_geom_2024 <- tidycensus::get_acs(
  geography = "zcta",
  variables = c(
    total_pop = "B01003_001",
    MHI = "B19013_001"
  ),
  year = 2024,
  survey = "acs5",
  geometry = TRUE,
  cb = FALSE
) %>%
  tidyr::pivot_wider(
    id_cols = c(GEOID, NAME, geometry),
    names_from = variable,
    values_from = c(estimate, moe)
  ) %>%
  dplyr::transmute(
    GEOID,
    GEO_NAME = NAME,
    geometry,
    POP = estimate_total_pop,
    POP_MOE = moe_total_pop,
    MHI = case_when(
      estimate_MHI == 250001 ~ 250000,
      estimate_MHI == 2499 ~ 2500,
      TRUE ~ estimate_MHI
    ),
    MHI_MOE = moe_MHI
  ) %>%
  filter(GEOID %in% c(zcta_ca_geoids)) %>%
  mutate(CENSUS_AREA = as.numeric(st_area(geometry)) / 1e6)

# Historical ACS data (no geometry)
zcta_all <- map_dfr(
  years,
  ~get_acs_geography(
    geography = "zcta",
    year = .x,
    state = NULL #Need this for ZCTA only
  ) %>%
    mutate(YEAR = .x)
)


# Get the 2024 pop and boundary
zcta_pop_2024 <- zcta_geom_2024 %>%
  select(
    GEOID,
    CENSUS_POP = POP,
    CENSUS_AREA
  ) 

# Get the most recent MHI
zcta_mhi_final <- zcta_all %>%
  arrange(GEOID, desc(YEAR)) %>%
  group_by(GEOID) %>%
  filter(!is.na(MHI)) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    GEOID,
    MHI,
    MOE = MHI_MOE,
    MHI_SOURCE = paste0(YEAR, " ZCTA")
  )

fullzcta_data_final <- zcta_pop_2024 %>%
  left_join(zcta_mhi_final, by = "GEOID") %>%
  mutate(MHI_SOURCE = ifelse(is.na(MHI_SOURCE), "ZCTA MHI MISSING", MHI_SOURCE),
         MOE = ifelse(is.na(MOE) & MHI_SOURCE != "ZCTA MHI MISSING", 0, MOE)) %>%
  dplyr::select(
    GEOID,
    CENSUS_AREA,
    CENSUS_POP,
    MHI,
    MOE,
    MHI_SOURCE,
    geometry
  ) %>%
  arrange(GEOID) %>%
  mutate(CENSUS_TYPE = "ZCTA") %>%
  st_transform(projection_crs)

zcta_missing_mhi <- fullzcta_data_final %>%
  filter(is.na(MHI)) %>% 
  mutate(MISSING_MHI = 1) %>%
  dplyr::select(GEOID, MISSING_MHI) %>%
  st_drop_geometry()


#### JOIN ALL CENSUS AREAS TOGETHER ####
all_census <- rbind(
 fullplace_data_final,
 fullzcta_data_final,
 fulltract_data_final,
 fullbg_data_final
) %>%
  st_make_valid()

#### SAVE CENSUS GEOPACKAGE ####

sf::st_write(
  all_census,
  "census_geographies.gpkg",
  delete_dsn = TRUE
)

# Can only be used in R
saveRDS(
  all_census,
  "census_geographies.rds"
) #save in an intermediate data folder

#file.size("census_geographies.rds")
#file.size("census_geographies.gpkg")

#print dimensions and stuff so people know what to expect

# Write a function to get place data 

# Function: get_place_data
#
# Purpose:
#   Retrieves Census American Community Survey (ACS) 5-year estimates for
#   California Census Places, including total population and median household
#   income (MHI). The function formats the ACS output into a standardized
#   dataset for use in MHI calculations and place-level geographic analysis.
#
# Inputs:
#   year     - ACS 5-year estimate year to retrieve (e.g., 2024, 2023)
#   geometry - Logical value indicating whether to include Census Place
#              boundary geometry. Geometry is typically only requested for
#              the most recent ACS year so that current boundaries can be
#              paired with historical ACS estimates.
#
# Data retrieved:
#   - Total population (ACS table B01003)
#   - Median household income (ACS table B19013)
#   - Margin of error for both estimates
#
# Output:
#   Returns a dataframe (or sf object if geometry = TRUE) containing:
#   - GEOID
#   - Place name
#   - Population estimate and margin of error
#   - Median household income estimate and margin of error
#
# Notes:
#   - Census MHI values of 250001 and 2499 represent top-coded/open-ended
#     ACS values and are recoded to 250000 and 2500, respectively.
#   - Geometry is optional because ACS boundaries can change between years.
#     The workflow uses the most recent place boundaries while allowing
#     historical ACS estimates to be used when current-year estimates are
#     unavailable.


toc()
# MHI Script 1. Prepare ACS Census Geographies:: 104.6 sec elapsed
