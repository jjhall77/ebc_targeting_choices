#==============================================================================
# 00_load_data.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Load and prepare all data objects for targeting analysis
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")
#
# OUTPUTS:
#   This script creates the following objects in your environment:
#
#   SPATIAL INFRASTRUCTURE:
#     - physical_blocks      : Physical block geometries (sf, MULTILINESTRING)
#     - intersection_nodes   : Intersection point geometries (sf, POINT)
#     - intersection_to_blocks : Node → adjacent blocks crosswalk (tibble w/ list col)
#     - nypp                 : NYPD precinct polygons (sf, MULTIPOLYGON)
#     - nynta                : NYC Neighborhood Tabulation Areas (sf, MULTIPOLYGON)
#     - nycha                : NYCHA developments with >3 buildings (sf, MULTIPOLYGON)
#
#   CRIME DATA (sf objects, filtered to valid coordinates):
#     - shootings_sf         : NYPD shooting incidents
#     - shots_fired_sf       : Shots fired (no victim hit), combined from 2 sources
#     - complaints_sf        : All complaints with outdoor flag
#
#   FACILITY DATA (sf objects):
#     - hospitals_sf              : NYC hospital locations
#     - nypd_precinct_locations_sf: NYPD precinct station house locations
#
#   PARAMETERS:
#     - START_DATE, END_DATE : Baseline period bounds
#     - CHI_WEIGHTS          : Crime Harm Index weights
#
#==============================================================================

# Load required packages
library(here)
library(tidyverse)
library(janitor)
library(sf)
library(lubridate)

cat("\n")
cat(strrep("=", 70), "\n")
cat("EBC DATA LOADING SCRIPT\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# PARAMETERS
#==============================================================================

# Baseline period: 5 years ending September 30, 2025
END_DATE   <- as.Date("2025-09-30")
START_DATE <- as.Date("2020-10-01")

# Target sample sizes (200 and 400 are primary; 300 included for reference)
TARGET_NS <- c(200, 300, 400)
TARGET_NS_PRIMARY <- c(200, 400)  # For focused reporting

# Intersection proximity threshold (feet) - crimes within this distance of an
# intersection node get split across adjacent blocks
INTERSECTION_THRESHOLD <- 50  # feet (CRS 2263 is in US survey feet)

# CHI Weights (updated values in days)
CHI_WEIGHTS <- list(
  murder         = 5483,
  robbery        = 3144,
  felony_assault = 1991,
  misd_assault   = 178,
  shooting       = 5475,
  shots_fired    = 3380
)

cat("PARAMETERS:\n")
cat("  Baseline period: ", as.character(START_DATE), " to ", as.character(END_DATE), "\n", sep = "")
cat("  Target sample sizes: ", paste(TARGET_NS, collapse = ", "), "\n", sep = "")
cat("  Intersection threshold: ", INTERSECTION_THRESHOLD, " feet\n", sep = "")
cat("\n")

#==============================================================================
# SECTION 1: SPATIAL INFRASTRUCTURE
#==============================================================================

cat("LOADING SPATIAL INFRASTRUCTURE...\n")
cat(strrep("-", 40), "\n")

# Physical blocks (street segments between intersections)
physical_blocks <- st_read(
  here("data", "physical_blocks.gpkg"),
  quiet = TRUE
) %>%
  st_transform(2263)
cat("  physical_blocks:", format(nrow(physical_blocks), big.mark = ","), "blocks\n")

# Intersection nodes (point geometries where streets meet)
intersection_nodes <- st_read(
  here("data", "intersection_nodes.gpkg"),
  quiet = TRUE
) %>%
  st_transform(2263)
cat("  intersection_nodes:", format(nrow(intersection_nodes), big.mark = ","), "nodes\n")

# Intersection to blocks crosswalk (key allocation table)
intersection_to_blocks <- readRDS(here("data", "intersection_to_blocks.rds"))
cat("  intersection_to_blocks:", format(nrow(intersection_to_blocks), big.mark = ","), "mappings\n")

# NYPD precinct polygons
nypp <- st_read(
  here("data", "nypp_25d"),
  quiet = TRUE
) %>%
  st_transform(2263) %>%
  clean_names()
cat("  nypp:", nrow(nypp), "precincts\n")

# NYC Neighborhood Tabulation Areas
nynta <- st_read(
  here("data", "nynta2020_25d"),
  quiet = TRUE
) %>%
  st_transform(2263) %>%
  clean_names()
cat("  nynta:", nrow(nynta), "NTAs\n")

# NYCHA developments (filter to >3 buildings)
nycha <- read_sf(here("data", "NYCHA_developments_public")) %>%
  clean_names() %>%
  st_set_crs(3857) %>%
  st_transform(2263) %>%
  filter(dwell_bldg > 3)
cat("  nycha (>3 buildings):", nrow(nycha), "developments\n")

#==============================================================================
# SECTION 2: CRIME CLASSIFICATION DEFINITIONS
#==============================================================================

cat("\nSETTING UP CRIME CLASSIFICATIONS...\n")
cat(strrep("-", 40), "\n")

# KY codes for crime types
# Source: NYPD complaint data codebook
VIOLENT_KY <- c(101, 105, 106, 344)
#   101 = Murder & Non-Negligent Manslaughter
#   105 = Robbery
#   106 = Felony Assault
#   344 = Misdemeanor Assault (Assault 3)

FELONY_VIOLENT_KY <- c(101, 105, 106)
#   Excludes 344 (misdemeanor assault)

cat("  VIOLENT_KY (all):", paste(VIOLENT_KY, collapse = ", "), "\n")
cat("  FELONY_VIOLENT_KY:", paste(FELONY_VIOLENT_KY, collapse = ", "), "\n")

# Location keywords for outdoor/street classification
OUTSIDE_LOC_KEYWORDS <- c(
  "FRONT OF", "OPPOSITE OF", "OUTSIDE", "REAR OF",
  "STREET", "IN STREET", "SIDEWALK"
)

OUTSIDE_PREM_KEYWORDS <- c(
  "PARK", "STREET", "PUBLIC PLACE", "HIGHWAY",
  "BRIDGE", "SIDEWALK", "VACANT LOT",
  "PUBLIC HOUSING AREA", "OUTSIDE"
)

OUTSIDE_LOC_PATTERN  <- str_c(OUTSIDE_LOC_KEYWORDS, collapse = "|")
OUTSIDE_PREM_PATTERN <- str_c(OUTSIDE_PREM_KEYWORDS, collapse = "|")

#==============================================================================
# SECTION 3: NYPD COMPLAINT DATA
#==============================================================================

cat("\nLOADING NYPD COMPLAINT DATA...\n")
cat(strrep("-", 40), "\n")

# Load current year complaints
complaints_current <- read_csv(
  here("data", "NYPD_Complaint_Data_Current_(Year_To_Date)_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))
cat("  complaints_current:", format(nrow(complaints_current), big.mark = ","), "records\n")

# Load historic complaints
complaints_historic <- read_csv(
  here("data", "NYPD_Complaint_Data_Historic_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))
cat("  complaints_historic:", format(nrow(complaints_historic), big.mark = ","), "records\n")

# Combine, filter, and convert to sf
complaints_sf <- bind_rows(complaints_historic, complaints_current) %>%
  # Remove menacing (not relevant for place-based intervention)
  filter(!pd_cd %in% c(111, 113, 186)) %>%
  # Remove rape (geocoding quality issues)
  filter(!ofns_desc == "RAPE") %>%
  # No subway crime
  filter(jurisdiction_code != 1) %>%
  # Valid coordinates only
  filter(!is.na(x_coord_cd), !is.na(y_coord_cd)) %>%
  # Add date and outdoor flag
  mutate(
    date = mdy(rpt_dt),
    loc_of_occur_desc = str_to_upper(coalesce(loc_of_occur_desc, "")),
    prem_typ_desc     = str_to_upper(coalesce(prem_typ_desc, "")),
    is_outdoor = str_detect(loc_of_occur_desc, OUTSIDE_LOC_PATTERN) |
                 str_detect(prem_typ_desc, OUTSIDE_PREM_PATTERN)
  ) %>%
  # Filter to baseline period
  filter(date >= START_DATE & date <= END_DATE) %>%
  # Convert to sf
  st_as_sf(
    coords = c("x_coord_cd", "y_coord_cd"),
    crs    = 2263,
    remove = FALSE
  )

cat("  complaints_sf (baseline period):", format(nrow(complaints_sf), big.mark = ","), "records\n")

# Clean up
rm(complaints_current, complaints_historic)

#==============================================================================
# SECTION 4: NYPD SHOOTING DATA
#==============================================================================

cat("\nLOADING NYPD SHOOTING DATA...\n")
cat(strrep("-", 40), "\n")

# Load historic shootings
shootings_historic <- read_csv(
  here("data", "NYPD_Shooting_Incident_Data_(Historic)_20251215.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(statistical_murder_flag = as.character(statistical_murder_flag))

# Load current year shootings
shootings_current <- read_csv(
  here("data", "NYPD_Shooting_Incident_Data_(Year_To_Date)_20251215.csv"),
  show_col_types = FALSE
) %>%
  clean_names()

# Combine and create sf object
shootings_sf <- bind_rows(shootings_historic, shootings_current) %>%
  filter(!is.na(x_coord_cd), !is.na(y_coord_cd)) %>%
  mutate(date = mdy(occur_date)) %>%
  filter(date >= START_DATE & date <= END_DATE) %>%
  st_as_sf(
    coords = c("x_coord_cd", "y_coord_cd"),
    crs = 2263,
    remove = FALSE
  )

cat("  shootings_sf (baseline):", format(nrow(shootings_sf), big.mark = ","), "incidents\n")
cat("    Date range:", as.character(min(shootings_sf$date)), "to", 
    as.character(max(shootings_sf$date)), "\n")

# Clean up
rm(shootings_historic, shootings_current)

#==============================================================================
# SECTION 5: SHOTS FIRED DATA
#==============================================================================

cat("\nLOADING SHOTS FIRED DATA...\n")
cat(strrep("-", 40), "\n")

# Load older shots fired data (2017-2022)
shots_fired_since_2017 <- read_csv(
  here("data", "sf_since_2017.csv"),
  show_col_types = FALSE
) %>%
  clean_names()
cat("  shots_fired_since_2017:", format(nrow(shots_fired_since_2017), big.mark = ","), "records\n")

# Load newer shots fired data (2022+)
shots_fired_new <- read_csv(
  here("data", "shots_fired_new.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(date = mdy(rec_create_dt))
cat("  shots_fired_new:", format(nrow(shots_fired_new), big.mark = ","), "records\n")

# Define temporal handoff point
# The two datasets overlap; we use shots_fired_new starting from its earliest date
cutoff_date <- min(shots_fired_new$date, na.rm = TRUE)
cat("  Temporal cutoff:", as.character(cutoff_date), "\n")
cat("    sf_since_2017: records BEFORE", as.character(cutoff_date), "\n")
cat("    shots_fired_new: records FROM", as.character(cutoff_date), "onward\n")

# Standardize older dataset
sf_2017_std <- shots_fired_since_2017 %>%
  mutate(date = mdy(rpt_dt)) %>%
  filter(date < cutoff_date) %>%
  transmute(
    source = "shots_fired_since_2017",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(pct),
    x = as.numeric(x_coord_cd),
    y = as.numeric(y_coord_cd)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

# Standardize newer dataset
sf_new_std <- shots_fired_new %>%
  filter(date >= cutoff_date) %>%
  transmute(
    source = "shots_fired_new",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(cmplnt_pct_cd),
    x = as.numeric(x_coordinate_code),
    y = as.numeric(y_coordinate_code)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

# Combine, deduplicate, filter to baseline, and convert to sf
shots_fired_sf <- bind_rows(sf_2017_std, sf_new_std) %>%
  distinct(cmplnt_key, .keep_all = TRUE) %>%
  filter(!is.na(x), !is.na(y)) %>%
  filter(date >= START_DATE & date <= END_DATE) %>%
  st_as_sf(coords = c("x", "y"), crs = 2263, remove = FALSE)

cat("  shots_fired_sf (baseline):", format(nrow(shots_fired_sf), big.mark = ","), "incidents\n")
cat("    Date range:", as.character(min(shots_fired_sf$date)), "to", 
    as.character(max(shots_fired_sf$date)), "\n")

# Clean up
rm(shots_fired_since_2017, shots_fired_new, sf_2017_std, sf_new_std, cutoff_date)

#==============================================================================
# SECTION 6: FACILITY DATA
#==============================================================================

cat("\nLOADING FACILITY DATA...\n")
cat(strrep("-", 40), "\n")

# NYPD precinct station house locations
nypd_precinct_locations <- read_csv(
  here("data", "nypd_precinct_locations.csv"),
  show_col_types = FALSE
) %>%
  clean_names()

nypd_precinct_locations_sf <- nypd_precinct_locations %>%
  filter(!is.na(longitude), !is.na(latitude)) %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(2263)
cat("  nypd_precinct_locations_sf:", nrow(nypd_precinct_locations_sf), "locations\n")

# Hospital locations
hospitals <- read_csv(
  here("data", "Health_Facility_General_Information_20260115.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  filter(facility_county %in% c("Bronx", "Queens", "New York", "Richmond", "Kings")) %>%
  filter(description == "Hospital")

hospitals_sf <- hospitals %>%
  filter(!is.na(facility_latitude), !is.na(facility_longitude)) %>%
  st_as_sf(
    coords = c("facility_longitude", "facility_latitude"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(2263)
cat("  hospitals_sf:", nrow(hospitals_sf), "hospitals\n")

# Clean up
rm(nypd_precinct_locations, hospitals)

#==============================================================================
# SECTION 7: SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("DATA LOADING COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("SPATIAL INFRASTRUCTURE:\n")
cat("  physical_blocks        :", format(nrow(physical_blocks), big.mark = ","), "blocks\n")
cat("  intersection_nodes     :", format(nrow(intersection_nodes), big.mark = ","), "nodes\n")
cat("  intersection_to_blocks :", format(nrow(intersection_to_blocks), big.mark = ","), "mappings\n")
cat("  nypp                   :", nrow(nypp), "precincts\n")
cat("  nynta                  :", nrow(nynta), "NTAs\n")
cat("  nycha (>3 bldgs)       :", nrow(nycha), "developments\n")

cat("\nCRIME DATA (sf objects, baseline period):\n")
cat("  shootings_sf           :", format(nrow(shootings_sf), big.mark = ","), "incidents\n")
cat("  shots_fired_sf         :", format(nrow(shots_fired_sf), big.mark = ","), "incidents\n")
cat("  complaints_sf          :", format(nrow(complaints_sf), big.mark = ","), "records\n")

cat("\nFACILITY DATA (sf objects):\n")
cat("  hospitals_sf           :", nrow(hospitals_sf), "hospitals\n")
cat("  nypd_precinct_locations_sf:", nrow(nypd_precinct_locations_sf), "precinct locations\n")

cat("\nPARAMETERS AVAILABLE:\n")
cat("  START_DATE, END_DATE   : Baseline period\n")
cat("  TARGET_NS              : Sample sizes (", paste(TARGET_NS, collapse = ", "), ")\n", sep = "")
cat("  CHI_WEIGHTS            : Crime Harm Index weights\n")
cat("  VIOLENT_KY             : KY codes for all violent crime\n")
cat("  FELONY_VIOLENT_KY      : KY codes for felony violent only\n")
cat("  INTERSECTION_THRESHOLD : ", INTERSECTION_THRESHOLD, " feet\n", sep = "")

cat("\nAll objects loaded. Ready for analysis.\n\n")
