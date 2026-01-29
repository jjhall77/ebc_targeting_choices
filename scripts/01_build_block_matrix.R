#==============================================================================
# 01_build_block_matrix.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Allocate crimes to blocks, identify exclusions, build analysis matrix
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")  # First
#   source("scripts/01_build_block_matrix.R")
#
# OUTPUTS:
#   - block_matrix : Tibble with all block-level crime counts and scores
#   - exclusion_summary : Summary of excluded blocks by reason
#
# EXCLUSION CRITERIA:
#   1. Blocks with NYPD precinct station houses
#   2. Blocks with hospitals
#   3. Blocks adjacent to NYCHA developments (>3 buildings)
#
#==============================================================================

library(tidyverse)
library(sf)

cat("\n")
cat(strrep("=", 70), "\n")
cat("BUILDING BLOCK CRIME MATRIX\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c(

"physical_blocks", "intersection_nodes", "intersection_to_blocks",
  "nypp", "nycha", "shootings_sf", "shots_fired_sf", "complaints_sf",
  "hospitals_sf", "nypd_precinct_locations_sf",
  "CHI_WEIGHTS", "VIOLENT_KY", "FELONY_VIOLENT_KY",
  "OUTSIDE_LOC_PATTERN", "OUTSIDE_PREM_PATTERN"
)

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun source('scripts/00_load_data.R') first!")
}
cat("All required objects present.\n\n")

#==============================================================================
# SECTION 1: CRIME-TO-BLOCK ALLOCATION FUNCTION
#==============================================================================

cat("SECTION 1: Setting up crime allocation function...\n")
cat(strrep("-", 50), "\n")

allocate_crimes_to_blocks <- function(crime_sf,
                                      physical_blocks,
                                      intersection_nodes,
                                      intersection_to_blocks,
                                      threshold = INTERSECTION_THRESHOLD,
                                      verbose = FALSE) {
  #' Allocate crimes to physical blocks using intersection-aware method
  #'
  #' Crimes within threshold distance of an intersection are split equally

  #' across all adjacent blocks. Other crimes assigned to nearest block.
  #'
  #' @param crime_sf sf object with crime point locations
  #' @param physical_blocks sf object with block geometries
  #' @param intersection_nodes sf object with intersection points
  #' @param intersection_to_blocks tibble with node_id and adjacent_blocks list column
  #' @param threshold distance in feet to consider "at intersection"
  #' @param verbose print progress messages
  #' @return tibble with block_id and crime_count columns
  
  n_crimes <- nrow(crime_sf)
  if (n_crimes == 0) {
    return(tibble(block_id = integer(), crime_count = numeric()))
  }
  
  if (verbose) cat("    Allocating", format(n_crimes, big.mark = ","), "crimes...\n")
  
  # Find nearest intersection for each crime
  nearest_node_idx <- st_nearest_feature(crime_sf, intersection_nodes)
  nearest_node_id <- intersection_nodes$nodeid[nearest_node_idx]
  
  # Distance to nearest intersection
  dist_to_intersection <- as.numeric(
    st_distance(crime_sf, intersection_nodes[nearest_node_idx, ], by_element = TRUE)
  )
  
  # Find nearest block (fallback for non-intersection crimes)
  nearest_block_idx <- st_nearest_feature(crime_sf, physical_blocks)
  nearest_block_id <- physical_blocks$physical_id[nearest_block_idx]
  
  # Build allocation table
  crime_allocation <- tibble(
    crime_idx = 1:n_crimes,
    nearest_node_id = nearest_node_id,
    dist_to_intersection = dist_to_intersection,
    nearest_block_id = nearest_block_id,
    is_at_intersection = dist_to_intersection <= threshold
  )
  
  # Process intersection crimes (split across adjacent blocks)
  intersection_crimes <- crime_allocation %>% filter(is_at_intersection)
  
  if (nrow(intersection_crimes) > 0) {
    intersection_split <- intersection_crimes %>%
      left_join(
        intersection_to_blocks %>% select(node_id, adjacent_blocks),
        by = c("nearest_node_id" = "node_id")
      ) %>%
      unnest(adjacent_blocks) %>%
      rename(block_id = adjacent_blocks) %>%
      group_by(crime_idx) %>%
      mutate(weight = 1 / n()) %>%
      ungroup() %>%
      group_by(block_id) %>%
      summarise(crime_count = sum(weight), .groups = "drop")
  } else {
    intersection_split <- tibble(block_id = integer(), crime_count = numeric())
  }
  
  # Process non-intersection crimes
  non_intersection_crimes <- crime_allocation %>%
    filter(!is_at_intersection) %>%
    count(nearest_block_id, name = "crime_count") %>%
    rename(block_id = nearest_block_id)
  
  # Combine
  result <- bind_rows(intersection_split, non_intersection_crimes) %>%
    group_by(block_id) %>%
    summarise(crime_count = sum(crime_count), .groups = "drop")
  
  if (verbose) {
    cat("      At intersection:", nrow(intersection_crimes), 
        "| Direct:", nrow(non_intersection_crimes), "\n")
  }
  
  result
}

cat("  Allocation function defined.\n\n")

#==============================================================================
# SECTION 2: IDENTIFY EXCLUSION BLOCKS
#==============================================================================

cat("SECTION 2: Identifying blocks to exclude...\n")
cat(strrep("-", 50), "\n")

# 2a. Blocks with precinct station houses
precinct_block_idx <- st_nearest_feature(nypd_precinct_locations_sf, physical_blocks)
precinct_block_ids <- physical_blocks$physical_id[precinct_block_idx]
cat("  Blocks with precincts:", length(unique(precinct_block_ids)), "\n")

# 2b. Blocks with hospitals
hospital_block_idx <- st_nearest_feature(hospitals_sf, physical_blocks)
hospital_block_ids <- physical_blocks$physical_id[hospital_block_idx]
cat("  Blocks with hospitals:", length(unique(hospital_block_ids)), "\n")

# 2c. Blocks adjacent to NYCHA developments (>3 buildings)
# Buffer NYCHA developments slightly and find intersecting blocks
nycha_buffer <- st_buffer(nycha, dist = 10)  # 10 foot buffer to catch adjacency
nycha_adjacent_blocks <- physical_blocks %>%
  st_filter(nycha_buffer, .predicate = st_intersects) %>%
  pull(physical_id)
cat("  Blocks adjacent to NYCHA:", length(unique(nycha_adjacent_blocks)), "\n")

# Combine all exclusions
exclude_block_ids <- unique(c(
  precinct_block_ids,
  hospital_block_ids,
  nycha_adjacent_blocks
))

# Create exclusion summary
exclusion_summary <- tibble(
  reason = c("Precinct station house", "Hospital", "NYCHA adjacent", "Total unique"),
  n_blocks = c(
    length(unique(precinct_block_ids)),
    length(unique(hospital_block_ids)),
    length(unique(nycha_adjacent_blocks)),
    length(exclude_block_ids)
  )
)

cat("\nEXCLUSION SUMMARY:\n")
print(as.data.frame(exclusion_summary), row.names = FALSE)

#==============================================================================
# SECTION 3: EXTRACT CRIME SUBSETS FROM COMPLAINTS
#==============================================================================

cat("\nSECTION 3: Creating crime type subsets...\n")
cat(strrep("-", 50), "\n")

# Murder
murder_sf <- complaints_sf %>% filter(ky_cd == 101)
murder_outdoor_sf <- murder_sf %>% filter(is_outdoor)

# Robbery
robbery_sf <- complaints_sf %>% filter(ky_cd == 105)
robbery_outdoor_sf <- robbery_sf %>% filter(is_outdoor)

# Felony Assault
felony_assault_sf <- complaints_sf %>% filter(ky_cd == 106)
felony_assault_outdoor_sf <- felony_assault_sf %>% filter(is_outdoor)

# Misdemeanor Assault
misd_assault_sf <- complaints_sf %>% filter(ky_cd == 344)
misd_assault_outdoor_sf <- misd_assault_sf %>% filter(is_outdoor)

# Print summary
crime_type_summary <- tibble(
  crime_type = c("Murder", "Robbery", "Felony Assault", "Misd Assault", 
                 "Shootings", "Shots Fired"),
  total_5yr = c(nrow(murder_sf), nrow(robbery_sf), nrow(felony_assault_sf),
                nrow(misd_assault_sf), nrow(shootings_sf), nrow(shots_fired_sf)),
  outdoor_5yr = c(nrow(murder_outdoor_sf), nrow(robbery_outdoor_sf),
                  nrow(felony_assault_outdoor_sf), nrow(misd_assault_outdoor_sf),
                  NA, NA),
  pct_outdoor = round(outdoor_5yr / total_5yr * 100, 1)
)

cat("\nCRIME TYPE SUMMARY (5-year baseline):\n")
print(as.data.frame(crime_type_summary), row.names = FALSE)

#==============================================================================
# SECTION 4: ALLOCATE ALL CRIME TYPES TO BLOCKS
#==============================================================================

cat("\nSECTION 4: Allocating crimes to blocks...\n")
cat(strrep("-", 50), "\n")

# Shootings
cat("  Processing shootings...\n")
shooting_counts <- allocate_crimes_to_blocks(
  shootings_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(shootings = crime_count)

# Shots fired
cat("  Processing shots fired...\n")
shots_fired_counts <- allocate_crimes_to_blocks(
  shots_fired_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(shots_fired = crime_count)

# Murder (total and outdoor)
cat("  Processing murder...\n")
murder_counts <- allocate_crimes_to_blocks(
  murder_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(murder = crime_count)

murder_outdoor_counts <- allocate_crimes_to_blocks(
  murder_outdoor_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(murder_outdoor = crime_count)

# Robbery (total and outdoor)
cat("  Processing robbery...\n")
robbery_counts <- allocate_crimes_to_blocks(
  robbery_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(robbery = crime_count)

robbery_outdoor_counts <- allocate_crimes_to_blocks(
  robbery_outdoor_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(robbery_outdoor = crime_count)

# Felony Assault (total and outdoor)
cat("  Processing felony assault...\n")
felony_assault_counts <- allocate_crimes_to_blocks(
  felony_assault_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(felony_assault = crime_count)

felony_assault_outdoor_counts <- allocate_crimes_to_blocks(
  felony_assault_outdoor_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(felony_assault_outdoor = crime_count)

# Misdemeanor Assault (total and outdoor)
cat("  Processing misdemeanor assault...\n")
misd_assault_counts <- allocate_crimes_to_blocks(
  misd_assault_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(misd_assault = crime_count)

misd_assault_outdoor_counts <- allocate_crimes_to_blocks(
  misd_assault_outdoor_sf, physical_blocks, intersection_nodes, intersection_to_blocks
) %>% rename(misd_assault_outdoor = crime_count)

cat("  Allocation complete.\n")

#==============================================================================
# SECTION 5: BUILD BLOCK MATRIX
#==============================================================================

cat("\nSECTION 5: Building block matrix...\n")
cat(strrep("-", 50), "\n")

# Start with physical blocks metadata
block_matrix <- physical_blocks %>%
  st_drop_geometry() %>%
  select(physical_id, total_length_ft, streets, boro) %>%
  rename(block_id = physical_id)

# Add precinct assignment
block_centroids <- physical_blocks %>%
  st_centroid() %>%
  st_transform(st_crs(nypp))

precinct_idx <- st_nearest_feature(block_centroids, nypp)
block_matrix$precinct <- nypp$precinct[precinct_idx]

# Add borough name
block_matrix <- block_matrix %>%
  mutate(
    borough = case_when(
      boro == "1" ~ "Manhattan",
      boro == "2" ~ "Bronx",
      boro == "3" ~ "Brooklyn",
      boro == "4" ~ "Queens",
      boro == "5" ~ "Staten Island",
      TRUE ~ NA_character_
    )
  )

# Add exclusion flag
block_matrix <- block_matrix %>%
  mutate(excluded = block_id %in% exclude_block_ids)

# Join all crime counts
block_matrix <- block_matrix %>%
  left_join(shooting_counts, by = "block_id") %>%
  left_join(shots_fired_counts, by = "block_id") %>%
  left_join(murder_counts, by = "block_id") %>%
  left_join(murder_outdoor_counts, by = "block_id") %>%
  left_join(robbery_counts, by = "block_id") %>%
  left_join(robbery_outdoor_counts, by = "block_id") %>%
  left_join(felony_assault_counts, by = "block_id") %>%
  left_join(felony_assault_outdoor_counts, by = "block_id") %>%
  left_join(misd_assault_counts, by = "block_id") %>%
  left_join(misd_assault_outdoor_counts, by = "block_id")

# Replace NAs with 0
block_matrix <- block_matrix %>%
  mutate(across(
    c(shootings, shots_fired, murder, murder_outdoor, robbery, robbery_outdoor,
      felony_assault, felony_assault_outdoor, misd_assault, misd_assault_outdoor),
    ~replace_na(., 0)
  ))

#==============================================================================
# SECTION 6: COMPUTE DERIVED METRICS
#==============================================================================

cat("SECTION 6: Computing derived metrics...\n")
cat(strrep("-", 50), "\n")

block_matrix <- block_matrix %>%
  mutate(
    # Gun violence (shootings + shots fired)
    gun_violence = shootings + shots_fired,
    
    # Violent crime totals
    violent_crime = murder + robbery + felony_assault + misd_assault,
    violent_crime_outdoor = murder_outdoor + robbery_outdoor + 
                            felony_assault_outdoor + misd_assault_outdoor,
    
    # Felony violent only (no misd assault)
    felony_violent = murder + robbery + felony_assault,
    felony_violent_outdoor = murder_outdoor + robbery_outdoor + felony_assault_outdoor,
    
    # CHI scores (Crime Harm Index)
    chi_full = (murder * CHI_WEIGHTS$murder) +
               (robbery * CHI_WEIGHTS$robbery) +
               (felony_assault * CHI_WEIGHTS$felony_assault) +
               (misd_assault * CHI_WEIGHTS$misd_assault) +
               (shootings * CHI_WEIGHTS$shooting) +
               (shots_fired * CHI_WEIGHTS$shots_fired),
    
    chi_outdoor = (murder_outdoor * CHI_WEIGHTS$murder) +
                  (robbery_outdoor * CHI_WEIGHTS$robbery) +
                  (felony_assault_outdoor * CHI_WEIGHTS$felony_assault) +
                  (misd_assault_outdoor * CHI_WEIGHTS$misd_assault) +
                  (shootings * CHI_WEIGHTS$shooting) +
                  (shots_fired * CHI_WEIGHTS$shots_fired),
    
    chi_felony = (murder * CHI_WEIGHTS$murder) +
                 (robbery * CHI_WEIGHTS$robbery) +
                 (felony_assault * CHI_WEIGHTS$felony_assault) +
                 (shootings * CHI_WEIGHTS$shooting) +
                 (shots_fired * CHI_WEIGHTS$shots_fired),
    
    chi_felony_outdoor = (murder_outdoor * CHI_WEIGHTS$murder) +
                         (robbery_outdoor * CHI_WEIGHTS$robbery) +
                         (felony_assault_outdoor * CHI_WEIGHTS$felony_assault) +
                         (shootings * CHI_WEIGHTS$shooting) +
                         (shots_fired * CHI_WEIGHTS$shots_fired)
  )

cat("  Derived metrics computed:\n")
cat("    - gun_violence, violent_crime, violent_crime_outdoor\n")
cat("    - felony_violent, felony_violent_outdoor\n")
cat("    - chi_full, chi_outdoor, chi_felony, chi_felony_outdoor\n")

#==============================================================================
# SECTION 7: SUMMARY STATISTICS
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("BLOCK MATRIX SUMMARY\n")
cat(strrep("=", 70), "\n\n")

# Block counts
n_total <- nrow(block_matrix)
n_excluded <- sum(block_matrix$excluded)
n_eligible <- n_total - n_excluded

cat("BLOCK COUNTS:\n")
cat("  Total physical blocks: ", format(n_total, big.mark = ","), "\n", sep = "")
cat("  Excluded blocks:       ", format(n_excluded, big.mark = ","), "\n", sep = "")
cat("  Eligible blocks:       ", format(n_eligible, big.mark = ","), "\n", sep = "")

# Eligible blocks only for crime stats
eligible <- block_matrix %>% filter(!excluded)

# Crime totals on eligible blocks
crime_totals <- tibble(
  metric = c("Shootings", "Shots Fired", "Gun Violence",
             "Murder", "Robbery", "Felony Assault", "Misd Assault",
             "Felony Violent", "All Violent Crime",
             "Felony Violent (outdoor)", "All Violent (outdoor)"),
  total_5yr = c(
    sum(eligible$shootings),
    sum(eligible$shots_fired),
    sum(eligible$gun_violence),
    sum(eligible$murder),
    sum(eligible$robbery),
    sum(eligible$felony_assault),
    sum(eligible$misd_assault),
    sum(eligible$felony_violent),
    sum(eligible$violent_crime),
    sum(eligible$felony_violent_outdoor),
    sum(eligible$violent_crime_outdoor)
  )
)

cat("\nCRIME TOTALS ON ELIGIBLE BLOCKS (5-year baseline):\n")
print(as.data.frame(crime_totals), row.names = FALSE)

# Distribution of crimes across blocks
distribution_summary <- tibble(
  metric = c("Blocks with ≥1 shooting", "Blocks with ≥1 gun violence event",
             "Blocks with ≥1 felony violent", "Blocks with ≥1 violent crime"),
  n_blocks = c(
    sum(eligible$shootings >= 1),
    sum(eligible$gun_violence >= 1),
    sum(eligible$felony_violent >= 1),
    sum(eligible$violent_crime >= 1)
  ),
  pct_of_eligible = round(n_blocks / n_eligible * 100, 2)
)

cat("\nCRIME DISTRIBUTION ACROSS ELIGIBLE BLOCKS:\n")
print(as.data.frame(distribution_summary), row.names = FALSE)

#==============================================================================
# SECTION 8: SAVE OUTPUTS
#==============================================================================

cat("\n")
cat(strrep("-", 50), "\n")
cat("OUTPUTS CREATED:\n")
cat("  - block_matrix        : ", format(nrow(block_matrix), big.mark = ","), 
    " blocks with all metrics\n", sep = "")
cat("  - exclusion_summary   : Summary of exclusion reasons\n")
cat("  - crime_type_summary  : Crime counts by type\n")
cat("  - crime_totals        : Total crimes on eligible blocks\n")
cat("  - distribution_summary: Crime distribution across blocks\n")

# Also create a trimmed eligible-only version
eligible_blocks <- block_matrix %>% filter(!excluded)
cat("  - eligible_blocks     : ", format(nrow(eligible_blocks), big.mark = ","),
    " eligible blocks only\n", sep = "")

cat("\n")
cat(strrep("=", 70), "\n")
cat("BLOCK MATRIX CONSTRUCTION COMPLETE\n")
cat(strrep("=", 70), "\n\n")
