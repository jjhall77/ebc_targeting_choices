# Every Block Counts (EBC) Targeting Analysis

**A systematic framework for comparing block targeting algorithms for a place-based violence intervention RCT in New York City.**

## Overview

This repository contains the analytical pipeline for selecting the targeting algorithm for the **Every Block Counts** project, a stepped-wedge cluster randomized controlled trial of non-police interventions at violent micro-places in NYC (planned 2026-2030).

The analysis compares **9 targeting models** across multiple criteria to inform the final selection of eligibility criteria.

## Quick Start

```r
# Run all scripts in sequence:
source("scripts/00_load_data.R")
source("scripts/01_build_block_matrix.R")
source("scripts/02_model_definitions.R")
source("scripts/03_exploratory_analysis.R")
source("scripts/04_model_comparison.R")
source("scripts/05_block_level_stats.R")
```

## Models Compared

| Model | Description | Ranking Column |
|-------|-------------|----------------|
| Gun_Violence | Shootings + shots fired only | `gun_violence` |
| Violent_Crime | All violent (murder, robbery, felony assault, misd assault) | `violent_crime` |
| Violent_Crime_Outdoor | Outdoor violent crime only | `violent_crime_outdoor` |
| Felony_Violent | Felony violent (no misd assault) | `felony_violent` |
| Felony_Violent_Outdoor | Outdoor felony violent only | `felony_violent_outdoor` |
| CHI_Full | Crime Harm Index (all crimes) | `chi_full` |
| CHI_Outdoor | CHI for outdoor crimes | `chi_outdoor` |
| CHI_Felony | CHI without misd assault | `chi_felony` |
| CHI_Felony_Outdoor | CHI felony outdoor only | `chi_felony_outdoor` |

## Crime Harm Index (CHI) Weights

| Crime Type | CHI Weight (days) |
|------------|-------------------|
| Murder | 5,483 |
| Robbery | 3,144 |
| Felony Assault | 1,991 |
| Misd Assault | 178 |
| Shooting | 5,475 |
| Shots Fired | 3,380 |

## Block Exclusion Criteria

Blocks are excluded from the eligible pool if they:

1. **Contain a precinct station house** (N ≈ 77)
2. **Contain a hospital** (N ≈ 68)
3. **Are adjacent to NYCHA developments** with >3 buildings (N varies)

## Key Outputs

### 1. Capture Rates
For each model at N = 200, 300, 400:
- % of citywide gun violence captured
- % of citywide violent crime captured
- % of citywide felony violent captured
- % of citywide outdoor violent crime captured
- % of citywide outdoor felony violent captured

### 2. Top Gun Violence Block Coverage
- Number of top 20 gun violence blocks captured
- Number of top 50 gun violence blocks captured

### 3. Block-Level Statistics
For each incident type (shootings, gun violence, felony violent, all violent, outdoor variants):
- Mean incidents per block per year
- Min/max incidents per block per year
- Outdoor percentages

### 4. Pairwise Overlap
How many blocks appear in both models' top N selections.

## Repository Structure

```
ebc-targeting/
├── README.md
├── scripts/
│   ├── 00_load_data.R           # Load all data sources
│   ├── 01_build_block_matrix.R  # Crime allocation, exclusions, matrix
│   ├── 02_model_definitions.R   # Define 9 models and ranking functions
│   ├── 03_exploratory_analysis.R # EDA, distributions, plots
│   ├── 04_model_comparison.R    # Capture rates, overlap, comparison
│   └── 05_block_level_stats.R   # Per-block min/max/mean statistics
├── data/
│   ├── physical_blocks.gpkg
│   ├── intersection_nodes.gpkg
│   ├── intersection_to_blocks.rds
│   ├── nypp_25d/
│   ├── nynta2020_25d/
│   ├── NYCHA_developments_public/
│   ├── NYPD_Complaint_Data_*.csv
│   ├── NYPD_Shooting_Incident_Data_*.csv
│   ├── sf_since_2017.csv
│   ├── shots_fired_new.csv
│   ├── nypd_precinct_locations.csv
│   └── Health_Facility_General_Information_*.csv
└── output/
    ├── *.csv                    # Analysis tables
    └── *.png                    # Publication-quality plots
```

## Data Sources

| Dataset | Source | Update Frequency |
|---------|--------|------------------|
| NYPD Complaint Data | NYC Open Data | Quarterly |
| NYPD Shooting Incidents | NYC Open Data | Quarterly |
| Shots Fired | NYPD (via MOCJ) | Ad hoc |
| LION Street Network | NYC Open Data | Annual |
| NYCHA Developments | NYC Open Data | Annual |
| Health Facilities | NY Health Data | Annual |

## Baseline Period

- **Start:** October 1, 2020
- **End:** September 30, 2025
- **Duration:** 5 years

## Target Sample Sizes

Analysis is conducted for N = 200, 300, and 400 blocks (assuming 1:1 randomization to treatment/control).

## Key Parameters

```r
# Intersection proximity threshold
INTERSECTION_THRESHOLD <- 50  # feet

# Crime type definitions
VIOLENT_KY <- c(101, 105, 106, 344)  # Murder, Robbery, Fel Assault, Misd Assault
FELONY_VIOLENT_KY <- c(101, 105, 106)  # Excludes misd assault
```

## Methodology

### Crime-to-Block Allocation

Crimes are assigned to physical blocks using intersection-aware allocation:

1. **Intersection crimes**: If within 50 feet of an intersection node, split equally across all adjacent blocks
2. **Non-intersection crimes**: Assigned to nearest physical block

This handles the common geocoding pattern where crimes at intersections would otherwise be arbitrarily assigned.

### Outdoor Classification

Crimes are classified as "outdoor" based on `loc_of_occur_desc` or `prem_typ_desc` containing:
- FRONT OF, OPPOSITE OF, OUTSIDE, REAR OF
- STREET, IN STREET, SIDEWALK
- PARK, PUBLIC PLACE, HIGHWAY, BRIDGE
- VACANT LOT, PUBLIC HOUSING AREA

## Next Steps

After reviewing results:

1. **Identify candidate models** based on capture rates and coverage
2. **Propose 1-2 additional models** for hybrid approaches if needed
3. **Apply additional filters** (persistence, geographic spacing) if required
4. **Document decision rules** for pre-registration

## Contact

John [Surname]  
NYC Mayor's Office of Criminal Justice  
Cambridge University Institute of Criminology
