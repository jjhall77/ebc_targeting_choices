#==============================================================================
# 02_model_definitions.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Define targeting models and ranking functions
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")
#   source("scripts/01_build_block_matrix.R")
#   source("scripts/02_model_definitions.R")
#
# OUTPUTS:
#   - MODELS : List of model definitions with ranking specifications
#   - rank_blocks() : Function to rank blocks by any model
#   - get_top_n() : Function to get top N blocks for a model
#
# MODELS DEFINED (9 total):
#   1. Gun_Violence       : shootings + shots fired (tiebreaker: persistence)
#   2. Violent_Crime      : murder + robbery + felony assault + misd assault
#   3. Violent_Crime_Outdoor : outdoor violent crime only
#   4. Felony_Violent     : murder + robbery + felony assault (no misd)
#   5. Felony_Violent_Outdoor : outdoor felony violent only
#   6. CHI_Full           : Crime Harm Index (all crimes)
#   7. CHI_Outdoor        : CHI for outdoor crimes only
#   8. CHI_Felony         : CHI without misdemeanor assault
#   9. CHI_Felony_Outdoor : CHI felony outdoor only
#
#==============================================================================

library(tidyverse)
options(scipen = 999)
cat("\n")
cat(strrep("=", 70), "\n")
cat("DEFINING TARGETING MODELS\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

if (!exists("block_matrix")) {
  stop("block_matrix not found. Run scripts 00 and 01 first!")
}

cat("Block matrix found:", format(nrow(block_matrix), big.mark = ","), "blocks\n")
cat("Eligible blocks:", format(sum(!block_matrix$excluded), big.mark = ","), "\n\n")

#==============================================================================
# MODEL DEFINITIONS
#==============================================================================

# Each model specifies:
#   - name: Short identifier
#   - description: Human-readable description
#   - rank_col: Primary ranking column
#   - tiebreaker1: First tiebreaker column
#   - tiebreaker2: Second tiebreaker column
#   - category: Grouping for comparison

MODELS <- list(
  
  # 1. Gun Violence Only
  list(
    name = "Gun_Violence",
    description = "Gun violence only (shootings + shots fired)",
    rank_col = "gun_violence",
    tiebreaker1 = "shootings",
    tiebreaker2 = "felony_violent",
    category = "gun_violence"
  ),
  
  # 2. Violent Crime (all)
  list(
    name = "Violent_Crime",
    description = "All violent crime (murder, robbery, felony assault, misd assault)",
    rank_col = "violent_crime",
    tiebreaker1 = "felony_violent",
    tiebreaker2 = "gun_violence",
    category = "violent_crime"
  ),
  
  # 3. Violent Crime Outdoor
  list(
    name = "Violent_Crime_Outdoor",
    description = "Outdoor violent crime only",
    rank_col = "violent_crime_outdoor",
    tiebreaker1 = "felony_violent_outdoor",
    tiebreaker2 = "gun_violence",
    category = "violent_crime"
  ),
  
  # 4. Felony Violent Only
  list(
    name = "Felony_Violent",
    description = "Felony violent only (no misd assault)",
    rank_col = "felony_violent",
    tiebreaker1 = "murder",
    tiebreaker2 = "gun_violence",
    category = "violent_crime"
  ),
  
  # 5. Felony Violent Outdoor
  list(
    name = "Felony_Violent_Outdoor",
    description = "Outdoor felony violent only",
    rank_col = "felony_violent_outdoor",
    tiebreaker1 = "murder_outdoor",
    tiebreaker2 = "gun_violence",
    category = "violent_crime"
  ),
  
  # 6. CHI Full
  list(
    name = "CHI_Full",
    description = "Crime Harm Index (all crimes incl. misd assault)",
    rank_col = "chi_full",
    tiebreaker1 = "shootings",
    tiebreaker2 = "gun_violence",
    category = "chi"
  ),
  
  # 7. CHI Outdoor
  list(
    name = "CHI_Outdoor",
    description = "CHI for outdoor crimes only",
    rank_col = "chi_outdoor",
    tiebreaker1 = "shootings",
    tiebreaker2 = "gun_violence",
    category = "chi"
  ),
  
  # 8. CHI Felony Only
  list(
    name = "CHI_Felony",
    description = "CHI without misdemeanor assault",
    rank_col = "chi_felony",
    tiebreaker1 = "shootings",
    tiebreaker2 = "gun_violence",
    category = "chi"
  ),
  
  # 9. CHI Felony Outdoor
  list(
    name = "CHI_Felony_Outdoor",
    description = "CHI felony outdoor only",
    rank_col = "chi_felony_outdoor",
    tiebreaker1 = "shootings",
    tiebreaker2 = "gun_violence",
    category = "chi"
  )
)

# Create named list for easy access
names(MODELS) <- sapply(MODELS, function(m) m$name)

# Model names vector
MODEL_NAMES <- names(MODELS)

cat("MODELS DEFINED:\n")
cat(strrep("-", 50), "\n")
for (m in MODELS) {
  cat("  ", m$name, ": ", m$description, "\n", sep = "")
}
cat("\n")

#==============================================================================
# RANKING FUNCTIONS
#==============================================================================

rank_blocks <- function(data, model, exclude_excluded = TRUE) {
  #' Rank blocks according to a model specification
  #'
  #' @param data block_matrix or similar tibble
  #' @param model list with rank_col, tiebreaker1, tiebreaker2 OR model name string
  #' @param exclude_excluded if TRUE, filter out excluded blocks first
  #' @return tibble with rank column added
  
  # If model is a string, look it up
  if (is.character(model)) {
    if (!model %in% names(MODELS)) {
      stop("Unknown model: ", model)
    }
    model <- MODELS[[model]]
  }
  
  # Filter if requested
  if (exclude_excluded) {
    data <- data %>% filter(!excluded)
  }
  
  # Rank
  data %>%
    arrange(
      desc(!!sym(model$rank_col)),
      desc(!!sym(model$tiebreaker1)),
      desc(!!sym(model$tiebreaker2))
    ) %>%
    mutate(rank = row_number())
}

get_top_n <- function(data, model, n, exclude_excluded = TRUE) {
  #' Get top N blocks for a given model
  #'
  #' @param data block_matrix or similar tibble
  #' @param model list with rank_col, tiebreaker1, tiebreaker2 OR model name string
  #' @param n number of top blocks to return
  #' @param exclude_excluded if TRUE, filter out excluded blocks first
  #' @return tibble with top N blocks, ranked
  
  rank_blocks(data, model, exclude_excluded) %>%
    filter(rank <= n)
}

get_top_n_ids <- function(data, model, n, exclude_excluded = TRUE) {
  #' Get block IDs of top N blocks for a given model
  #'
  #' @return vector of block_ids
  
  get_top_n(data, model, n, exclude_excluded) %>%
    pull(block_id)
}

cat("RANKING FUNCTIONS DEFINED:\n")
cat("  - rank_blocks(data, model)     : Rank all blocks by model\n")
cat("  - get_top_n(data, model, n)    : Get top N blocks\n")
cat("  - get_top_n_ids(data, model, n): Get top N block IDs\n")
cat("\n")

#==============================================================================
# CREATE MODEL SUMMARY TABLE
#==============================================================================

cat("Creating model summary table...\n")

# Verify TARGET_NS exists
if (!exists("TARGET_NS")) {
  TARGET_NS <- c(200, 300, 400)
  cat("  TARGET_NS not found, using default:", paste(TARGET_NS, collapse = ", "), "\n")
}

eligible <- block_matrix %>% filter(!excluded)

model_summary <- map_dfr(MODEL_NAMES, function(model_name) {
  m <- MODELS[[model_name]]
  ranked <- rank_blocks(block_matrix, m)
  
  # Compute metrics for each N
  map_dfr(TARGET_NS, function(n) {
    top_n <- ranked %>% filter(rank <= n)
    
    tibble(
      model = m$name,
      category = m$category,
      N = n,
      # Totals in top N
      sum_rank_col = sum(top_n[[m$rank_col]]),
      # Min/max of ranking column
      min_rank_col = min(top_n[[m$rank_col]]),
      max_rank_col = max(top_n[[m$rank_col]]),
      median_rank_col = median(top_n[[m$rank_col]])
    )
  })
})

cat("\nMODEL SUMMARY (ranking column statistics):\n")

cat("\n--- N = 200 ---\n")
print(as.data.frame(model_summary %>% filter(N == 200) %>% select(-category)), row.names = FALSE)

cat("\n--- N = 300 ---\n")
print(as.data.frame(model_summary %>% filter(N == 300) %>% select(-category)), row.names = FALSE)

cat("\n--- N = 400 ---\n")
print(as.data.frame(model_summary %>% filter(N == 400) %>% select(-category)), row.names = FALSE)

#==============================================================================
# VERIFY ALL REQUIRED COLUMNS EXIST
#==============================================================================

cat("\nVerifying all model columns exist in block_matrix...\n")

required_cols <- unique(c(
  sapply(MODELS, function(m) m$rank_col),
  sapply(MODELS, function(m) m$tiebreaker1),
  sapply(MODELS, function(m) m$tiebreaker2)
))

missing_cols <- setdiff(required_cols, names(block_matrix))

if (length(missing_cols) > 0) {
  warning("Missing columns: ", paste(missing_cols, collapse = ", "))
} else {
  cat("  All required columns present.\n")
}

#==============================================================================
# SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("MODEL DEFINITIONS COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("OBJECTS CREATED:\n")
cat("  - MODELS       : List of ", length(MODELS), " model definitions\n", sep = "")
cat("  - MODEL_NAMES  : Vector of model names\n")
cat("  - model_summary: Summary statistics for each model\n")
cat("\n")

cat("FUNCTIONS AVAILABLE:\n")
cat("  - rank_blocks(data, model)\n")
cat("  - get_top_n(data, model, n)\n")
cat("  - get_top_n_ids(data, model, n)\n")
cat("\n")

cat("USAGE EXAMPLES:\n")
cat("  ranked <- rank_blocks(block_matrix, 'Gun_Violence')\n")
cat("  top_300 <- get_top_n(block_matrix, 'CHI_Full', 300)\n")
cat("  ids <- get_top_n_ids(block_matrix, 'Felony_Violent', 200)\n")
cat("\n")
