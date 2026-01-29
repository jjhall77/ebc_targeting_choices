#==============================================================================
# 04_model_comparison.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Compare targeting models on capture rates, overlap, and key metrics
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")
#   source("scripts/01_build_block_matrix.R")
#   source("scripts/02_model_definitions.R")
#   source("scripts/04_model_comparison.R")
#
# KEY OUTPUTS:
#   - capture_rates         : % of citywide crime captured by each model
#   - pairwise_overlap      : Overlap between all model pairs
#   - top_gv_coverage       : Coverage of top 20/50 gun violence blocks
#   - model_comparison_full : Comprehensive comparison table
#
#==============================================================================

library(tidyverse)
library(ggplot2)
library(scales)
library(patchwork)

# Set theme
theme_set(theme_minimal(base_size = 12) +
            theme(
              plot.title = element_text(face = "bold", size = 14),
              plot.subtitle = element_text(color = "gray40"),
              axis.title = element_text(face = "bold"),
              legend.position = "bottom",
              panel.grid.minor = element_blank()
            ))

cat("\n")
cat(strrep("=", 70), "\n")
cat("MODEL COMPARISON ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c("block_matrix", "MODELS", "MODEL_NAMES", "rank_blocks", 
                      "get_top_n_ids", "TARGET_NS")

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun scripts 00, 01, and 02 first!")
}

# Create output directory
if (!dir.exists("output")) dir.create("output", recursive = TRUE)

# Work with eligible blocks
eligible <- block_matrix %>% filter(!excluded)
n_eligible <- nrow(eligible)

cat("Comparing", length(MODELS), "models across N =", paste(TARGET_NS, collapse = ", "), "\n\n")

#==============================================================================
# SECTION 1: COMPUTE CITYWIDE TOTALS
#==============================================================================

cat("SECTION 1: Computing citywide totals\n")
cat(strrep("-", 50), "\n")

citywide_totals <- tibble(
  metric = c("gun_violence", "shootings", "shots_fired",
             "violent_crime", "violent_crime_outdoor",
             "felony_violent", "felony_violent_outdoor"),
  citywide_total = c(
    sum(eligible$gun_violence),
    sum(eligible$shootings),
    sum(eligible$shots_fired),
    sum(eligible$violent_crime),
    sum(eligible$violent_crime_outdoor),
    sum(eligible$felony_violent),
    sum(eligible$felony_violent_outdoor)
  )
)

cat("\nCITYWIDE TOTALS (eligible blocks, 5-year baseline):\n\n")
print(as.data.frame(citywide_totals), row.names = FALSE)

#==============================================================================
# SECTION 2: CAPTURE RATES
#==============================================================================

cat("\n\nSECTION 2: Capture rates by model and N\n")
cat(strrep("-", 50), "\n")

# For each model and N, compute % of citywide crime captured
capture_rates <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(TARGET_NS, function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    tibble(
      model = model_name,
      N = n,
      # Capture rates (%)
      pct_gun_violence = round(sum(top_n$gun_violence) / citywide_totals$citywide_total[1] * 100, 2),
      pct_shootings = round(sum(top_n$shootings) / citywide_totals$citywide_total[2] * 100, 2),
      pct_violent_crime = round(sum(top_n$violent_crime) / citywide_totals$citywide_total[4] * 100, 2),
      pct_violent_outdoor = round(sum(top_n$violent_crime_outdoor) / citywide_totals$citywide_total[5] * 100, 2),
      pct_felony_violent = round(sum(top_n$felony_violent) / citywide_totals$citywide_total[6] * 100, 2),
      pct_felony_outdoor = round(sum(top_n$felony_violent_outdoor) / citywide_totals$citywide_total[7] * 100, 2)
    )
  })
})

cat("\nCAPTURE RATES (% of citywide crime captured):\n\n")

# Create separate dataframes for each N
capture_rates_200 <- capture_rates %>% filter(N == 200) %>% select(-N)
capture_rates_300 <- capture_rates %>% filter(N == 300) %>% select(-N)
capture_rates_400 <- capture_rates %>% filter(N == 400) %>% select(-N)

# Print by N - prioritize 200 and 400
for (n in c(200, 400, 300)) {
  cat("=== N =", n, if(n != 300) "(PRIMARY)" else "(reference)", "===\n\n")
  print(as.data.frame(capture_rates %>% filter(N == n) %>% select(-N)), row.names = FALSE)
  cat("\n")
}

#==============================================================================
# SECTION 3: TOP GUN VIOLENCE BLOCK COVERAGE
#==============================================================================

cat("\nSECTION 3: Coverage of top gun violence blocks\n")
cat(strrep("-", 50), "\n")

# Get top 20 and top 50 blocks by pure gun violence
top_20_gv_ids <- eligible %>%
  arrange(desc(gun_violence), desc(shootings)) %>%
  head(20) %>%
  pull(block_id)

top_50_gv_ids <- eligible %>%
  arrange(desc(gun_violence), desc(shootings)) %>%
  head(50) %>%
  pull(block_id)

# For each model and N, count how many of these are captured
top_gv_coverage <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(TARGET_NS, function(n) {
    top_n_ids <- get_top_n_ids(block_matrix, model_name, n)
    
    tibble(
      model = model_name,
      N = n,
      top_20_gv_captured = sum(top_20_gv_ids %in% top_n_ids),
      top_20_gv_pct = round(sum(top_20_gv_ids %in% top_n_ids) / 20 * 100, 1),
      top_50_gv_captured = sum(top_50_gv_ids %in% top_n_ids),
      top_50_gv_pct = round(sum(top_50_gv_ids %in% top_n_ids) / 50 * 100, 1)
    )
  })
})

cat("\nTOP GUN VIOLENCE BLOCK COVERAGE:\n\n")

# Create separate dataframes for each N
top_gv_coverage_200 <- top_gv_coverage %>% filter(N == 200) %>% select(-N)
top_gv_coverage_300 <- top_gv_coverage %>% filter(N == 300) %>% select(-N)
top_gv_coverage_400 <- top_gv_coverage %>% filter(N == 400) %>% select(-N)

for (n in c(200, 400, 300)) {
  cat("=== N =", n, if(n != 300) "(PRIMARY)" else "(reference)", "===\n\n")
  print(as.data.frame(top_gv_coverage %>% filter(N == n) %>% select(-N)), row.names = FALSE)
  cat("\n")
}

# Detail: Which top 20 GV blocks are captured by which models?
top_20_gv_detail <- eligible %>%
  filter(block_id %in% top_20_gv_ids) %>%
  arrange(desc(gun_violence)) %>%
  select(block_id, borough, precinct, gun_violence, shootings, 
         felony_violent, violent_crime, chi_full)

# Add rank in each model
for (model_name in MODEL_NAMES) {
  ranked <- rank_blocks(block_matrix, model_name)
  col_name <- paste0("rank_", model_name)
  top_20_gv_detail <- top_20_gv_detail %>%
    left_join(ranked %>% select(block_id, rank) %>% rename(!!col_name := rank),
              by = "block_id")
}

cat("\nTOP 20 GUN VIOLENCE BLOCKS - RANKS IN EACH MODEL:\n\n")
print(as.data.frame(top_20_gv_detail %>% select(block_id, gun_violence, starts_with("rank_"))), 
      row.names = FALSE)

#==============================================================================
# SECTION 4: PAIRWISE OVERLAP ANALYSIS
#==============================================================================

cat("\n\nSECTION 4: Pairwise overlap analysis\n")
cat(strrep("-", 50), "\n")

# Compute overlap between all model pairs
compute_overlap <- function(n) {
  # Get top N block IDs for each model
  model_ids <- map(MODEL_NAMES, ~get_top_n_ids(block_matrix, .x, n))
  names(model_ids) <- MODEL_NAMES
  
  # Pairwise overlap matrix
  overlap_matrix <- matrix(NA, nrow = length(MODEL_NAMES), ncol = length(MODEL_NAMES))
  rownames(overlap_matrix) <- MODEL_NAMES
  colnames(overlap_matrix) <- MODEL_NAMES
  
  for (i in seq_along(MODEL_NAMES)) {
    for (j in seq_along(MODEL_NAMES)) {
      overlap_matrix[i, j] <- length(intersect(model_ids[[i]], model_ids[[j]]))
    }
  }
  
  overlap_matrix
}

# Compute for each N
overlap_matrices <- map(TARGET_NS, compute_overlap)
names(overlap_matrices) <- paste0("N_", TARGET_NS)

# Convert to tidy format for analysis
pairwise_overlap <- map_dfr(TARGET_NS, function(n) {
  mat <- compute_overlap(n)
  
  # Get upper triangle pairs
  pairs <- expand_grid(model1 = MODEL_NAMES, model2 = MODEL_NAMES) %>%
    filter(model1 < model2) %>%
    rowwise() %>%
    mutate(
      N = n,
      overlap = mat[model1, model2],
      overlap_pct = round(overlap / n * 100, 1)
    ) %>%
    ungroup()
  
  pairs
})

cat("\nPAIRWISE OVERLAP:\n\n")

# Create separate dataframes for each N
pairwise_overlap_200 <- pairwise_overlap %>% filter(N == 200) %>% select(-N) %>% arrange(desc(overlap))
pairwise_overlap_300 <- pairwise_overlap %>% filter(N == 300) %>% select(-N) %>% arrange(desc(overlap))
pairwise_overlap_400 <- pairwise_overlap %>% filter(N == 400) %>% select(-N) %>% arrange(desc(overlap))

for (n in c(200, 400, 300)) {
  cat("=== N =", n, if(n != 300) "(PRIMARY)" else "(reference)", "===\n\n")
  print(as.data.frame(pairwise_overlap %>% filter(N == n) %>% select(-N) %>% arrange(desc(overlap))), 
        row.names = FALSE)
  cat("\n")
}

# Summary: blocks appearing in multiple models
multimodel_overlap <- map_dfr(TARGET_NS, function(n) {
  # Get all model selections
  all_selections <- map(MODEL_NAMES, ~get_top_n_ids(block_matrix, .x, n))
  
  # Count how many models each block appears in
  all_ids <- unique(unlist(all_selections))
  block_counts <- map_int(all_ids, function(id) {
    sum(map_lgl(all_selections, ~id %in% .x))
  })
  
  tibble(
    N = n,
    in_all_models = sum(block_counts == length(MODEL_NAMES)),
    in_8_plus = sum(block_counts >= 8),
    in_7_plus = sum(block_counts >= 7),
    in_6_plus = sum(block_counts >= 6),
    in_5_plus = sum(block_counts >= 5),
    in_majority = sum(block_counts >= ceiling(length(MODEL_NAMES) / 2)),
    union_size = length(all_ids)
  )
})

cat("\nMULTI-MODEL OVERLAP SUMMARY:\n\n")
print(as.data.frame(multimodel_overlap), row.names = FALSE)

#==============================================================================
# SECTION 5: COMPREHENSIVE MODEL COMPARISON
#==============================================================================

cat("\n\nSECTION 5: Comprehensive model comparison\n")
cat(strrep("-", 50), "\n")

model_comparison_full <- map_dfr(MODEL_NAMES, function(model_name) {
  m <- MODELS[[model_name]]
  
  map_dfr(TARGET_NS, function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    tibble(
      model = model_name,
      category = m$category,
      N = n,
      
      # Capture rates
      pct_gun_violence = round(sum(top_n$gun_violence) / sum(eligible$gun_violence) * 100, 2),
      pct_shootings = round(sum(top_n$shootings) / sum(eligible$shootings) * 100, 2),
      pct_felony_violent = round(sum(top_n$felony_violent) / sum(eligible$felony_violent) * 100, 2),
      pct_violent_crime = round(sum(top_n$violent_crime) / sum(eligible$violent_crime) * 100, 2),
      pct_felony_outdoor = round(sum(top_n$felony_violent_outdoor) / sum(eligible$felony_violent_outdoor) * 100, 2),
      pct_violent_outdoor = round(sum(top_n$violent_crime_outdoor) / sum(eligible$violent_crime_outdoor) * 100, 2),
      
      # Top GV coverage
      top_20_gv = sum(top_20_gv_ids %in% top_n$block_id),
      top_50_gv = sum(top_50_gv_ids %in% top_n$block_id),
      
      # Totals
      total_gun_violence = round(sum(top_n$gun_violence), 1),
      total_shootings = round(sum(top_n$shootings), 1),
      total_felony_violent = round(sum(top_n$felony_violent), 1),
      total_violent_crime = round(sum(top_n$violent_crime), 1),
      
      # Geography
      n_precincts = n_distinct(top_n$precinct),
      n_boroughs = n_distinct(top_n$borough),
      max_per_precinct = max(table(top_n$precinct))
    )
  })
})

cat("\nCOMPREHENSIVE MODEL COMPARISON:\n\n")

# Create separate dataframes for each N
model_comparison_200 <- model_comparison_full %>% filter(N == 200) %>% select(-N)
model_comparison_300 <- model_comparison_full %>% filter(N == 300) %>% select(-N)
model_comparison_400 <- model_comparison_full %>% filter(N == 400) %>% select(-N)

for (n in c(200, 400)) {
  cat("=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(model_comparison_full %>% filter(N == n) %>% select(-N, -category)), row.names = FALSE)
  cat("\n")
}

#==============================================================================
# SECTION 6: PUBLICATION-QUALITY COMPARISON PLOTS
#==============================================================================

cat("\n\nSECTION 6: Creating comparison plots\n")
cat(strrep("-", 50), "\n")

# Color palette for models
model_colors <- c(
  "Gun_Violence" = "#E41A1C",
  "Violent_Crime" = "#377EB8",
  "Violent_Crime_Outdoor" = "#4DAF4A",
  "Felony_Violent" = "#984EA3",
  "Felony_Violent_Outdoor" = "#FF7F00",
  "CHI_Full" = "#A65628",
  "CHI_Outdoor" = "#F781BF",
  "CHI_Felony" = "#999999",
  "CHI_Felony_Outdoor" = "#66C2A5"
)

#------------------------------------------------------------------------------
# PLOT 1: Capture Rates Comparison
#------------------------------------------------------------------------------

cat("  Creating capture rates comparison plot...\n")

capture_plot_data <- capture_rates %>%
  filter(N == 300) %>%
  select(model, pct_gun_violence, pct_shootings, pct_felony_violent, 
         pct_violent_crime, pct_felony_outdoor, pct_violent_outdoor) %>%
  pivot_longer(-model, names_to = "metric", values_to = "pct") %>%
  mutate(
    metric_label = case_when(
      metric == "pct_gun_violence" ~ "Gun Violence",
      metric == "pct_shootings" ~ "Shootings",
      metric == "pct_felony_violent" ~ "Felony Violent",
      metric == "pct_violent_crime" ~ "All Violent",
      metric == "pct_felony_outdoor" ~ "Felony (Outdoor)",
      metric == "pct_violent_outdoor" ~ "Violent (Outdoor)"
    ),
    metric_label = factor(metric_label, levels = c(
      "Gun Violence", "Shootings", "Felony Violent", 
      "All Violent", "Felony (Outdoor)", "Violent (Outdoor)"
    ))
  )

p_capture_rates <- ggplot(capture_plot_data, 
                          aes(x = model, y = pct, fill = model)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(pct, "%")), vjust = -0.3, size = 2.5) +
  facet_wrap(~metric_label, ncol = 3, scales = "free_y") +
  scale_fill_manual(values = model_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Crime Capture Rates by Model (N = 300)",
    subtitle = "% of citywide crime captured in top 300 blocks",
    x = NULL,
    y = "% of Citywide Crime"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
p_capture_rates
#------------------------------------------------------------------------------
# PLOT 2: Top GV Block Coverage by N
#------------------------------------------------------------------------------

cat("  Creating top GV coverage plot...\n")

gv_coverage_plot_data <- top_gv_coverage %>%
  select(model, N, top_20_gv_captured, top_50_gv_captured) %>%
  pivot_longer(c(top_20_gv_captured, top_50_gv_captured), 
               names_to = "metric", values_to = "count") %>%
  mutate(
    metric_label = if_else(metric == "top_20_gv_captured", "Top 20 GV Blocks", "Top 50 GV Blocks"),
    N = factor(paste0("N = ", N))
  )

p_gv_coverage <- ggplot(gv_coverage_plot_data,
                        aes(x = model, y = count, fill = N)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = count), 
            position = position_dodge(width = 0.8), vjust = -0.3, size = 2.5) +
  facet_wrap(~metric_label) +
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Coverage of Top Gun Violence Blocks",
    subtitle = "Number of top 20/50 GV blocks captured by each model",
    x = NULL,
    y = "Blocks Captured",
    fill = "Sample Size"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
p_gv_coverage
#------------------------------------------------------------------------------
# PLOT 3: Overlap Heatmap (N = 300)
#------------------------------------------------------------------------------

cat("  Creating overlap heatmap...\n")

overlap_heatmap_data <- pairwise_overlap %>%
  filter(N == 300) %>%
  select(model1, model2, overlap) %>%
  # Make symmetric matrix data
  bind_rows(
    pairwise_overlap %>%
      filter(N == 300) %>%
      transmute(model1 = model2, model2 = model1, overlap)
  ) %>%
  # Add diagonal
  bind_rows(
    tibble(model1 = MODEL_NAMES, model2 = MODEL_NAMES, overlap = 300)
  )

p_overlap_heatmap <- ggplot(overlap_heatmap_data, 
                            aes(x = model1, y = model2, fill = overlap)) +
  geom_tile(color = "white") +
  geom_text(aes(label = overlap), size = 3) +
  scale_fill_gradient2(low = "white", mid = "lightblue", high = "darkblue",
                       midpoint = 200) +
  labs(
    title = "Pairwise Model Overlap (N = 300)",
    subtitle = "Number of blocks appearing in both models' top 300",
    x = NULL,
    y = NULL,
    fill = "Overlap"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
        axis.text.y = element_text(size = 8))
p_overlap_heatmap
#------------------------------------------------------------------------------
# PLOT 4: Model Category Comparison
#------------------------------------------------------------------------------

cat("  Creating category comparison plot...\n")

category_comparison <- model_comparison_full %>%
  filter(N == 300) %>%
  group_by(category) %>%
  summarise(
    avg_pct_gv = mean(pct_gun_violence),
    avg_pct_fv = mean(pct_felony_violent),
    avg_pct_vc = mean(pct_violent_crime),
    avg_top_20 = mean(top_20_gv),
    .groups = "drop"
  ) %>%
  pivot_longer(-category, names_to = "metric", values_to = "value") %>%
  mutate(
    metric_label = case_when(
      metric == "avg_pct_gv" ~ "Avg % GV Captured",
      metric == "avg_pct_fv" ~ "Avg % Felony Violent",
      metric == "avg_pct_vc" ~ "Avg % Violent Crime",
      metric == "avg_top_20" ~ "Avg Top 20 GV Covered"
    )
  )

p_category <- ggplot(category_comparison,
                     aes(x = category, y = value, fill = category)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(value, 1)), vjust = -0.3) +
  facet_wrap(~metric_label, scales = "free_y") +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Model Category Comparison (N = 300)",
    subtitle = "Average metrics by model category",
    x = NULL,
    y = NULL
  )
p_category
#------------------------------------------------------------------------------
# SAVE PLOTS
#------------------------------------------------------------------------------

cat("  Saving plots...\n")

ggsave("output/07_capture_rates_comparison.png", p_capture_rates, 
       width = 14, height = 10, dpi = 300)
ggsave("output/08_top_gv_coverage.png", p_gv_coverage, 
       width = 14, height = 6, dpi = 300)
ggsave("output/09_overlap_heatmap.png", p_overlap_heatmap, 
       width = 10, height = 8, dpi = 300)
ggsave("output/10_category_comparison.png", p_category, 
       width = 12, height = 8, dpi = 300)

# Combined comparison panel
combined_comparison <- (p_capture_rates) /
  (p_gv_coverage | p_overlap_heatmap) +
  plot_annotation(
    title = "EBC Model Comparison Summary",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )

ggsave("output/11_model_comparison_panel.png", combined_comparison, 
       width = 16, height = 16, dpi = 300)

cat("  Plots saved to output/\n")

#==============================================================================
# SECTION 7: SAVE DATA FRAMES
#==============================================================================

cat("\n\nSECTION 7: Saving data frames\n")
cat(strrep("-", 50), "\n")

write_csv(capture_rates, "output/comparison_capture_rates.csv")
write_csv(top_gv_coverage, "output/comparison_top_gv_coverage.csv")
write_csv(pairwise_overlap, "output/comparison_pairwise_overlap.csv")
write_csv(multimodel_overlap, "output/comparison_multimodel_overlap.csv")
write_csv(model_comparison_full, "output/comparison_full.csv")
write_csv(top_20_gv_detail, "output/comparison_top20_gv_detail.csv")

# Save overlap matrices as RDS
saveRDS(overlap_matrices, "output/overlap_matrices.rds")

cat("  Data frames saved to output/\n")

#==============================================================================
# SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("MODEL COMPARISON COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("DATA FRAMES CREATED:\n")
cat("  FULL (all N values):\n")
cat("    - capture_rates          : % of citywide crime captured\n")
cat("    - top_gv_coverage        : Coverage of top 20/50 GV blocks\n")
cat("    - pairwise_overlap       : Overlap between model pairs\n")
cat("    - multimodel_overlap     : Blocks in multiple models\n")
cat("    - model_comparison_full  : Comprehensive comparison table\n")
cat("    - top_20_gv_detail       : Detail on top 20 GV blocks\n")
cat("\n")
cat("  BY N (for easy inspection):\n")
cat("    - capture_rates_200, capture_rates_300, capture_rates_400\n")
cat("    - top_gv_coverage_200, top_gv_coverage_300, top_gv_coverage_400\n")
cat("    - pairwise_overlap_200, pairwise_overlap_300, pairwise_overlap_400\n")
cat("    - model_comparison_200, model_comparison_300, model_comparison_400\n")
cat("\n")

cat("PLOTS SAVED:\n")
cat("  - output/07_capture_rates_comparison.png\n")
cat("  - output/08_top_gv_coverage.png\n")
cat("  - output/09_overlap_heatmap.png\n")
cat("  - output/10_category_comparison.png\n")
cat("  - output/11_model_comparison_panel.png\n")
cat("\n")

