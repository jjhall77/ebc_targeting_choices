#==============================================================================
# 05_block_level_stats.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Compute per-block incident statistics for each model
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")
#   source("scripts/01_build_block_matrix.R")
#   source("scripts/02_model_definitions.R")
#   source("scripts/05_block_level_stats.R")
#
# KEY OUTPUTS:
#   - block_level_stats : Min/max/mean incidents per block per year
#   - outdoor_percentages : % of crime that is outdoor by model
#   - block_stats_wide : Wide format for easy comparison
#
# INCIDENT TYPES COMPUTED:
#   - Shootings
#   - Total gun violence (shootings + shots fired)
#   - Felony violent crime
#   - All violent crime (including misd assault)
#   - Outside felony violent crime
#   - Outside all violent crime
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
cat("BLOCK-LEVEL INCIDENT STATISTICS\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c("block_matrix", "MODELS", "MODEL_NAMES", "get_top_n", "TARGET_NS")

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun scripts 00, 01, and 02 first!")
}

# Create output directory
if (!dir.exists("output")) dir.create("output", recursive = TRUE)

# Eligible blocks
eligible <- block_matrix %>% filter(!excluded)

cat("Computing block-level statistics for", length(MODEL_NAMES), "models\n")
cat("Target sample sizes: N =", paste(TARGET_NS, collapse = ", "), "\n\n")

#==============================================================================
# SECTION 1: DEFINE INCIDENT TYPES TO ANALYZE
#==============================================================================

cat("SECTION 1: Defining incident types\n")
cat(strrep("-", 50), "\n")

# Incident types with their column names and labels
INCIDENT_TYPES <- list(
  list(col = "shootings", label = "Shootings", is_outdoor_variant = FALSE),
  list(col = "gun_violence", label = "Gun Violence", is_outdoor_variant = FALSE),
  list(col = "felony_violent", label = "Felony Violent", is_outdoor_variant = FALSE),
  list(col = "violent_crime", label = "All Violent Crime", is_outdoor_variant = FALSE),
  list(col = "felony_violent_outdoor", label = "Felony Violent (Outdoor)", is_outdoor_variant = TRUE),
  list(col = "violent_crime_outdoor", label = "All Violent (Outdoor)", is_outdoor_variant = TRUE)
)

cat("Incident types to analyze:\n")
for (inc in INCIDENT_TYPES) {
  cat("  -", inc$label, "(", inc$col, ")\n")
}
cat("\n")

#==============================================================================
# SECTION 2: COMPUTE BLOCK-LEVEL STATISTICS
#==============================================================================

cat("SECTION 2: Computing block-level statistics\n")
cat(strrep("-", 50), "\n")

# For each model, N, and incident type, compute:
# - Min, max, mean, median, SD of incidents per block (5-year total)
# - Annualized versions (divide by 5)

block_level_stats <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(TARGET_NS, function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    map_dfr(INCIDENT_TYPES, function(inc) {
      vals <- top_n[[inc$col]]
      
      tibble(
        model = model_name,
        N = n,
        incident_type = inc$label,
        # 5-year totals
        total_5yr = sum(vals),
        min_5yr = min(vals),
        max_5yr = max(vals),
        mean_5yr = round(mean(vals), 2),
        median_5yr = median(vals),
        sd_5yr = round(sd(vals), 2),
        # Annualized (divide by 5 years)
        total_annual = round(sum(vals) / 5, 1),
        min_annual = round(min(vals) / 5, 2),
        max_annual = round(max(vals) / 5, 2),
        mean_annual = round(mean(vals) / 5, 2),
        median_annual = round(median(vals) / 5, 2)
      )
    })
  })
})

# Create separate dataframes for each N
block_level_stats_200 <- block_level_stats %>% filter(N == 200) %>% select(-N)
block_level_stats_300 <- block_level_stats %>% filter(N == 300) %>% select(-N)
block_level_stats_400 <- block_level_stats %>% filter(N == 400) %>% select(-N)

cat("\nBLOCK-LEVEL STATISTICS:\n\n")

# Print for N = 200 and N = 400 (primary)
for (n in c(200, 400)) {
  cat("=== N =", n, "(PRIMARY) ===\n\n")
  for (model_name in MODEL_NAMES) {
    cat("  ", model_name, ":\n", sep = "")
    print(as.data.frame(block_level_stats %>% 
                          filter(N == n, model == model_name) %>%
                          select(incident_type, mean_annual, min_annual, max_annual, sd_5yr)), 
          row.names = FALSE)
    cat("\n")
  }
}

#==============================================================================
# SECTION 3: OUTDOOR PERCENTAGES
#==============================================================================

cat("\n\nSECTION 3: Computing outdoor percentages\n")
cat(strrep("-", 50), "\n")

outdoor_percentages <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(TARGET_NS, function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    tibble(
      model = model_name,
      N = n,
      # Total felony violent
      total_felony_violent = sum(top_n$felony_violent),
      total_felony_outdoor = sum(top_n$felony_violent_outdoor),
      pct_felony_outdoor = round(sum(top_n$felony_violent_outdoor) / 
                                   sum(top_n$felony_violent) * 100, 1),
      # Total all violent
      total_violent_crime = sum(top_n$violent_crime),
      total_violent_outdoor = sum(top_n$violent_crime_outdoor),
      pct_violent_outdoor = round(sum(top_n$violent_crime_outdoor) / 
                                    sum(top_n$violent_crime) * 100, 1)
    )
  })
})

# Create separate dataframes for each N
outdoor_percentages_200 <- outdoor_percentages %>% filter(N == 200) %>% select(-N)
outdoor_percentages_300 <- outdoor_percentages %>% filter(N == 300) %>% select(-N)
outdoor_percentages_400 <- outdoor_percentages %>% filter(N == 400) %>% select(-N)

cat("\nOUTDOOR PERCENTAGES:\n\n")
for (n in c(200, 400)) {
  cat("=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(outdoor_percentages %>% 
                        filter(N == n) %>%
                        select(model, pct_felony_outdoor, pct_violent_outdoor)), 
        row.names = FALSE)
  cat("\n")
}

#==============================================================================
# SECTION 4: WIDE FORMAT FOR EASY COMPARISON
#==============================================================================

cat("\n\nSECTION 4: Creating wide-format comparison tables\n")
cat(strrep("-", 50), "\n")

# Wide format: one row per incident type and N, columns for each model
block_stats_wide <- block_level_stats %>%
  select(model, N, incident_type, mean_annual) %>%
  pivot_wider(
    names_from = model,
    values_from = mean_annual
  ) %>%
  arrange(N, incident_type)

# Create separate wide dataframes for each N
block_stats_wide_200 <- block_stats_wide %>% filter(N == 200) %>% select(-N)
block_stats_wide_300 <- block_stats_wide %>% filter(N == 300) %>% select(-N)
block_stats_wide_400 <- block_stats_wide %>% filter(N == 400) %>% select(-N)

cat("\nMEAN ANNUAL INCIDENTS PER BLOCK BY MODEL:\n")

for (n in c(200, 400)) {
  cat("\n=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(block_stats_wide %>% filter(N == n) %>% select(-N)), row.names = FALSE)
}

# Also create min/max tables
block_stats_min <- block_level_stats %>%
  select(model, N, incident_type, min_annual) %>%
  pivot_wider(
    names_from = model,
    values_from = min_annual
  ) %>%
  arrange(N, incident_type)

block_stats_max <- block_level_stats %>%
  select(model, N, incident_type, max_annual) %>%
  pivot_wider(
    names_from = model,
    values_from = max_annual
  ) %>%
  arrange(N, incident_type)

# Create separate min/max dataframes for each N
block_stats_min_200 <- block_stats_min %>% filter(N == 200) %>% select(-N)
block_stats_min_300 <- block_stats_min %>% filter(N == 300) %>% select(-N)
block_stats_min_400 <- block_stats_min %>% filter(N == 400) %>% select(-N)

block_stats_max_200 <- block_stats_max %>% filter(N == 200) %>% select(-N)
block_stats_max_300 <- block_stats_max %>% filter(N == 300) %>% select(-N)
block_stats_max_400 <- block_stats_max %>% filter(N == 400) %>% select(-N)

cat("\nMINIMUM ANNUAL INCIDENTS PER BLOCK BY MODEL:\n")
for (n in c(200, 400)) {
  cat("\n=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(block_stats_min %>% filter(N == n) %>% select(-N)), row.names = FALSE)
}

cat("\nMAXIMUM ANNUAL INCIDENTS PER BLOCK BY MODEL:\n")
for (n in c(200, 400)) {
  cat("\n=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(block_stats_max %>% filter(N == n) %>% select(-N)), row.names = FALSE)
}

#==============================================================================
# SECTION 5: SUMMARY TABLE FOR REPORTING
#==============================================================================

cat("\n\nSECTION 5: Creating summary reporting table\n")
cat(strrep("-", 50), "\n")

# Comprehensive summary: one row per model-N combination
summary_for_reporting <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(TARGET_NS, function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    tibble(
      model = model_name,
      N = n,
      # Annualized means per block
      shootings_mean = round(mean(top_n$shootings) / 5, 2),
      gun_violence_mean = round(mean(top_n$gun_violence) / 5, 2),
      felony_violent_mean = round(mean(top_n$felony_violent) / 5, 2),
      all_violent_mean = round(mean(top_n$violent_crime) / 5, 2),
      outdoor_felony_mean = round(mean(top_n$felony_violent_outdoor) / 5, 2),
      outdoor_violent_mean = round(mean(top_n$violent_crime_outdoor) / 5, 2),
      # Min per block (annual)
      shootings_min = round(min(top_n$shootings) / 5, 2),
      gun_violence_min = round(min(top_n$gun_violence) / 5, 2),
      felony_violent_min = round(min(top_n$felony_violent) / 5, 2),
      all_violent_min = round(min(top_n$violent_crime) / 5, 2),
      # Max per block (annual)
      shootings_max = round(max(top_n$shootings) / 5, 2),
      gun_violence_max = round(max(top_n$gun_violence) / 5, 2),
      felony_violent_max = round(max(top_n$felony_violent) / 5, 2),
      all_violent_max = round(max(top_n$violent_crime) / 5, 2),
      # Outdoor percentages
      pct_felony_outdoor = round(sum(top_n$felony_violent_outdoor) / 
                                   sum(top_n$felony_violent) * 100, 1),
      pct_violent_outdoor = round(sum(top_n$violent_crime_outdoor) / 
                                    sum(top_n$violent_crime) * 100, 1)
    )
  })
})

# Create separate dataframes for each N
summary_for_reporting_200 <- summary_for_reporting %>% filter(N == 200) %>% select(-N)
summary_for_reporting_300 <- summary_for_reporting %>% filter(N == 300) %>% select(-N)
summary_for_reporting_400 <- summary_for_reporting %>% filter(N == 400) %>% select(-N)

cat("\nSUMMARY FOR REPORTING:\n\n")

# Print for N = 200 and 400 (primary)
for (n in c(200, 400)) {
  cat("=== N =", n, "(PRIMARY) ===\n\n")
  print(as.data.frame(summary_for_reporting %>% 
                        filter(N == n) %>%
                        select(model, gun_violence_mean, felony_violent_mean, all_violent_mean,
                               pct_felony_outdoor, pct_violent_outdoor)), 
        row.names = FALSE)
  cat("\n")
}

#==============================================================================
# SECTION 6: PUBLICATION-QUALITY PLOTS
#==============================================================================

cat("\n\nSECTION 6: Creating block-level statistics plots\n")
cat(strrep("-", 50), "\n")

# Color palette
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
# PLOT 1: Mean Annual Incidents by Model
#------------------------------------------------------------------------------

cat("  Creating mean incidents plot...\n")

mean_plot_data <- block_level_stats %>%
  filter(N == 300) %>%
  filter(incident_type %in% c("Gun Violence", "Felony Violent", "All Violent Crime")) %>%
  mutate(
    incident_type = factor(incident_type, 
                           levels = c("Gun Violence", "Felony Violent", "All Violent Crime"))
  )

p_mean_incidents <- ggplot(mean_plot_data,
                           aes(x = model, y = mean_annual, fill = incident_type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = mean_annual), 
            position = position_dodge(width = 0.8), vjust = -0.3, size = 2.5) +
  scale_fill_manual(values = c("Gun Violence" = "#E41A1C", 
                               "Felony Violent" = "#377EB8",
                               "All Violent Crime" = "#4DAF4A")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Mean Annual Incidents per Block by Model (N = 300)",
    subtitle = "Average incidents per block per year",
    x = NULL,
    y = "Mean Annual Incidents",
    fill = "Incident Type"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))

#------------------------------------------------------------------------------
# PLOT 2: Min/Max Range by Model
#------------------------------------------------------------------------------

cat("  Creating min/max range plot...\n")

range_plot_data <- block_level_stats %>%
  filter(N == 300, incident_type == "Gun Violence") %>%
  select(model, min_annual, max_annual, mean_annual)

p_range <- ggplot(range_plot_data, aes(x = model)) +
  geom_segment(aes(xend = model, y = min_annual, yend = max_annual),
               color = "gray50", linewidth = 2) +
  geom_point(aes(y = min_annual), color = "blue", size = 3) +
  geom_point(aes(y = max_annual), color = "red", size = 3) +
  geom_point(aes(y = mean_annual), color = "black", size = 3) +
  labs(
    title = "Gun Violence Range per Block by Model (N = 300)",
    subtitle = "Blue = min, Black = mean, Red = max (annual incidents)",
    x = NULL,
    y = "Annual Gun Violence Events per Block"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))

#------------------------------------------------------------------------------
# PLOT 3: Outdoor Percentages
#------------------------------------------------------------------------------

cat("  Creating outdoor percentages plot...\n")

outdoor_plot_data <- outdoor_percentages %>%
  filter(N == 300) %>%
  select(model, pct_felony_outdoor, pct_violent_outdoor) %>%
  pivot_longer(-model, names_to = "metric", values_to = "pct") %>%
  mutate(
    metric_label = if_else(metric == "pct_felony_outdoor", 
                           "Felony Violent", "All Violent Crime")
  )

p_outdoor_pct <- ggplot(outdoor_plot_data,
                        aes(x = model, y = pct, fill = metric_label)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(pct, "%")), 
            position = position_dodge(width = 0.8), vjust = -0.3, size = 2.5) +
  scale_fill_manual(values = c("Felony Violent" = "#377EB8", 
                               "All Violent Crime" = "#4DAF4A")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), limits = c(0, 100)) +
  labs(
    title = "Outdoor Crime Percentage by Model (N = 300)",
    subtitle = "% of violent crime that occurred outdoors",
    x = NULL,
    y = "% Outdoor",
    fill = "Crime Type"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))

#------------------------------------------------------------------------------
# PLOT 4: Comparison Across N
#------------------------------------------------------------------------------

cat("  Creating N comparison plot...\n")

n_comparison_data <- summary_for_reporting %>%
  select(model, N, gun_violence_mean, felony_violent_mean) %>%
  pivot_longer(c(gun_violence_mean, felony_violent_mean), 
               names_to = "metric", values_to = "value") %>%
  mutate(
    N = factor(paste0("N = ", N)),
    metric_label = if_else(metric == "gun_violence_mean", 
                           "Gun Violence", "Felony Violent")
  )

p_n_comparison <- ggplot(n_comparison_data,
                         aes(x = model, y = value, fill = N)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  facet_wrap(~metric_label, scales = "free_y") +
  scale_fill_brewer(palette = "Blues") +
  labs(
    title = "Mean Annual Incidents by Sample Size",
    subtitle = "How statistics change with N",
    x = NULL,
    y = "Mean Annual Incidents per Block",
    fill = "Sample Size"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7))

#------------------------------------------------------------------------------
# SAVE PLOTS
#------------------------------------------------------------------------------

cat("  Saving plots...\n")

ggsave("output/12_mean_incidents.png", p_mean_incidents, 
       width = 14, height = 6, dpi = 300)
ggsave("output/13_gv_range.png", p_range, 
       width = 12, height = 6, dpi = 300)
ggsave("output/14_outdoor_percentages.png", p_outdoor_pct, 
       width = 12, height = 6, dpi = 300)
ggsave("output/15_n_comparison.png", p_n_comparison, 
       width = 14, height = 6, dpi = 300)

# Combined panel
combined_stats <- (p_mean_incidents | p_outdoor_pct) /
  (p_range | p_n_comparison) +
  plot_annotation(
    title = "EBC Block-Level Statistics Summary",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )

ggsave("output/16_block_stats_panel.png", combined_stats, 
       width = 16, height = 12, dpi = 300)

cat("  Plots saved to output/\n")

#==============================================================================
# SECTION 7: MASTER SUMMARY DATAFRAME
#==============================================================================

cat("\n\nSECTION 7: Creating master summary dataframe\n")
cat(strrep("-", 50), "\n")

# Get citywide totals for capture rate calculations
citywide_gv <- sum(eligible$gun_violence)
citywide_shootings <- sum(eligible$shootings)
citywide_fv <- sum(eligible$felony_violent)
citywide_fv_outdoor <- sum(eligible$felony_violent_outdoor)
citywide_vc <- sum(eligible$violent_crime)
citywide_vc_outdoor <- sum(eligible$violent_crime_outdoor)

# Get top GV blocks for coverage metrics
top_20_gv_ids <- eligible %>%
  arrange(desc(gun_violence), desc(shootings)) %>%
  head(20) %>%
  pull(block_id)

top_50_gv_ids <- eligible %>%
  arrange(desc(gun_violence), desc(shootings)) %>%
  head(50) %>%
  pull(block_id)

# Create master dataframe for N=200 and N=400
master_summary <- map_dfr(MODEL_NAMES, function(model_name) {
  map_dfr(c(200, 400), function(n) {
    top_n <- get_top_n(block_matrix, model_name, n)
    
    # Totals for this selection
    total_gv <- sum(top_n$gun_violence)
    total_shootings <- sum(top_n$shootings)
    total_fv <- sum(top_n$felony_violent)
    total_fv_outdoor <- sum(top_n$felony_violent_outdoor)
    total_vc <- sum(top_n$violent_crime)
    total_vc_outdoor <- sum(top_n$violent_crime_outdoor)
    
    tibble(
      model = model_name,
      N = n,
      
      # ===== GUN VIOLENCE =====
      gv_total_5yr = round(total_gv, 1),
      gv_mean_annual = round(total_gv / n / 5, 2),
      gv_capture_pct = round(total_gv / citywide_gv * 100, 2),
      shootings_total_5yr = round(total_shootings, 1),
      shootings_mean_annual = round(total_shootings / n / 5, 2),
      shootings_capture_pct = round(total_shootings / citywide_shootings * 100, 2),
      top_20_gv_covered = sum(top_20_gv_ids %in% top_n$block_id),
      top_50_gv_covered = sum(top_50_gv_ids %in% top_n$block_id),
      
      # ===== FELONY VIOLENT =====
      fv_total_5yr = round(total_fv, 1),
      fv_mean_annual = round(total_fv / n / 5, 2),
      fv_capture_pct = round(total_fv / citywide_fv * 100, 2),
      fv_outdoor_total_5yr = round(total_fv_outdoor, 1),
      fv_outdoor_mean_annual = round(total_fv_outdoor / n / 5, 2),
      fv_outdoor_pct = round(total_fv_outdoor / total_fv * 100, 1),
      
      # ===== ALL VIOLENT CRIME =====
      vc_total_5yr = round(total_vc, 1),
      vc_mean_annual = round(total_vc / n / 5, 2),
      vc_capture_pct = round(total_vc / citywide_vc * 100, 2),
      vc_outdoor_total_5yr = round(total_vc_outdoor, 1),
      vc_outdoor_mean_annual = round(total_vc_outdoor / n / 5, 2),
      vc_outdoor_pct = round(total_vc_outdoor / total_vc * 100, 1),
      
      # ===== GEOGRAPHY =====
      n_precincts = n_distinct(top_n$precinct),
      n_boroughs = n_distinct(top_n$borough)
    )
  })
})

# Create separate dataframes for each N
master_summary_200 <- master_summary %>% filter(N == 200) %>% select(-N)
master_summary_400 <- master_summary %>% filter(N == 400) %>% select(-N)

cat("\nMASTER SUMMARY - N = 200 (PRIMARY):\n\n")

# Print in sections for readability
cat("--- Gun Violence Metrics ---\n")
print(as.data.frame(master_summary_200 %>% 
                      select(model, gv_mean_annual, gv_capture_pct, 
                             shootings_mean_annual, top_20_gv_covered, top_50_gv_covered)), 
      row.names = FALSE)

cat("\n--- Felony Violent Metrics ---\n")
print(as.data.frame(master_summary_200 %>% 
                      select(model, fv_mean_annual, fv_capture_pct, 
                             fv_outdoor_mean_annual, fv_outdoor_pct)), 
      row.names = FALSE)

cat("\n--- All Violent Crime Metrics ---\n")
print(as.data.frame(master_summary_200 %>% 
                      select(model, vc_mean_annual, vc_capture_pct, 
                             vc_outdoor_mean_annual, vc_outdoor_pct, n_precincts)), 
      row.names = FALSE)

cat("\n\nMASTER SUMMARY - N = 400 (PRIMARY):\n\n")

cat("--- Gun Violence Metrics ---\n")
print(as.data.frame(master_summary_400 %>% 
                      select(model, gv_mean_annual, gv_capture_pct, 
                             shootings_mean_annual, top_20_gv_covered, top_50_gv_covered)), 
      row.names = FALSE)

cat("\n--- Felony Violent Metrics ---\n")
print(as.data.frame(master_summary_400 %>% 
                      select(model, fv_mean_annual, fv_capture_pct, 
                             fv_outdoor_mean_annual, fv_outdoor_pct)), 
      row.names = FALSE)

cat("\n--- All Violent Crime Metrics ---\n")
print(as.data.frame(master_summary_400 %>% 
                      select(model, vc_mean_annual, vc_capture_pct, 
                             vc_outdoor_mean_annual, vc_outdoor_pct, n_precincts)), 
      row.names = FALSE)

#==============================================================================
# SECTION 8: SAVE DATA FRAMES
#==============================================================================

cat("\n\nSECTION 8: Saving data frames\n")
cat(strrep("-", 50), "\n")

write_csv(block_level_stats, "output/stats_block_level.csv")
write_csv(outdoor_percentages, "output/stats_outdoor_percentages.csv")
write_csv(block_stats_wide, "output/stats_mean_wide.csv")
write_csv(block_stats_min, "output/stats_min_wide.csv")
write_csv(block_stats_max, "output/stats_max_wide.csv")
write_csv(summary_for_reporting, "output/stats_summary_for_reporting.csv")
write_csv(master_summary, "output/stats_master_summary.csv")

cat("  Data frames saved to output/\n")

#==============================================================================
# SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("BLOCK-LEVEL STATISTICS COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("DATA FRAMES CREATED:\n")
cat("  FULL (all N values):\n")
cat("    - block_level_stats      : Full statistics by model/N/incident type\n")
cat("    - outdoor_percentages    : % outdoor crime by model\n")
cat("    - block_stats_wide       : Mean annual incidents (wide format)\n")
cat("    - block_stats_min        : Min annual incidents (wide format)\n")
cat("    - block_stats_max        : Max annual incidents (wide format)\n")
cat("    - summary_for_reporting  : Comprehensive summary table\n")
cat("    - master_summary         : Consolidated metrics for N=200/400\n")
cat("\n")
cat("  BY N (for easy inspection):\n")
cat("    - block_level_stats_200, block_level_stats_300, block_level_stats_400\n")
cat("    - outdoor_percentages_200, outdoor_percentages_300, outdoor_percentages_400\n")
cat("    - summary_for_reporting_200, summary_for_reporting_300, summary_for_reporting_400\n")
cat("    - block_stats_wide_200, block_stats_wide_300, block_stats_wide_400\n")
cat("    - block_stats_min_200, block_stats_min_300, block_stats_min_400\n")
cat("    - block_stats_max_200, block_stats_max_300, block_stats_max_400\n")
cat("    - master_summary_200, master_summary_400\n")
cat("\n")

cat("PLOTS SAVED:\n")
cat("  - output/12_mean_incidents.png\n")
cat("  - output/13_gv_range.png\n")
cat("  - output/14_outdoor_percentages.png\n")
cat("  - output/15_n_comparison.png\n")
cat("  - output/16_block_stats_panel.png\n")
cat("\n")