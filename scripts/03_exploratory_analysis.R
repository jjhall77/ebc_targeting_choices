#==============================================================================
# 03_exploratory_analysis.R
# Every Block Counts (EBC) Targeting Analysis
# Purpose: Exploratory data analysis - distributions, basic statistics
#==============================================================================
#
# USAGE:
#   source("scripts/00_load_data.R")
#   source("scripts/01_build_block_matrix.R")
#   source("scripts/02_model_definitions.R")
#   source("scripts/03_exploratory_analysis.R")
#
# OUTPUTS:
#   - Various summary data frames for inspection
#   - Publication-quality plots saved to output/
#
#==============================================================================

library(tidyverse)
library(ggplot2)
library(scales)
library(patchwork)

# Set theme for publication-quality plots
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
cat("EXPLORATORY DATA ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

#==============================================================================
# VERIFY REQUIRED OBJECTS
#==============================================================================

required_objects <- c("block_matrix", "MODELS", "rank_blocks", "TARGET_NS")

missing <- setdiff(required_objects, ls())
if (length(missing) > 0) {
  stop("Missing objects: ", paste(missing, collapse = ", "),
       "\nRun scripts 00, 01, and 02 first!")
}

# Create output directory
if (!dir.exists("output")) dir.create("output", recursive = TRUE)

# Work with eligible blocks only
eligible <- block_matrix %>% filter(!excluded)
n_eligible <- nrow(eligible)

cat("Working with", format(n_eligible, big.mark = ","), "eligible blocks\n\n")

#==============================================================================
# SECTION 1: BLOCK-LEVEL SUMMARY STATISTICS
#==============================================================================

cat("SECTION 1: Block-level summary statistics\n")
cat(strrep("-", 50), "\n")

# Compute summary stats for key metrics
summary_metrics <- c("gun_violence", "shootings", "shots_fired",
                     "violent_crime", "violent_crime_outdoor",
                     "felony_violent", "felony_violent_outdoor",
                     "chi_full", "chi_outdoor", "chi_felony", "chi_felony_outdoor")

block_summary_stats <- map_dfr(summary_metrics, function(metric) {
  vals <- eligible[[metric]]
  tibble(
    metric = metric,
    min = min(vals),
    q25 = quantile(vals, 0.25),
    median = median(vals),
    mean = round(mean(vals), 2),
    q75 = quantile(vals, 0.75),
    q90 = quantile(vals, 0.90),
    q95 = quantile(vals, 0.95),
    q99 = quantile(vals, 0.99),
    max = max(vals),
    sd = round(sd(vals), 2),
    n_zero = sum(vals == 0),
    pct_zero = round(sum(vals == 0) / n_eligible * 100, 1)
  )
})

cat("\nBLOCK-LEVEL SUMMARY STATISTICS (5-year totals):\n\n")
print(as.data.frame(block_summary_stats), row.names = FALSE)

#==============================================================================
# SECTION 2: BLOCKS WITH CRIME THRESHOLDS
#==============================================================================

cat("\n\nSECTION 2: Blocks meeting various thresholds\n")
cat(strrep("-", 50), "\n")

threshold_summary <- tibble(
  description = c(
    "Blocks with ≥1 shooting",
    "Blocks with ≥2 shootings",
    "Blocks with ≥5 shootings",
    "Blocks with ≥1 gun violence",
    "Blocks with ≥5 gun violence",
    "Blocks with ≥10 gun violence",
    "Blocks with ≥1 felony violent",
    "Blocks with ≥5 felony violent",
    "Blocks with ≥10 felony violent",
    "Blocks with ≥20 felony violent",
    "Blocks with ≥1 violent crime",
    "Blocks with ≥10 violent crime",
    "Blocks with ≥20 violent crime",
    "Blocks with ≥50 violent crime"
  ),
  n_blocks = c(
    sum(eligible$shootings >= 1),
    sum(eligible$shootings >= 2),
    sum(eligible$shootings >= 5),
    sum(eligible$gun_violence >= 1),
    sum(eligible$gun_violence >= 5),
    sum(eligible$gun_violence >= 10),
    sum(eligible$felony_violent >= 1),
    sum(eligible$felony_violent >= 5),
    sum(eligible$felony_violent >= 10),
    sum(eligible$felony_violent >= 20),
    sum(eligible$violent_crime >= 1),
    sum(eligible$violent_crime >= 10),
    sum(eligible$violent_crime >= 20),
    sum(eligible$violent_crime >= 50)
  ),
  pct_of_eligible = round(n_blocks / n_eligible * 100, 2)
)

cat("\nBLOCKS MEETING CRIME THRESHOLDS:\n\n")
print(as.data.frame(threshold_summary), row.names = FALSE)

#==============================================================================
# SECTION 3: BOROUGH DISTRIBUTION
#==============================================================================

cat("\n\nSECTION 3: Borough distribution\n")
cat(strrep("-", 50), "\n")

borough_summary <- eligible %>%
  group_by(borough) %>%
  summarise(
    n_blocks = n(),
    total_gun_violence = sum(gun_violence),
    total_shootings = sum(shootings),
    total_felony_violent = sum(felony_violent),
    total_violent_crime = sum(violent_crime),
    total_chi_full = sum(chi_full),
    .groups = "drop"
  ) %>%
  mutate(
    pct_blocks = round(n_blocks / sum(n_blocks) * 100, 1),
    pct_gun_violence = round(total_gun_violence / sum(total_gun_violence) * 100, 1),
    pct_felony_violent = round(total_felony_violent / sum(total_felony_violent) * 100, 1)
  ) %>%
  arrange(desc(total_gun_violence))

cat("\nBOROUGH SUMMARY:\n\n")
print(as.data.frame(borough_summary), row.names = FALSE)

#==============================================================================
# SECTION 4: PRECINCT DISTRIBUTION
#==============================================================================

cat("\n\nSECTION 4: Precinct distribution (top 20 by gun violence)\n")
cat(strrep("-", 50), "\n")

precinct_summary <- eligible %>%
  group_by(precinct, borough) %>%
  summarise(
    n_blocks = n(),
    total_gun_violence = sum(gun_violence),
    total_shootings = sum(shootings),
    total_felony_violent = sum(felony_violent),
    total_violent_crime = sum(violent_crime),
    .groups = "drop"
  ) %>%
  arrange(desc(total_gun_violence)) %>%
  mutate(rank = row_number())

cat("\nTOP 20 PRECINCTS BY GUN VIOLENCE:\n\n")
print(as.data.frame(precinct_summary %>% head(20)), row.names = FALSE)

#==============================================================================
# SECTION 5: OUTDOOR VS INDOOR CRIME
#==============================================================================

cat("\n\nSECTION 5: Outdoor vs Indoor crime analysis\n")
cat(strrep("-", 50), "\n")

outdoor_summary <- tibble(
  crime_type = c("Murder", "Robbery", "Felony Assault", "Misd Assault",
                 "Felony Violent (total)", "All Violent Crime"),
  total = c(
    sum(eligible$murder),
    sum(eligible$robbery),
    sum(eligible$felony_assault),
    sum(eligible$misd_assault),
    sum(eligible$felony_violent),
    sum(eligible$violent_crime)
  ),
  outdoor = c(
    sum(eligible$murder_outdoor),
    sum(eligible$robbery_outdoor),
    sum(eligible$felony_assault_outdoor),
    sum(eligible$misd_assault_outdoor),
    sum(eligible$felony_violent_outdoor),
    sum(eligible$violent_crime_outdoor)
  ),
  pct_outdoor = round(outdoor / total * 100, 1)
)

cat("\nOUTDOOR VS INDOOR CRIME:\n\n")
print(as.data.frame(outdoor_summary), row.names = FALSE)

#==============================================================================
# SECTION 6: CONCENTRATION ANALYSIS
#==============================================================================

cat("\n\nSECTION 6: Crime concentration analysis\n")
cat(strrep("-", 50), "\n")

# Calculate what % of crime is on top X blocks
concentration_metrics <- c("gun_violence", "shootings", "felony_violent", 
                           "violent_crime", "chi_full", "chi_outdoor", 
                           "chi_felony", "chi_felony_outdoor")

concentration_analysis <- map_dfr(concentration_metrics, function(metric) {
  # Sort blocks by this metric
  sorted <- eligible %>% arrange(desc(!!sym(metric)))
  total <- sum(sorted[[metric]])
  
  # Calculate cumulative share at various points
  map_dfr(c(100, 200, 300, 400, 500, 1000), function(n) {
    top_n_total <- sum(sorted[[metric]][1:min(n, nrow(sorted))])
    tibble(
      metric = metric,
      top_n = n,
      total_in_top_n = round(top_n_total, 1),
      pct_of_citywide = round(top_n_total / total * 100, 2)
    )
  })
})

cat("\nCRIME CONCENTRATION (% of citywide total on top N blocks):\n\n")

# Pivot to wide format for readability
concentration_wide <- concentration_analysis %>%
  select(metric, top_n, pct_of_citywide) %>%
  pivot_wider(names_from = top_n, values_from = pct_of_citywide, names_prefix = "Top_")

print(as.data.frame(concentration_wide), row.names = FALSE)

#==============================================================================
# SECTION 7: PUBLICATION-QUALITY PLOTS
#==============================================================================

cat("\n\nSECTION 7: Creating publication-quality plots\n")
cat(strrep("-", 50), "\n")

# Color palette
pal <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")

#------------------------------------------------------------------------------
# PLOT 1: Distribution of Gun Violence Events per Block
#------------------------------------------------------------------------------

cat("  Creating gun violence distribution plot...\n")

p_gv_dist <- eligible %>%
  filter(gun_violence > 0) %>%
  ggplot(aes(x = gun_violence)) +
  geom_histogram(binwidth = 1, fill = pal[1], color = "white", alpha = 0.8) +
  scale_x_continuous(breaks = seq(0, 50, 5)) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Distribution of Gun Violence Events per Block",
    subtitle = paste0("5-year baseline (", format(START_DATE, "%b %Y"), " - ", 
                      format(END_DATE, "%b %Y"), ") | Blocks with ≥1 event"),
    x = "Gun Violence Events (5-year total)",
    y = "Number of Blocks"
  ) +
  coord_cartesian(xlim = c(0, 50))
p_gv_dist
#------------------------------------------------------------------------------
# PLOT 2: Distribution of Felony Violent Crime per Block
#------------------------------------------------------------------------------

cat("  Creating felony violent distribution plot...\n")

p_fv_dist <- eligible %>%
  filter(felony_violent > 0) %>%
  ggplot(aes(x = felony_violent)) +
  geom_histogram(binwidth = 2, fill = pal[2], color = "white", alpha = 0.8) +
  scale_x_continuous(breaks = seq(0, 100, 10)) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Distribution of Felony Violent Crime per Block",
    subtitle = paste0("5-year baseline | Blocks with ≥1 event"),
    x = "Felony Violent Crimes (5-year total)",
    y = "Number of Blocks"
  ) +
  coord_cartesian(xlim = c(0, 100))
p_fv_dist
#------------------------------------------------------------------------------
# PLOT 3: Concentration Curves
#------------------------------------------------------------------------------

cat("  Creating concentration curves...\n")

# Build concentration curve data
conc_curve_data <- map_dfr(
  c("gun_violence", "shootings", "felony_violent", "violent_crime"),
  function(metric) {
    sorted <- eligible %>% arrange(desc(!!sym(metric)))
    total <- sum(sorted[[metric]])
    cumsum_vals <- cumsum(sorted[[metric]])
    
    # Sample at regular intervals for plotting
    n_points <- min(1000, nrow(sorted))
    idx <- round(seq(1, nrow(sorted), length.out = n_points))
    
    tibble(
      metric = metric,
      n_blocks = idx,
      pct_blocks = idx / nrow(sorted) * 100,
      cumulative = cumsum_vals[idx],
      pct_crime = cumsum_vals[idx] / total * 100
    )
  }
)

# Add nice labels
conc_curve_data <- conc_curve_data %>%
  mutate(
    metric_label = case_when(
      metric == "gun_violence" ~ "Gun Violence",
      metric == "shootings" ~ "Shootings",
      metric == "felony_violent" ~ "Felony Violent",
      metric == "violent_crime" ~ "All Violent Crime"
    )
  )

p_concentration <- ggplot(conc_curve_data, 
                          aes(x = n_blocks, y = pct_crime, color = metric_label)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = c(200, 300, 400), linetype = "dashed", color = "gray50", alpha = 0.5) +
  annotate("text", x = c(200, 300, 400), y = 5, 
           label = c("N=200", "N=300", "N=400"), size = 3, hjust = 0) +
  scale_color_manual(values = pal[1:4]) +
  scale_x_continuous(labels = comma, breaks = c(0, 200, 400, 600, 800, 1000)) +
  scale_y_continuous(breaks = seq(0, 100, 10)) +
  labs(
    title = "Crime Concentration Curves",
    subtitle = "Cumulative % of citywide crime captured by top N blocks",
    x = "Number of Blocks (ranked by crime type)",
    y = "Cumulative % of Citywide Crime",
    color = "Crime Type"
  ) +
  coord_cartesian(xlim = c(0, 1000), ylim = c(0, 100))
p_concentration
#------------------------------------------------------------------------------
# PLOT 4: Borough Distribution of Crime
#------------------------------------------------------------------------------

cat("  Creating borough distribution plot...\n")

borough_plot_data <- borough_summary %>%
  select(borough, gun_violence = pct_gun_violence, 
         felony_violent = pct_felony_violent, 
         blocks = pct_blocks) %>%
  pivot_longer(-borough, names_to = "metric", values_to = "pct") %>%
  mutate(
    metric_label = case_when(
      metric == "gun_violence" ~ "Gun Violence",
      metric == "felony_violent" ~ "Felony Violent",
      metric == "blocks" ~ "Eligible Blocks"
    )
  )

p_borough <- ggplot(borough_plot_data, 
                    aes(x = reorder(borough, -pct), y = pct, fill = metric_label)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(pct, "%")), 
            position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
  scale_fill_manual(values = pal[c(1, 2, 4)]) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Crime Distribution by Borough",
    subtitle = "% of citywide total in each borough",
    x = NULL,
    y = "Percentage of Citywide Total",
    fill = NULL
  )
p_borough
#------------------------------------------------------------------------------
# PLOT 5: Top 20 Precincts by Gun Violence
#------------------------------------------------------------------------------

cat("  Creating top precincts plot...\n")

p_precincts <- precinct_summary %>%
  head(20) %>%
  ggplot(aes(x = reorder(factor(precinct), -total_gun_violence), 
             y = total_gun_violence, fill = borough)) +
  geom_col() +
  geom_text(aes(label = total_gun_violence), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Bronx" = pal[1], "Brooklyn" = pal[2], 
                               "Manhattan" = pal[3], "Queens" = pal[4], 
                               "Staten Island" = pal[5])) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Top 20 Precincts by Gun Violence",
    subtitle = "5-year total (shootings + shots fired)",
    x = "Precinct",
    y = "Gun Violence Events",
    fill = "Borough"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p_precincts
#------------------------------------------------------------------------------
# PLOT 6: Outdoor vs Indoor Crime
#------------------------------------------------------------------------------

cat("  Creating outdoor vs indoor plot...\n")

outdoor_plot_data <- outdoor_summary %>%
  filter(crime_type != "Felony Violent (total)" & crime_type != "All Violent Crime") %>%
  mutate(indoor = total - outdoor) %>%
  select(crime_type, Outdoor = outdoor, Indoor = indoor) %>%
  pivot_longer(-crime_type, names_to = "location", values_to = "count")

p_outdoor <- ggplot(outdoor_plot_data, 
                    aes(x = reorder(crime_type, -count), y = count, fill = location)) +
  geom_col(position = "stack") +
  scale_fill_manual(values = c("Outdoor" = pal[3], "Indoor" = "gray70")) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Indoor vs Outdoor Crime by Type",
    subtitle = "5-year total across all eligible blocks",
    x = NULL,
    y = "Number of Crimes",
    fill = "Location"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p_outdoor
#------------------------------------------------------------------------------
# SAVE PLOTS
#------------------------------------------------------------------------------

cat("  Saving plots...\n")

ggsave("output/01_gv_distribution.png", p_gv_dist, 
       width = 10, height = 6, dpi = 300)
ggsave("output/02_fv_distribution.png", p_fv_dist, 
       width = 10, height = 6, dpi = 300)
ggsave("output/03_concentration_curves.png", p_concentration, 
       width = 10, height = 7, dpi = 300)
ggsave("output/04_borough_distribution.png", p_borough, 
       width = 10, height = 6, dpi = 300)
ggsave("output/05_top_precincts.png", p_precincts, 
       width = 12, height = 6, dpi = 300)
ggsave("output/06_outdoor_vs_indoor.png", p_outdoor, 
       width = 10, height = 6, dpi = 300)

# Combined summary panel
cat("  Creating combined summary panel...\n")

combined_panel <- (p_gv_dist | p_fv_dist) /
  (p_concentration | p_borough) +
  plot_annotation(
    title = "EBC Targeting Analysis: Exploratory Data Summary",
    subtitle = paste0("Baseline: ", format(START_DATE, "%b %d, %Y"), " to ", 
                      format(END_DATE, "%b %d, %Y")),
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )
combined_panel
ggsave("output/00_eda_summary_panel.png", combined_panel, 
       width = 16, height = 12, dpi = 300)

cat("  Plots saved to output/\n")

#==============================================================================
# SECTION 8: SAVE DATA FRAMES
#==============================================================================

cat("\n\nSECTION 8: Saving data frames\n")
cat(strrep("-", 50), "\n")

write_csv(block_summary_stats, "output/eda_block_summary_stats.csv")
write_csv(threshold_summary, "output/eda_threshold_summary.csv")
write_csv(borough_summary, "output/eda_borough_summary.csv")
write_csv(precinct_summary, "output/eda_precinct_summary.csv")
write_csv(outdoor_summary, "output/eda_outdoor_summary.csv")
write_csv(concentration_wide, "output/eda_concentration_summary.csv")

cat("  Data frames saved to output/\n")

#==============================================================================
# SUMMARY
#==============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("EXPLORATORY ANALYSIS COMPLETE\n")
cat(strrep("=", 70), "\n\n")

cat("DATA FRAMES CREATED:\n")
cat("  - block_summary_stats    : Summary statistics for key metrics\n")
cat("  - threshold_summary      : Blocks meeting various thresholds\n")
cat("  - borough_summary        : Crime totals by borough\n")
cat("  - precinct_summary       : Crime totals by precinct\n")
cat("  - outdoor_summary        : Indoor vs outdoor breakdown\n")
cat("  - concentration_wide     : Crime concentration summary\n")
cat("\n")

cat("PLOTS SAVED:\n")
cat("  - output/00_eda_summary_panel.png\n")
cat("  - output/01_gv_distribution.png\n")
cat("  - output/02_fv_distribution.png\n")
cat("  - output/03_concentration_curves.png\n")
cat("  - output/04_borough_distribution.png\n")
cat("  - output/05_top_precincts.png\n")
cat("  - output/06_outdoor_vs_indoor.png\n")
cat("\n")
