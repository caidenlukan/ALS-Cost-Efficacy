# ============================================================================
# CONTOUR ANALYSIS: RR vs COST
# ============================================================================
# Generates contour plots showing ICER across different HR/RR and cost values
# ============================================================================

rm(list = ls())

library(dplyr)
library(reshape2)
library(ggplot2)
library(viridis)
library(metR)

# Source existing model
source("R/Modeling/economic_engine.R")
source("R/Modeling/model_inputs.R")

# ============================================================================
# USER-DEFINED PARAMETERS
# ============================================================================

# --- ANALYSIS PARAMETERS ---
# Sequence of HR/RR values to test (0 = perfect effect, 1 = no effect)
RR_TREATMENT_SEQ <- seq(from = 0, to = 0.5, by = 0.01)


# Sequence of initial costs to test
COST_INITIAL_TREATMENT_SEQ <- seq(from = 989, to = 4000000 + 989, by = 50000)

# Choose outcome for ICER calculation
OUTCOME_TYPE <- "evLY"          # Options: "QALY" or "evLY"

# --- TREATMENT PARAMETERS (FIXED) ---
TREATMENT_GROUP <- "Hypothetical"
CONTROL_GROUP <- "Control"

# Monthly cost (fixed)
COST_TREATMENT_MONTHLY <- 0
COST_TREATMENT_ADMIN <- 0

# Treatment parameters
TX_BENEFIT_TREATMENT <- 1.0
P_DISC_TREATMENT <- 0.0
IV_USE <- 0
DRUG_COVERAGE <- TRUE          # TRUE = stages 1-3 only, FALSE = all stages

# evLY parameters
U_EXT <- 0.851                  # Utility for life extension

# --- CONTOUR PLOT SETTINGS ---
# ICER thresholds to show on plot (e.g., willingness-to-pay thresholds)
ICER_CONTOURS <- c(50000,150000,250000)

# Maximum ICER to display (values above will be capped for visualization)
MAX_ICER_DISPLAY <- 60000000

# ============================================================================
# LOAD DATA AND SET UP MODEL
# ============================================================================

life_table <- read.csv("ModelInputs/life_table.csv", fileEncoding = "UTF-8-BOM")
utility_df <- read.csv("ModelInputs/utility_inputs.csv")
cost_df_original <- read.csv("ModelInputs/cost_inputs.csv")

# Clean utilities
util_vectors <- clean_utility(utility_df, perspective = "P")

# Initial distribution
init_dist <- c(K1 = 0.284, K2 = 0.377, K3 = 0.339, K4a = 0, K4b = 0, D = 0)

# ============================================================================
# RUN CONTROL MODEL (ONLY ONCE)
# ============================================================================

cat("\n")
cat("========================================\n")
cat("  CONTOUR ANALYSIS SETUP\n")
cat("========================================\n\n")

cat("Running control model...\n")

# Set up control costs
cost_df_control <- cost_df_original
cost_vectors_control <- clean_costs(cost_df_control, perspective = "P")

static_data_control <- list(
  trans_probs = transition_probabilities,
  life_table = life_table,
  init_dist = init_dist,
  cost_vectors = cost_vectors_control,
  util_vectors = util_vectors
)

params_control <- list(
  min_age = 60,
  max_age = 85,
  tx_group = CONTROL_GROUP,
  control_group = CONTROL_GROUP,
  discount_rate = 0.03,
  lifetable_option = TRUE,
  drug_coverage = DRUG_COVERAGE,

  hr_tx_progression = 1.0,
  hr_tx_4a_4b = 1.0,
  hr_tx_death = 1.0,
  rr_tx_progression = 1.0,
  rr_tx_death = 1.0,

  hr_placeholder_progression = 1.0,
  hr_placeholder_4a_4b = 1.0,
  hr_placeholder_death = 1.0,
  rr_placeholder_progression = 1.0,
  rr_placeholder_death = 1.0,

  hr_edarv_progression = 1.0,
  hr_edarv_4a_4b = 1.0,
  hr_edarv_death = 1.0,
  rr_edarv_death = 1.0,

  hr_control_progression = 1.0,
  hr_control_4a_4b = 1.0,
  hr_control_death = 1.0,
  rr_control_progression = 1.0,
  rr_control_death = 1.0,

  tx_benefit_tx = 0.0,
  tx_benefit_placeholder = 0.0,
  tx_benefit_edarv = 0.0,
  tx_benefit_control = 0.0,

  iv_use = 0.0,

  p_disc_tx = 0.0,
  p_disc_placeholder = 0.0,
  p_disc_edarv = 0.0,
  p_disc_control = 0.0,

  cost_vectors = cost_vectors_control,
  util_vectors = util_vectors
)

results_control <- run_model_wrapper(
  params = params_control,
  static_data = static_data_control,
  use_hcc = TRUE,
  group_option = CONTROL_GROUP
)

# Calculate control outcomes
cost_pp_control <- results_control$Cost 
qaly_pp_control <- results_control$QALY 

# Calculate evLY for control
results_control$trace$evLY <- results_control$trace$cycle_QALYs
evly_pp_control <- sum(results_control$trace$evLY, na.rm = TRUE)

cat("Control results:\n")
cat("  Cost per person:  $", format(round(cost_pp_control), big.mark = ","), "\n", sep = "")
cat("  QALY per person:  ", round(qaly_pp_control, 3), "\n", sep = "")
cat("  evLY per person:  ", round(evly_pp_control / 12, 3), " (annual)\n\n", sep = "")

# ============================================================================
# LOOP THROUGH PARAMETER COMBINATIONS
# ============================================================================

cat("========================================\n")
cat("  RUNNING ANALYSIS GRID\n")
cat("========================================\n\n")

cat("HR/RR values:", length(RR_TREATMENT_SEQ), "\n")
cat("Cost values:", length(COST_INITIAL_TREATMENT_SEQ), "\n")
cat("Total combinations:", length(RR_TREATMENT_SEQ) * length(COST_INITIAL_TREATMENT_SEQ), "\n\n")

# Initialize results storage
results_grid <- expand.grid(
  HR_RR = RR_TREATMENT_SEQ,
  Cost_Initial = COST_INITIAL_TREATMENT_SEQ
)

results_grid$ICER_QALY <- NA
results_grid$ICER_evLY <- NA
results_grid$Incremental_Cost <- NA
results_grid$Incremental_QALY <- NA
results_grid$Incremental_evLY <- NA
results_grid$Treatment_Cost <- NA
results_grid$Treatment_QALY <- NA
results_grid$Treatment_evLY <- NA

# Progress tracking
total_runs <- nrow(results_grid)
progress_interval <- round(total_runs / 20)  # Update every 5%

cat("Running models...\n")
pb <- txtProgressBar(min = 0, max = total_runs, style = 3)

for (i in 1:nrow(results_grid)) {

  hr_rr_val <- results_grid$HR_RR[i]
  cost_init_val <- results_grid$Cost_Initial[i]

  # Update progress bar
  if (i %% progress_interval == 0 || i == total_runs) {
    setTxtProgressBar(pb, i)
  }

  # Set up treatment costs
  cost_df_treatment <- cost_df_original
  cost_df_treatment[cost_df_treatment$name == "hyp_tx_cost", "Live"] <- COST_TREATMENT_MONTHLY
  cost_df_treatment[cost_df_treatment$name == "hyp_tx_initiation_cost", "Live"] <- cost_init_val

  cost_vectors_treatment <- clean_costs(cost_df_treatment, perspective = "P")

  static_data_treatment <- list(
    trans_probs = transition_probabilities,
    life_table = life_table,
    init_dist = init_dist,
    cost_vectors = cost_vectors_treatment,
    util_vectors = util_vectors
  )

  # Build treatment parameters
  params_treatment <- list(
    min_age = 60,
    max_age = 85,
    tx_group = TREATMENT_GROUP,
    control_group = CONTROL_GROUP,
    discount_rate = 0.03,
    lifetable_option = TRUE,
    drug_coverage = DRUG_COVERAGE,

    hr_tx_progression = 1,
    hr_tx_4a_4b = 1,
    hr_tx_death = 1,
    rr_tx_progression = hr_rr_val,
    rr_tx_death = hr_rr_val,

    hr_placeholder_progression = 1.0,
    hr_placeholder_4a_4b = 1.0,
    hr_placeholder_death = 1.0,
    rr_placeholder_progression = 1.0,
    rr_placeholder_death = 1.0,

    hr_edarv_progression = 1.0,
    hr_edarv_4a_4b = 1.0,
    hr_edarv_death = 1.0,
    rr_edarv_death = 1.0,

    hr_control_progression = 1.0,
    hr_control_4a_4b = 1.0,
    hr_control_death = 1.0,
    rr_control_progression = 1.0,
    rr_control_death = 1.0,

    tx_benefit_tx = TX_BENEFIT_TREATMENT,
    tx_benefit_placeholder = 0.0,
    tx_benefit_edarv = 0.0,
    tx_benefit_control = 0.0,

    iv_use = IV_USE,

    p_disc_tx = P_DISC_TREATMENT,
    p_disc_placeholder = 0.0,
    p_disc_edarv = 0.0,
    p_disc_control = 0.0,

    cost_vectors = cost_vectors_treatment,
    util_vectors = util_vectors
  )

  # Run treatment model
  tryCatch({
    results_treatment <- run_model_wrapper(
      params = params_treatment,
      static_data = static_data_treatment,
      use_hcc = TRUE,
      group_option = TREATMENT_GROUP
    )
    

    # Calculate treatment outcomes
    cost_pp_treatment <- results_treatment$Cost 
    qaly_pp_treatment <- results_treatment$QALY 

    # Calculate evLY for treatment
    ly_diff <- results_treatment$trace$cycle_LYs - results_control$trace$cycle_LYs
    results_treatment$trace$evLY <- ifelse(
      ly_diff > 0,
      results_treatment$trace$cycle_QALYs + (ly_diff * U_EXT * results_treatment$trace$Discount),
      results_treatment$trace$cycle_QALYs
    )
    evly_pp_treatment <- sum(results_treatment$trace$evLY, na.rm = TRUE)

    # Calculate incrementals (convert monthly evLY to annual by dividing by 12, matching the app)
    incremental_cost <- cost_pp_treatment - cost_pp_control
    incremental_qaly <- qaly_pp_treatment - qaly_pp_control
    incremental_evly <- (evly_pp_treatment - evly_pp_control) / 12  # Convert monthly to annual

    # Calculate ICERs
    icer_qaly <- if (incremental_qaly > 0) incremental_cost / incremental_qaly else NA
    icer_evly <- if (incremental_evly > 0) incremental_cost / incremental_evly else NA

    # Store results (evLY values converted to annual)
    results_grid$ICER_QALY[i] <- icer_qaly
    results_grid$ICER_evLY[i] <- icer_evly
    results_grid$Incremental_Cost[i] <- incremental_cost
    results_grid$Incremental_QALY[i] <- incremental_qaly
    results_grid$Incremental_evLY[i] <- incremental_evly  # Already converted to annual above
    results_grid$Treatment_Cost[i] <- cost_pp_treatment
    results_grid$Treatment_QALY[i] <- qaly_pp_treatment
    results_grid$Treatment_evLY[i] <- evly_pp_treatment / 12  # Convert to annual for reporting

  }, error = function(e) {
    # If model fails, store NA
    results_grid$ICER_QALY[i] <- NA
    results_grid$ICER_evLY[i] <- NA
  })
}

close(pb)
cat("\n\nAnalysis complete!\n\n")

# ============================================================================
# PREPARE DATA FOR PLOTTING
# ============================================================================

cat("Preparing data for visualization...\n")
OUTCOME_TYPE <- "QALY"
# Select ICER column based on outcome type
if (OUTCOME_TYPE == "evLY") {
  results_grid$ICER <- results_grid$ICER_evLY
  outcome_label <- "ICER per evLY"
} else {
  results_grid$ICER <- results_grid$ICER_QALY
  outcome_label <- "ICER per QALY"
}

# Handle NA ICER values - fill with max display value instead of removing
# This prevents gaps/dots in the plot from missing data
results_grid_clean <- results_grid
results_grid_clean$ICER[is.na(results_grid_clean$ICER)] <- MAX_ICER_DISPLAY

# Calculate actual max ICER from simulation results
actual_max_icer <- max(results_grid_clean$ICER[results_grid_clean$ICER < MAX_ICER_DISPLAY], na.rm = TRUE)
cat("Maximum ICER from simulation: $", format(round(actual_max_icer), big.mark = ","), "\n", sep = "")

# Use the actual max or the predefined max, whichever is appropriate
display_max_icer <- min(actual_max_icer, MAX_ICER_DISPLAY)

# Cap ICER at display maximum for better visualization
results_grid_clean$ICER_capped <- pmin(results_grid_clean$ICER, display_max_icer, na.rm = TRUE)

cat("Valid results:", nrow(results_grid_clean), "out of", nrow(results_grid), "\n")
cat("Display max ICER: $", format(round(display_max_icer), big.mark = ","), "\n\n", sep = "")

# ============================================================================
# CREATE CONTOUR PLOT
# ============================================================================

cat("Creating contour plots...\n")

# Create data for zoomed plot (0-300K)
results_grid_zoom <- results_grid_clean
results_grid_zoom$ICER_capped_zoom <- pmin(results_grid_zoom$ICER, 300000, na.rm = TRUE)

# PLOT 1: Full range (0-8M)
cat("  Creating full range plot (0-$8M)...\n")
contour_plot_full <- ggplot(results_grid_clean, aes(x = HR_RR, y = Cost_Initial, z = ICER_capped)) +
  geom_raster(aes(fill = ICER_capped), interpolate = TRUE) +
  scale_fill_gradientn(
    colors = c("#000033", "#0066CC", "#66B2FF", "#B3D9FF", "#E6F2FF", "#FFCCCC", "#FF6666", "#FF3333", "#CC0000"),
    values = scales::rescale(c(0, 50000, 100000, 150000, 300000, 1000000, 3000000, 6000000, 8000000)),
    labels = scales::dollar_format(scale = 1e-6, suffix = "M"),
    name = outcome_label,
    limits = c(0, 8000000)
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::dollar_format(scale = 1e-6, suffix = "M")) +
  labs(
    title = paste("ICER Contour Analysis (Full Range):", outcome_label),
    subtitle = paste0(
      "Treatment: ", TREATMENT_GROUP, " vs ", CONTROL_GROUP
    ),
    x = "Hazard/Relative Risk Ratio\n(0 = Perfect Effect, 1 = No Effect)",
    y = "Initial Treatment Cost"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    legend.position = "right",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank()
  )

# PLOT 2: Zoomed range (0-300K)
cat("  Creating zoomed plot (0-$300K)...\n")
contour_plot_zoom <- ggplot(results_grid_zoom, aes(x = HR_RR, y = Cost_Initial, z = ICER_capped_zoom)) +
  geom_raster(aes(fill = ICER_capped_zoom), interpolate = TRUE) +
  geom_contour(color = "white", alpha = 0.7, breaks = c(50000, 150000, 250000), linewidth = 0.8) +
  scale_fill_gradientn(
    colors = c("#000033", "#000066", "#0066CC", "#66B2FF", "#B3D9FF", "#E6F2FF"),
    values = scales::rescale(c(0, 50000, 100000, 150000, 250000, 300000)),
    labels = scales::dollar_format(scale = 1e-3, suffix = "K"),
    name = outcome_label,
    limits = c(0, 300000)
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::dollar_format(scale = 1e-6, suffix = "M")) +
  labs(
    title = paste("ICER Contour Analysis (Zoomed):", outcome_label),
    subtitle = paste0(
      "Treatment: ", TREATMENT_GROUP, " vs ", CONTROL_GROUP
    ),
    x = "Hazard/Relative Risk Ratio\n(0 = Perfect Effect, 1 = No Effect)",
    y = "Initial Treatment Cost",
    caption = "Contour lines at $50K, $150K, $250K"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    legend.position = "right",
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank()
  )

# Keep backward compatibility
contour_plot <- contour_plot_full

# ============================================================================
# SAVE OUTPUTS
# ============================================================================

cat("Saving outputs...\n")

# Display both plots
print(contour_plot_full)
print(contour_plot_zoom)

# Save full range plot
cat("  Saving full range plot...\n")
ggsave(
  paste0("contour_plot_full_", OUTCOME_TYPE, ".png"),
  plot = contour_plot_full,
  width = 12,
  height = 8,
  dpi = 300
)

# Save zoomed plot
cat("  Saving zoomed plot...\n")
ggsave(
  paste0("contour_plot_zoom_", OUTCOME_TYPE, ".png"),
  plot = contour_plot_zoom,
  width = 12,
  height = 8,
  dpi = 300
)

# Save full results
write.csv(results_grid, paste0("contour_results_", OUTCOME_TYPE, ".csv"), row.names = FALSE)

# Create summary statistics
summary_stats <- data.frame(
  Statistic = c(
    "Min ICER",
    "Max ICER",
    "Median ICER",
    "Mean ICER",
    "HR/RR at Min ICER",
    "Cost at Min ICER",
    "HR/RR at Max ICER",
    "Cost at Max ICER"
  ),
  Value = c(
    sprintf("$%s", format(round(min(results_grid$ICER, na.rm = TRUE)), big.mark = ",")),
    sprintf("$%s", format(round(max(results_grid$ICER, na.rm = TRUE)), big.mark = ",")),
    sprintf("$%s", format(round(median(results_grid$ICER, na.rm = TRUE)), big.mark = ",")),
    sprintf("$%s", format(round(mean(results_grid$ICER, na.rm = TRUE)), big.mark = ",")),
    as.character(results_grid$HR_RR[which.min(results_grid$ICER)]),
    sprintf("$%s", format(results_grid$Cost_Initial[which.min(results_grid$ICER)], big.mark = ",")),
    as.character(results_grid$HR_RR[which.max(results_grid$ICER)]),
    sprintf("$%s", format(results_grid$Cost_Initial[which.max(results_grid$ICER)], big.mark = ","))
  )
)

write.csv(summary_stats, paste0("contour_summary_", OUTCOME_TYPE, ".csv"), row.names = FALSE)

cat("  - contour_plot_full_", OUTCOME_TYPE, ".png (0-$8M range)\n", sep = "")
cat("  - contour_plot_zoom_", OUTCOME_TYPE, ".png (0-$300K range)\n", sep = "")
cat("  - contour_results_", OUTCOME_TYPE, ".csv\n", sep = "")
cat("  - contour_summary_", OUTCOME_TYPE, ".csv\n", sep = "")

# ============================================================================
# DISPLAY SUMMARY
# ============================================================================

cat("\n")
cat("========================================\n")
cat("  ANALYSIS SUMMARY\n")
cat("========================================\n\n")

print(summary_stats, row.names = FALSE)

cat("\n")
cat("========================================\n")
cat("  CONTOUR ANALYSIS COMPLETE\n")
cat("========================================\n")
cat("Two plots generated:\n")
cat("  1. Full range (0-$8M)\n")
cat("  2. Zoomed view (0-$300K with contour lines)\n\n")
