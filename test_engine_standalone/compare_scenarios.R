# Compare Multiple Scenarios
# This script runs multiple parameter combinations and compares results

rm(list = ls())

library(dplyr)
library(reshape2)

source("../R/Modeling/economic_engine.R")
source("../R/Modeling/model_inputs.R")

# Load data
life_table <- read.csv("../ModelInputs/life_table.csv", fileEncoding = "UTF-8-BOM")
utility_df <- read.csv("../ModelInputs/utility_inputs.csv")
cost_df <- read.csv("../ModelInputs/cost_inputs.csv")

init_dist <- c(K1 = 1000, K2 = 0, K3 = 0, K4a = 0, K4b = 0, D = 0)
cost_vectors <- clean_costs(cost_df, perspective = "P")
util_vectors <- clean_utility(utility_df, perspective = "P")

static_data <- list(
  trans_probs = transition_probabilities,
  life_table = life_table,
  init_dist = init_dist,
  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# ============================================================================
# DEFINE SCENARIOS TO COMPARE
# ============================================================================

# Base parameter template
base_params <- list(
  min_age = 56,
  max_age = 100,
  discount_rate = 0.03,
  lifetable_option = TRUE,
  drug_coverage = FALSE,
  control_group = "Control",

  hr_tx_progression = 0.8,
  hr_tx_4a_4b = 0.9,
  hr_tx_death = 0.85,
  hr_edarv_progression = 0.85,
  hr_edarv_4a_4b = 0.9,
  hr_edarv_death = 0.88,
  hr_AMX_death = 0.75,
  rr_AMX_progression = 0.9,
  hr_control = 1.0,

  tx_benefit_tx = 1.0,
  tx_benefit_AMX = 1.0,
  tx_benefit_edarv = 1.0,
  tx_benefit_control = 0.0,

  iv_use = 0.5,

  baseline_use_tx = 1.0,
  baseline_use_AMX = 0.6,
  baseline_use_edarv = 0.5,
  baseline_use_control = 0.0,

  p_disc_tx = 0.0,
  p_disc_AMX = 0.05,
  p_disc_edarv = 0.03,
  p_disc_control = 0.0,

  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# Define scenarios by modifying base parameters
scenarios <- list(
  list(
    name = "1. Base Case AMX",
    tx_group = "AMX",
    modifications = list()
  ),

  list(
    name = "2. AMX - Strong Effect",
    tx_group = "AMX",
    modifications = list(
      hr_AMX_death = 0.65,
      rr_AMX_progression = 0.80
    )
  ),

  list(
    name = "3. AMX - Weak Effect",
    tx_group = "AMX",
    modifications = list(
      hr_AMX_death = 0.85,
      rr_AMX_progression = 0.95
    )
  ),

  list(
    name = "4. AMX - High Discontinuation",
    tx_group = "AMX",
    modifications = list(
      p_disc_AMX = 0.10,
      p_disc_edarv = 0.08
    )
  ),

  list(
    name = "5. AMX - Low IV Use",
    tx_group = "AMX",
    modifications = list(
      iv_use = 0.2,
      baseline_use_AMX = 0.3
    )
  ),

  list(
    name = "6. Edarvone Base",
    tx_group = "Edarvone",
    modifications = list()
  ),

  list(
    name = "7. Control",
    tx_group = "Control",
    modifications = list()
  )
)

# ============================================================================
# RUN ALL SCENARIOS
# ============================================================================

cat("\n")
cat("========================================\n")
cat("  SCENARIO COMPARISON\n")
cat("========================================\n\n")

results_list <- list()
summary_rows <- list()

for (i in seq_along(scenarios)) {
  scenario <- scenarios[[i]]

  cat(sprintf("Running %s...\n", scenario$name))

  # Build parameters
  params <- base_params
  params$tx_group <- scenario$tx_group

  # Apply modifications
  if (length(scenario$modifications) > 0) {
    for (param_name in names(scenario$modifications)) {
      params[[param_name]] <- scenario$modifications[[param_name]]
    }
  }

  # Run model
  result <- run_model_wrapper(
    params = params,
    static_data = static_data,
    use_hcc = TRUE,
    group_option = scenario$tx_group
  )

  results_list[[scenario$name]] <- result

  # Store summary
  summary_rows[[i]] <- data.frame(
    Scenario = scenario$name,
    Treatment = scenario$tx_group,
    Total_Cost = result$Cost,
    Total_QALY = result$QALY,
    Total_LY = result$LY,
    Cost_per_QALY = NA,  # Will calculate vs control
    stringsAsFactors = FALSE
  )
}

# ============================================================================
# CREATE SUMMARY TABLE
# ============================================================================

summary_df <- do.call(rbind, summary_rows)

# Calculate incremental ratios vs control
control_cost <- summary_df[summary_df$Treatment == "Control", "Total_Cost"]
control_qaly <- summary_df[summary_df$Treatment == "Control", "Total_QALY"]

summary_df$Incremental_Cost <- summary_df$Total_Cost - control_cost
summary_df$Incremental_QALY <- summary_df$Total_QALY - control_qaly

# ICER (handle division by zero)
summary_df$ICER <- ifelse(
  summary_df$Incremental_QALY > 0,
  summary_df$Incremental_Cost / summary_df$Incremental_QALY,
  NA
)

# ============================================================================
# DISPLAY RESULTS
# ============================================================================

cat("\n")
cat("========================================\n")
cat("  SUMMARY RESULTS\n")
cat("========================================\n\n")

# Format for display
summary_display <- summary_df
summary_display$Total_Cost <- sprintf("$%s", format(round(summary_display$Total_Cost), big.mark = ","))
summary_display$Total_QALY <- round(summary_display$Total_QALY, 2)
summary_display$Total_LY <- round(summary_display$Total_LY, 2)
summary_display$Incremental_Cost <- sprintf("$%s", format(round(summary_display$Incremental_Cost), big.mark = ","))
summary_display$Incremental_QALY <- round(summary_display$Incremental_QALY, 2)
summary_display$ICER <- ifelse(
  is.na(summary_display$ICER),
  "N/A",
  sprintf("$%s", format(round(summary_display$ICER), big.mark = ","))
)

print(summary_display[, c("Scenario", "Total_Cost", "Total_QALY", "Incremental_Cost", "Incremental_QALY", "ICER")])

# ============================================================================
# SAVE OUTPUTS
# ============================================================================

cat("\n\nSaving results...\n")

# Save summary
write.csv(summary_df, "scenario_comparison_summary.csv", row.names = FALSE)
cat("  - scenario_comparison_summary.csv\n")

# Save individual traces
for (scenario_name in names(results_list)) {
  filename <- paste0("trace_", gsub("[^A-Za-z0-9]", "_", scenario_name), ".csv")
  write.csv(results_list[[scenario_name]]$trace, filename, row.names = FALSE)
  cat("  -", filename, "\n")
}

cat("\n")
cat("========================================\n")
cat("  COMPARISON COMPLETE\n")
cat("========================================\n\n")

# Return summary for interactive use
print("Summary dataframe available as 'summary_df'")
print("Individual results available as 'results_list'")
