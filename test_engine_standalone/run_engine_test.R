# Standalone R Script to Test Economic Engine
# This script runs the economic engine without Shiny and returns trace dataframes

# Clear environment
rm(list = ls())

# Load required libraries
library(dplyr)
library(reshape2)

# Source the economic engine
source("../R/Modeling/economic_engine.R")

# ============================================================================
# 1. LOAD STATIC DATA
# ============================================================================

# Load transition probabilities
transition_probabilities <- data.frame(
  From = c(
    rep("K1", 6),
    rep("K2", 5),
    rep("K3", 4),
    rep("K4a", 3),
    rep("K4b", 2),
    rep("D",1)
  ),
  To = c(
    "K1", "K2", "K3", "K4a", "K4b", "D",
    "K2", "K3", "K4a", "K4b", "D",
    "K3", "K4a", "K4b", "D",
    "K4a", "K4b", "D",
    "K4b", "D",
    "D"
  ),
  Probability = c(
    # K1
    1 - (0.1151 + 0.0324 + 0.0084 + 0.0108 + 0.0017),
    0.1151, 0.0324, 0.0084, 0.0108, 0.0017,
    # K2
    1 - (0.1129 + 0.0091 + 0.0229 + 0.006),
    0.1129, 0.0091, 0.0229, 0.006,
    # K3
    1 - (0.0183 + 0.0421 + 0.0176),
    0.0183, 0.0421, 0.0176,
    # K4a
    1 - (0.0421 + 0.0139),
    0.0421, 0.0139,
    # K4b
    1 - 0.0487, 0.0487,
    # D
    1
  )
)

# Load CSV data files
life_table <- read.csv("../ModelInputs/life_table.csv", fileEncoding = "UTF-8-BOM")
utility_df <- read.csv("../ModelInputs/utility_inputs.csv")
cost_df <- read.csv("../ModelInputs/cost_inputs.csv")

# Initial distribution (100% in K1 state)
init_dist <- c(K1 = 1000, K2 = 0, K3 = 0, K4a = 0, K4b = 0, D = 0)

# Clean costs and utilities
perspective <- "P"  # Payer perspective
cost_vectors <- clean_costs(cost_df, perspective = perspective)
util_vectors <- clean_utility(utility_df, perspective = perspective)

# ============================================================================
# 2. DEFINE PARAMETERS
# ============================================================================

# Create a parameter list for testing
create_params <- function(tx_group = "AMX") {

  base_params <- list(
    # Age parameters
    min_age = 56,
    max_age = 100,

    # Treatment group
    tx_group = tx_group,
    control_group = "Control",

    # Discount rate
    discount_rate = 0.03,

    # Life table adjustment
    lifetable_option = TRUE,

    # Drug coverage (if TRUE, only K1-K3 get drugs)
    drug_coverage = FALSE,

    # Hazard Ratios
    hr_tx_progression = 0.8,
    hr_tx_4a_4b = 0.9,
    hr_tx_death = 0.85,

    hr_edarv_progression = 0.85,
    hr_edarv_4a_4b = 0.9,
    hr_edarv_death = 0.88,

    hr_AMX_death = 0.75,  # Additional AMX death HR
    rr_AMX_progression = 0.9,  # AMX progression RR

    hr_control = 1.0,

    # Treatment benefits (mixing parameters)
    tx_benefit_tx = 1.0,
    tx_benefit_AMX = 1.0,
    tx_benefit_edarv = 1.0,
    tx_benefit_control = 0.0,

    # IV/Edarvone usage
    iv_use = 0.5,  # 50% use IV

    # Baseline treatment uptake
    baseline_use_tx = 1.0,
    baseline_use_AMX = 0.6,  # 60% on IV at baseline for AMX group
    baseline_use_edarv = 0.5,
    baseline_use_control = 0.0,

    # Discontinuation probabilities
    p_disc_tx = 0.0,
    p_disc_AMX = 0.05,  # 5% discontinue AMX per cycle
    p_disc_edarv = 0.03,  # 3% discontinue Edarvone/IV per cycle
    p_disc_control = 0.0,

    # Cost and utility vectors
    cost_vectors = cost_vectors,
    util_vectors = util_vectors
  )

  return(base_params)
}

# ============================================================================
# 3. CREATE STATIC DATA STRUCTURE
# ============================================================================

static_data <- list(
  trans_probs = transition_probabilities,
  life_table = life_table,
  init_dist = init_dist,
  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# ============================================================================
# 4. RUN THE MODEL
# ============================================================================

cat("\n========================================\n")
cat("RUNNING ECONOMIC ENGINE - STANDALONE TEST\n")
cat("========================================\n\n")

# Test 1: AMX Group
cat("Test 1: AMX Group\n")
cat("-----------------\n")
params_amx <- create_params(tx_group = "AMX")
results_amx <- run_model_wrapper(
  params = params_amx,
  static_data = static_data,
  use_hcc = TRUE,
  group_option = "AMX"
)

cat("Total Cost: $", format(results_amx$Cost, big.mark = ",", scientific = FALSE), "\n")
cat("Total QALYs:", round(results_amx$QALY, 2), "\n")
cat("Total LYs:", round(results_amx$LY, 2), "\n")
cat("Trace dimensions:", dim(results_amx$trace)[1], "rows x", dim(results_amx$trace)[2], "columns\n")
cat("\n")

# Test 2: Edarvone Group
cat("Test 2: Edarvone Group\n")
cat("----------------------\n")
params_edarv <- create_params(tx_group = "Edarvone")
results_edarv <- run_model_wrapper(
  params = params_edarv,
  static_data = static_data,
  use_hcc = TRUE,
  group_option = "Edarvone"
)

cat("Total Cost: $", format(results_edarv$Cost, big.mark = ",", scientific = FALSE), "\n")
cat("Total QALYs:", round(results_edarv$QALY, 2), "\n")
cat("Total LYs:", round(results_edarv$LY, 2), "\n")
cat("Trace dimensions:", dim(results_edarv$trace)[1], "rows x", dim(results_edarv$trace)[2], "columns\n")
cat("\n")

# Test 3: Control Group
cat("Test 3: Control Group\n")
cat("---------------------\n")
params_control <- create_params(tx_group = "Control")
results_control <- run_model_wrapper(
  params = params_control,
  static_data = static_data,
  use_hcc = TRUE,
  group_option = "Control"
)

cat("Total Cost: $", format(results_control$Cost, big.mark = ",", scientific = FALSE), "\n")
cat("Total QALYs:", round(results_control$QALY, 2), "\n")
cat("Total LYs:", round(results_control$LY, 2), "\n")
cat("Trace dimensions:", dim(results_control$trace)[1], "rows x", dim(results_control$trace)[2], "columns\n")
cat("\n")

# Test 4: Hypothetical Group
cat("Test 4: Hypothetical Treatment\n")
cat("-------------------------------\n")
params_hyp <- create_params(tx_group = "Hypothetical")
results_hyp <- run_model_wrapper(
  params = params_hyp,
  static_data = static_data,
  use_hcc = TRUE,
  group_option = "Hypothetical"
)

cat("Total Cost: $", format(results_hyp$Cost, big.mark = ",", scientific = FALSE), "\n")
cat("Total QALYs:", round(results_hyp$QALY, 2), "\n")
cat("Total LYs:", round(results_hyp$LY, 2), "\n")
cat("Trace dimensions:", dim(results_hyp$trace)[1], "rows x", dim(results_hyp$trace)[2], "columns\n")
cat("\n")

# ============================================================================
# 5. SAVE RESULTS
# ============================================================================

cat("========================================\n")
cat("SAVING RESULTS\n")
cat("========================================\n\n")

# Save trace dataframes
write.csv(results_amx$trace, "trace_AMX.csv", row.names = FALSE)
write.csv(results_edarv$trace, "trace_Edarvone.csv", row.names = FALSE)
write.csv(results_control$trace, "trace_Control.csv", row.names = FALSE)
write.csv(results_hyp$trace, "trace_Hypothetical.csv", row.names = FALSE)

cat("Trace files saved:\n")
cat("  - trace_AMX.csv\n")
cat("  - trace_Edarvone.csv\n")
cat("  - trace_Control.csv\n")
cat("  - trace_Hypothetical.csv\n\n")

# Save summary results
summary_df <- data.frame(
  Group = c("AMX", "Edarvone", "Control", "Hypothetical"),
  Total_Cost = c(results_amx$Cost, results_edarv$Cost, results_control$Cost, results_hyp$Cost),
  Total_QALY = c(results_amx$QALY, results_edarv$QALY, results_control$QALY, results_hyp$QALY),
  Total_LY = c(results_amx$LY, results_edarv$LY, results_control$LY, results_hyp$LY)
)

write.csv(summary_df, "summary_results.csv", row.names = FALSE)
cat("Summary results saved: summary_results.csv\n\n")

# ============================================================================
# 6. PRINT SAMPLE TRACE DATA
# ============================================================================

cat("========================================\n")
cat("SAMPLE TRACE DATA (First 10 rows of AMX)\n")
cat("========================================\n\n")

# Display first 10 rows of AMX trace with key columns
key_cols <- c("Age", "K1_Total", "K2_Total", "K3_Total", "K4a_Total", "K4b_Total",
              "D_Total", "cycle_QALYs", "total_cost")
available_cols <- intersect(key_cols, names(results_amx$trace))
print(head(results_amx$trace[, available_cols], 10))

cat("\n========================================\n")
cat("TEST COMPLETE\n")
cat("========================================\n")
