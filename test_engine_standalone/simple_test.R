# Simple Standalone Test for Economic Engine
# Easy-to-modify parameters for quick testing

# Clear environment
rm(list = ls())

# Load libraries
library(dplyr)
library(reshape2)

# Source the economic engine
source("../R/Modeling/economic_engine.R")
source("../R/Modeling/model_inputs.R")

# ============================================================================
# LOAD DATA
# ============================================================================

life_table <- read.csv("../ModelInputs/life_table.csv", fileEncoding = "UTF-8-BOM")
utility_df <- read.csv("../ModelInputs/utility_inputs.csv")
cost_df <- read.csv("../ModelInputs/cost_inputs.csv")

# Initial distribution
init_dist <- c(K1 = 1000, K2 = 0, K3 = 0, K4a = 0, K4b = 0, D = 0)

# Clean costs and utilities (Payer perspective)
cost_vectors <- clean_costs(cost_df, perspective = "P")
util_vectors <- clean_utility(utility_df, perspective = "P")

# ============================================================================
# MODIFY THESE PARAMETERS AS NEEDED
# ============================================================================

# Choose treatment group: "AMX", "Edarvone", "Control", or "Hypothetical"
TREATMENT_GROUP <- "AMX"

# Age range
MIN_AGE <- 60
MAX_AGE <- 85

# Discount rate
DISCOUNT_RATE <- 0.0

# Hazard Ratios
HR_EDARV_PROGRESSION <- 0.85  # Edarvone effect on progression
HR_EDARV_4A_4B <- 0.9         # Edarvone effect on K4a->K4b
HR_EDARV_DEATH <- 0.88        # Edarvone effect on death

HR_AMX_DEATH <- 0.75          # Additional AMX death effect
RR_AMX_PROGRESSION <- 0.9     # AMX progression effect

# Treatment mixing parameters (0-1, where 1 = full treatment effect)
TX_BENEFIT_AMX <- 1.0
TX_BENEFIT_EDARV <- 1.0

# IV Usage (proportion using IV at any given time)
IV_USE <- 0.5  # 50% of patients use IV

# Baseline uptake (proportion on treatment at start)
BASELINE_USE_AMX <- 0.6  # 60% on IV at baseline for AMX

# Discontinuation rates (per cycle)
P_DISC_AMX <- 0.05     # 5% discontinue AMX per month
P_DISC_EDARV <- 0.03   # 3% discontinue IV/Edarvone per month

# Coverage setting (TRUE = only stages 1-3 get drugs)
DRUG_COVERAGE <- FALSE

# Life table adjustment (TRUE = adjust death rates to match life table)
USE_LIFE_TABLE <- TRUE

# Half-cycle correction
USE_HCC <- TRUE

# ============================================================================
# BUILD PARAMETER LIST
# ============================================================================

params <- list(
  min_age = MIN_AGE,
  max_age = MAX_AGE,
  tx_group = TREATMENT_GROUP,
  control_group = "Control",
  discount_rate = DISCOUNT_RATE,
  lifetable_option = USE_LIFE_TABLE,
  drug_coverage = DRUG_COVERAGE,

  # Hazard ratios
  hr_tx_progression = 0.8,
  hr_tx_4a_4b = 0.9,
  hr_tx_death = 0.85,
  hr_edarv_progression = HR_EDARV_PROGRESSION,
  hr_edarv_4a_4b = HR_EDARV_4A_4B,
  hr_edarv_death = HR_EDARV_DEATH,
  hr_AMX_death = HR_AMX_DEATH,
  rr_AMX_progression = RR_AMX_PROGRESSION,
  hr_control = 1.0,

  # Treatment benefits
  tx_benefit_tx = 1.0,
  tx_benefit_AMX = TX_BENEFIT_AMX,
  tx_benefit_edarv = TX_BENEFIT_EDARV,
  tx_benefit_control = 0.0,

  # IV usage
  iv_use = IV_USE,

  # Baseline uptake
  baseline_use_tx = 1.0,
  baseline_use_AMX = BASELINE_USE_AMX,
  baseline_use_edarv = 0.5,
  baseline_use_control = 0.0,

  # Discontinuation
  p_disc_tx = 0.0,
  p_disc_AMX = P_DISC_AMX,
  p_disc_edarv = P_DISC_EDARV,
  p_disc_control = 0.0,

  # Costs and utilities
  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# Static data
static_data <- list(
  trans_probs = transition_probabilities,
  life_table = life_table,
  init_dist = init_dist,
  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# ============================================================================
# RUN MODEL
# ============================================================================

cat("\n")
cat("============================================\n")
cat("  ECONOMIC ENGINE STANDALONE TEST\n")
cat("============================================\n\n")
cat("Treatment Group:", TREATMENT_GROUP, "\n")
cat("Age Range:", MIN_AGE, "-", MAX_AGE, "\n")
cat("Discount Rate:", DISCOUNT_RATE, "\n")
cat("Half-Cycle Correction:", USE_HCC, "\n\n")

cat("Running model...\n\n")

results <- run_model_wrapper(
  params = params,
  static_data = static_data,
  use_hcc = USE_HCC,
  group_option = TREATMENT_GROUP
)

# ============================================================================
# DISPLAY RESULTS
# ============================================================================

cat("============================================\n")
cat("  RESULTS\n")
cat("============================================\n\n")

cat("Total Cost:  $", format(round(results$Cost), big.mark = ","), "\n", sep = "")
cat("Total QALYs: ", round(results$QALY, 2), "\n", sep = "")
cat("Total LYs:   ", round(results$LY, 2), "\n\n", sep = "")

# State-specific results if available
cat("State-Specific Results:\n")
cat("-----------------------\n")
states <- c("K1", "K2", "K3", "K4a", "K4b")
for (state in states) {
  qaly_key <- paste0("QALY_", state)
  ly_key <- paste0("LY_", state)
  cost_key <- paste0("Rec_Cost_", state)

  if (qaly_key %in% names(results)) {
    cat(sprintf("%4s: QALYs = %6.2f, LYs = %6.2f, Cost = $%s\n",
                state,
                round(results[[qaly_key]], 2),
                round(results[[ly_key]], 2),
                format(round(results[[cost_key]]), big.mark = ",")))
  }
}

cat("\n")

# ============================================================================
# SAVE TRACE
# ============================================================================

output_file <- paste0("trace_", TREATMENT_GROUP, ".csv")
write.csv(results$trace, output_file, row.names = FALSE)

cat("Trace saved to:", output_file, "\n")
cat("Trace dimensions:", nrow(results$trace), "rows x", ncol(results$trace), "columns\n\n")

# ============================================================================
# PREVIEW TRACE
# ============================================================================

cat("============================================\n")
cat("  TRACE PREVIEW (First 10 Cycles)\n")
cat("============================================\n\n")

# Select key columns for preview
key_cols <- c("Age", "K1_Total", "K2_Total", "K3_Total", "K4a_Total",
              "K4b_Total", "D_Total", "cycle_QALYs", "total_cost")
available_cols <- intersect(key_cols, names(results$trace))

print(head(results$trace[, available_cols], 10))

cat("\n")
cat("============================================\n")
cat("  TEST COMPLETE\n")
cat("============================================\n\n")

# Store results in global environment for interactive exploration
cat("Results stored in 'results' variable\n")
cat("Trace available as 'results$trace'\n")
cat("Access specific columns like: results$trace$K1_Total\n\n")
