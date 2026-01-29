# MINIMAL EXAMPLE - Barebones test of economic engine
# Perfect for debugging and understanding the basics

rm(list = ls())

library(dplyr)
library(reshape2)

# Source files
source("../R/Modeling/economic_engine.R")
source("../R/Modeling/model_inputs.R")

# Load data (handle BOM in CSV)
life_table <- read.csv("../ModelInputs/life_table.csv", fileEncoding = "UTF-8-BOM")
utility_df <- read.csv("../ModelInputs/utility_inputs.csv")
cost_df <- read.csv("../ModelInputs/cost_inputs.csv")

# Starting population: 1000 people in K1
init_dist <- c(K1 = 1000, K2 = 0, K3 = 0, K4a = 0, K4b = 0, D = 0)

# Clean costs and utilities
cost_vectors <- clean_costs(cost_df, perspective = "P")
util_vectors <- clean_utility(utility_df, perspective = "P")

# Minimal parameters for AMX group
params <- list(
  min_age = 56,
  max_age = 100,
  tx_group = "AMX",
  control_group = "Control",
  discount_rate = 0.03,
  lifetable_option = TRUE,
  drug_coverage = FALSE,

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

# Static data
static_data <- list(
  trans_probs = transition_probabilities,
  life_table = life_table,
  init_dist = init_dist,
  cost_vectors = cost_vectors,
  util_vectors = util_vectors
)

# RUN THE MODEL
cat("\nRunning AMX model...\n\n")
results <- run_model_wrapper(
  params = params,
  static_data = static_data,
  use_hcc = TRUE,
  group_option = "AMX"
)

# SHOW RESULTS
cat("=" , rep("=", 50), "\n", sep = "")
cat("RESULTS\n")
cat("=" , rep("=", 50), "\n\n", sep = "")
cat("Total Cost:  $", format(round(results$Cost), big.mark = ","), "\n", sep = "")
cat("Total QALYs: ", round(results$QALY, 2), "\n", sep = "")
cat("Total LYs:   ", round(results$LY, 2), "\n\n", sep = "")

# SHOW FIRST 5 CYCLES
cat("First 5 cycles of trace:\n")
print(results$trace[1:5, c("Age", "K1_Total", "K2_Total", "K3_Total", "D_Total", "cycle_QALYs", "total_cost")])

# SAVE
write.csv(results$trace, "minimal_trace.csv", row.names = FALSE)
cat("\nTrace saved to: minimal_trace.csv\n")
