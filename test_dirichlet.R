# Test script for Dirichlet distribution implementation
# Run this to verify the functions work correctly

library(gtools)
library(dplyr)

# Source the functions
source("R/Modeling/model_inputs.R")
source("R/Modeling/economic_engine.R")

# Test 1: Get Dirichlet alphas
cat("\n=== Test 1: Get Dirichlet Alphas ===\n")
test_probs <- c(0.8316, 0.1151, 0.0324, 0.0084, 0.0108, 0.0017)
alphas <- get_dirichlet_alphas(test_probs, variability = 0.1)
cat("Original probabilities:", test_probs, "\n")
cat("Sum:", sum(test_probs), "\n")
cat("Dirichlet alphas:", alphas, "\n")
cat("Sum of alphas:", sum(alphas), "\n")

# Test 2: Sample from Dirichlet
cat("\n=== Test 2: Sample from Dirichlet ===\n")
n_samples <- 1000
samples <- matrix(NA, nrow = n_samples, ncol = length(test_probs))

for (i in 1:n_samples) {
  samples[i, ] <- rdirichlet(1, alphas)
}

cat("Original means:", test_probs, "\n")
cat("Sampled means: ", colMeans(samples), "\n")
cat("Sampled SDs:   ", apply(samples, 2, sd), "\n")
cat("CVs (SD/mean): ", apply(samples, 2, sd) / colMeans(samples), "\n")
cat("\nAll row sums = 1? ", all(abs(rowSums(samples) - 1) < 1e-10), "\n")

# Test 3: Sample transition probabilities
cat("\n=== Test 3: Sample Transition Probabilities ===\n")
tp_original <- transition_probabilities
cat("Original transition probabilities (first 6 rows):\n")
print(head(tp_original))

# Sample new probabilities
tp_sampled <- sample_transition_probs_dirichlet(tp_original, variability = 0.1)
cat("\nSampled transition probabilities (first 6 rows):\n")
print(head(tp_sampled))

# Check row sums for each state
cat("\n=== Row Sum Validation ===\n")
states <- unique(tp_sampled$From)
for (state in states) {
  state_rows <- which(tp_sampled$From == state)
  row_sum <- sum(tp_sampled$Probability[state_rows])
  cat(state, "row sum:", row_sum, "\n")
}

# Test 4: Multiple samples to check variability
cat("\n=== Test 4: Multiple Samples Variability ===\n")
n_sim <- 100
k1_to_k2_samples <- numeric(n_sim)

for (i in 1:n_sim) {
  tp_temp <- sample_transition_probs_dirichlet(tp_original, variability = 0.1)
  k1_to_k2_samples[i] <- tp_temp$Probability[tp_temp$From == "K1" & tp_temp$To == "K2"]
}

original_k1_to_k2 <- tp_original$Probability[tp_original$From == "K1" & tp_original$To == "K2"]
cat("K1 → K2 transition probability:\n")
cat("  Original:     ", original_k1_to_k2, "\n")
cat("  Sampled mean: ", mean(k1_to_k2_samples), "\n")
cat("  Sampled SD:   ", sd(k1_to_k2_samples), "\n")
cat("  CV:           ", sd(k1_to_k2_samples) / mean(k1_to_k2_samples), "\n")

cat("\n=== All Tests Complete ===\n")
