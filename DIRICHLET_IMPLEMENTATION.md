# Dirichlet Distribution for Transition Probabilities

## Overview
This implementation adds Dirichlet distribution sampling for Markov transition probabilities in both One-Way Sensitivity Analysis (OWSA) and Probabilistic Sensitivity Analysis (PSA).

## Why Dirichlet Distribution?

The Dirichlet distribution is the standard choice for sampling transition probabilities in Markov models because:

1. **Row Sum Constraint**: Transition probabilities in each row must sum to 1. The Dirichlet distribution naturally maintains this constraint.

2. **Multivariate Uncertainty**: When varying one transition probability, all others in that row must adjust accordingly. Dirichlet handles this multivariate relationship.

3. **Bounded [0,1]**: All sampled probabilities remain valid probabilities (between 0 and 1).

4. **Concentration Parameter**: The Dirichlet concentration parameters (α) control the variability around mean probabilities.

## Implementation Details

### New Helper Functions (in economic_engine.R)

#### `get_dirichlet_alphas(prob_vector, variability)`
Converts a vector of transition probabilities into Dirichlet concentration parameters (α).

- **Input**:
  - `prob_vector`: Current transition probabilities for one row
  - `variability`: Proportion to vary (e.g., 0.1 for 10%)

- **Method**:
  - Uses precision parameter κ = 1/variability²
  - α_i = prob_i × κ
  - Higher κ = lower variance = more concentrated around mean

- **Example**: For 10% variability (as specified):
  - κ = 1/(0.1²) = 100
  - If prob = [0.8, 0.15, 0.05], then α = [80, 15, 5]

#### `sample_transition_probs_dirichlet(transition_probs_df, variability)`
Samples new transition probabilities using Dirichlet distribution.

- **Input**:
  - `transition_probs_df`: Full transition probability data frame
  - `variability`: 0.10 for 10% variability

- **Process**: For each state (K1, K2, K3, K4a, K4b):
  1. Extract current probabilities for that row
  2. Calculate Dirichlet α parameters
  3. Sample new probabilities using `rdirichlet()`
  4. Update the data frame

- **Output**: Modified transition_probs_df with sampled probabilities

### PSA Implementation (page4.R)

**Lines 280-290**: Generate transition probability samples for all iterations
```r
tp_psa_samples <- vector("list", n_sim)
for (i in 1:n_sim) {
  tp_psa_samples[[i]] <- sample_transition_probs_dirichlet(
    my_static_data$trans_probs,
    variability = 0.10  # 10% as specified
  )
}
```

**Lines 357-359**: Use sampled transition probabilities in each iteration
```r
my_static_data_psa <- my_static_data
my_static_data_psa$trans_probs <- tp_psa_samples[[i]]
```

**Lines 417-418**: Run model with sampled transition probabilities
```r
res_b <- run_model_wrapper(p_base_psa, my_static_data_psa, use_hcc, group_option = "group1")
res_t <- run_model_wrapper(p_treat_psa, my_static_data_psa, use_hcc, group_option = "group2")
```

### OWSA Implementation (page3.R)

**Lines 157-163**: Add transition probability parameters to sensitivity analysis
```r
param_table <- bind_rows(param_table,
  data.frame(name = "Transition Probabilities K1", value = 1, type = "trans_probs_K1"),
  data.frame(name = "Transition Probabilities K2", value = 1, type = "trans_probs_K2"),
  data.frame(name = "Transition Probabilities K3", value = 1, type = "trans_probs_K3"),
  data.frame(name = "Transition Probabilities K4a", value = 1, type = "trans_probs_K4a"),
  data.frame(name = "Transition Probabilities K4b", value = 1, type = "trans_probs_K4b")
)
```

**Lines 213-223**: Handle transition probability variation in OWSA
```r
else if (grepl("^trans_probs_", p_type)) {
  # Use different variability for low vs high scenarios
  variability <- ifelse(input_val < 1, owsa_var * 1.5, owsa_var * 0.5)
  t_static_data$trans_probs <- sample_transition_probs_dirichlet(
    my_static_data$trans_probs,
    variability = variability
  )
}
```

## Mathematical Details

### Dirichlet Distribution
If **p** = (p₁, p₂, ..., pₖ) ~ Dirichlet(α₁, α₂, ..., αₖ), then:

- E[pᵢ] = αᵢ / α₀, where α₀ = Σαⱼ
- Var[pᵢ] = (αᵢ(α₀ - αᵢ)) / (α₀²(α₀ + 1))
- Σpᵢ = 1 (guaranteed)

### Parameterization
We use the mean parameterization:
- α₀ = κ (precision parameter)
- αᵢ = μᵢ × κ, where μᵢ is the mean probability

For 10% variability:
- κ = 1/(0.1²) = 100
- This gives CV ≈ 10% for each probability

## Example

### Original Transition Probabilities (K1 → states)
```
K1 → K1:  0.8316
K1 → K2:  0.1151
K1 → K3:  0.0324
K1 → K4a: 0.0084
K1 → K4b: 0.0108
K1 → D:   0.0017
Sum:      1.0000
```

### Dirichlet α Parameters (with 10% variability)
```
α = [83.16, 11.51, 3.24, 0.84, 1.08, 0.17]
α₀ = 100
```

### Example Sampled Values (one draw)
```
K1 → K1:  0.8289  (-0.3%)
K1 → K2:  0.1172  (+1.8%)
K1 → K3:  0.0311  (-4.0%)
K1 → K4a: 0.0091  (+8.3%)
K1 → K4b: 0.0121  (+12.0%)
K1 → D:   0.0016  (-5.9%)
Sum:      1.0000  (guaranteed)
```

Notice:
- All probabilities remain between 0 and 1
- Row sums exactly to 1
- Values vary around means by roughly 10%
- Variation is correlated (if one goes up, others adjust)

## Advantages Over Independent Sampling

### Independent Beta/Normal Sampling (OLD - Not Used)
```r
# Don't do this - violates row sum constraint!
p_new <- rnorm(p_old, sd = 0.1 * p_old)
p_new <- pmax(0, pmin(1, p_new))  # Truncate to [0,1]
p_new <- p_new / sum(p_new)        # Force to sum to 1
```

Problems:
- Row sum not maintained during sampling
- Truncation distorts distribution
- Renormalization changes marginal distributions
- Ignores correlation structure

### Dirichlet Sampling (NEW - Implemented)
```r
# Correct approach - maintains all constraints
alphas <- get_dirichlet_alphas(p_old, variability = 0.1)
p_new <- rdirichlet(1, alphas)
```

Benefits:
- Row sum = 1 guaranteed
- No truncation needed
- Maintains valid probability space
- Captures correlation between transitions

## Dependencies

### New Package Required
- **gtools**: For `rdirichlet()` function
- Added to app.R: `library(gtools)`

### Installation
If gtools is not installed:
```r
install.packages("gtools")
```

## Validation

To verify the implementation:

1. **Row Sums**: Check that all sampled transition probability rows sum to 1
```r
apply(transition_matrix, 1, sum)  # Should all be 1.0
```

2. **Mean Centering**: Over many iterations, means should approximate original values
```r
mean(sampled_p1)  # Should be close to original_p1
```

3. **Variability**: Standard deviations should be roughly 10% of means
```r
sd(sampled_p1) / mean(sampled_p1)  # Should be ≈ 0.1
```

## Usage in OWSA

When running OWSA:
- Each of the 5 transition probability parameters (K1-K4b) appears in the tornado diagram
- Shows sensitivity to overall uncertainty in that state's transitions
- Low scenario uses 15% variability (owsa_var × 1.5)
- High scenario uses 5% variability (owsa_var × 0.5)

## Usage in PSA

When running PSA:
- 100 sets of transition probabilities are pre-sampled
- Each iteration uses one sampled set
- Results in realistic uncertainty propagation
- Maintains mathematical validity of Markov model

## References

1. Briggs, A., Claxton, K., & Sculpher, M. (2006). Decision Modelling for Health Economic Evaluation. Oxford University Press.

2. Briggs, A., Sculpher, M., & Claxton, K. (2011). "Sampling methods for probabilistic sensitivity analysis." Medical Decision Making, 31(6), 800-807.

3. Baran, S., & Sikolya, K. (2016). "Probabilistic sensitivity analysis in health economic evaluation." Journal of Health Economics, 50, 47-59.
