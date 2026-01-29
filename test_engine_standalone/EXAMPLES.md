# Usage Examples

## Example 1: Run a Single Scenario (Simplest)

```r
# From the test_engine_standalone directory
Rscript minimal_example.R
```

**Output:**
- Console summary with total cost, QALYs, and LYs
- `minimal_trace.csv` with full trace data

**Result:** Testing AMX treatment with default parameters
- Total Cost: $288,677,705
- Total QALYs: 15,987.44
- Total LYs: 40,285.74

---

## Example 2: Test AMX with Custom Parameters

Edit `simple_test.R`:

```r
# Line 27
TREATMENT_GROUP <- "AMX"

# Lines 48-53 - Stronger treatment effect
HR_AMX_DEATH <- 0.70          # (default 0.75)
RR_AMX_PROGRESSION <- 0.85    # (default 0.90)

# Lines 64-65 - Lower discontinuation
P_DISC_AMX <- 0.02    # 2% instead of 5%
P_DISC_EDARV <- 0.01  # 1% instead of 3%
```

Then run:
```r
Rscript simple_test.R
```

**Output:** `trace_AMX.csv` with updated results

---

## Example 3: Compare AMX vs Control

### Step 1: Run AMX
```r
# In simple_test.R, set:
TREATMENT_GROUP <- "AMX"
Rscript simple_test.R
# Saves: trace_AMX.csv
```

### Step 2: Run Control
```r
# In simple_test.R, set:
TREATMENT_GROUP <- "Control"
Rscript simple_test.R
# Saves: trace_Control.csv
```

### Step 3: Compare in R
```r
amx <- read.csv("trace_AMX.csv")
control <- read.csv("trace_Control.csv")

# Total outcomes
sum(amx$total_cost)     # AMX cost
sum(control$total_cost) # Control cost
sum(amx$cycle_QALYs)    # AMX QALYs
sum(control$cycle_QALYs) # Control QALYs

# Calculate ICER
incremental_cost <- sum(amx$total_cost) - sum(control$total_cost)
incremental_qaly <- sum(amx$cycle_QALYs) - sum(control$cycle_QALYs)
icer <- incremental_cost / incremental_qaly
print(icer)
```

---

## Example 4: Run All Treatment Groups

```r
Rscript run_engine_test.R
```

**Output:**
- `trace_AMX.csv`
- `trace_Edarvone.csv`
- `trace_Control.csv`
- `trace_Hypothetical.csv`
- `summary_results.csv` (comparison table)

**Summary table includes:**
- Total costs for each group
- Total QALYs for each group
- Total life years for each group

---

## Example 5: Sensitivity Analysis

```r
Rscript compare_scenarios.R
```

**Runs 7 scenarios:**
1. Base Case AMX
2. AMX - Strong Effect (HR_death=0.65, RR_prog=0.80)
3. AMX - Weak Effect (HR_death=0.85, RR_prog=0.95)
4. AMX - High Discontinuation (10% AMX, 8% IV)
5. AMX - Low IV Use (20% usage)
6. Edarvone Base
7. Control

**Output:**
- `scenario_comparison_summary.csv` with ICER calculations
- Individual trace files for each scenario

**Example summary output:**
```
Scenario                  Total_Cost    Total_QALY  ICER
1. Base Case AMX         $288,677,705  15987.44    $45,000/QALY
2. AMX - Strong Effect   $275,000,000  16200.00    $35,000/QALY
3. AMX - Weak Effect     $290,000,000  15800.00    $60,000/QALY
...
```

---

## Example 6: Interactive Analysis in R

```r
# Start R session
cd test_engine_standalone
R

# Load and run
source("simple_test.R")

# Now 'results' is available
names(results)  # See what's available
# [1] "Cost" "QALY" "LY" "trace" "QALY_K1" "LY_K1" ...

# Access results
results$Cost
results$QALY
results$LY

# Analyze trace
head(results$trace)
summary(results$trace$K1_Total)

# Plot state progression
plot(results$trace$Age, results$trace$K1_Total,
     type = "l", col = "blue",
     xlab = "Age", ylab = "Population",
     main = "K1 State Over Time")

lines(results$trace$Age, results$trace$K2_Total, col = "red")
lines(results$trace$Age, results$trace$K3_Total, col = "green")

legend("topright", legend = c("K1", "K2", "K3"),
       col = c("blue", "red", "green"), lty = 1)

# Cumulative costs over time
results$trace$cumulative_cost <- cumsum(results$trace$total_cost)
plot(results$trace$Age, results$trace$cumulative_cost / 1e6,
     type = "l", xlab = "Age", ylab = "Cumulative Cost ($M)",
     main = "Cumulative Costs Over Time")
```

---

## Example 7: Export for Excel

```r
# After running simple_test.R
library(writexl)

# Create summary
summary_data <- data.frame(
  Metric = c("Total Cost", "Total QALYs", "Total LYs"),
  Value = c(results$Cost, results$QALY, results$LY)
)

# Export both summary and full trace
write_xlsx(list(
  Summary = summary_data,
  Trace = results$trace
), "AMX_results.xlsx")
```

---

## Example 8: Custom Parameter Sweep

Create a new file `parameter_sweep.R`:

```r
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

# Test different AMX death HRs
hr_values <- seq(0.65, 0.85, by = 0.05)
results_list <- list()

for (hr in hr_values) {
  params <- list(
    min_age = 56, max_age = 100, tx_group = "AMX",
    control_group = "Control", discount_rate = 0.03,
    lifetable_option = TRUE, drug_coverage = FALSE,
    hr_tx_progression = 0.8, hr_tx_4a_4b = 0.9, hr_tx_death = 0.85,
    hr_edarv_progression = 0.85, hr_edarv_4a_4b = 0.9, hr_edarv_death = 0.88,
    hr_AMX_death = hr,  # VARY THIS
    rr_AMX_progression = 0.9, hr_control = 1.0,
    tx_benefit_tx = 1.0, tx_benefit_AMX = 1.0,
    tx_benefit_edarv = 1.0, tx_benefit_control = 0.0,
    iv_use = 0.5, baseline_use_tx = 1.0, baseline_use_AMX = 0.6,
    baseline_use_edarv = 0.5, baseline_use_control = 0.0,
    p_disc_tx = 0.0, p_disc_AMX = 0.05, p_disc_edarv = 0.03,
    p_disc_control = 0.0, cost_vectors = cost_vectors,
    util_vectors = util_vectors
  )

  result <- run_model_wrapper(params, static_data, use_hcc = TRUE, group_option = "AMX")

  results_list[[as.character(hr)]] <- data.frame(
    HR_AMX_Death = hr,
    Total_Cost = result$Cost,
    Total_QALY = result$QALY,
    Total_LY = result$LY
  )

  cat(sprintf("HR = %.2f: Cost = $%s, QALYs = %.2f\n",
              hr, format(round(result$Cost), big.mark = ","), result$QALY))
}

# Combine results
sweep_results <- do.call(rbind, results_list)
write.csv(sweep_results, "parameter_sweep_results.csv", row.names = FALSE)
```

Run with:
```r
Rscript parameter_sweep.R
```

---

## Example 9: Verify Against Excel

```r
# Run base case
source("simple_test.R")

# Check key metrics manually
# Excel: Cell X123 shows total K1 population over all cycles
sum(results$trace$K1_Total)

# Excel: Cell Y456 shows total costs
sum(results$trace$total_cost)

# Excel: Cell Z789 shows total QALYs
sum(results$trace$cycle_QALYs)

# Check specific cycle (e.g., cycle 10)
results$trace[10, c("Age", "K1_Total", "K2_Total", "total_cost", "cycle_QALYs")]
```

---

## Example 10: Batch Processing

Create `batch_run.sh`:

```bash
#!/bin/bash

# Run all scenarios
echo "Running AMX..."
Rscript simple_test.R

# Modify parameters programmatically
sed -i '' 's/TREATMENT_GROUP <- "AMX"/TREATMENT_GROUP <- "Edarvone"/' simple_test.R
echo "Running Edarvone..."
Rscript simple_test.R

# Reset
sed -i '' 's/TREATMENT_GROUP <- "Edarvone"/TREATMENT_GROUP <- "AMX"/' simple_test.R

echo "All runs complete!"
```

Make executable and run:
```bash
chmod +x batch_run.sh
./batch_run.sh
```

---

## Tips for All Examples

1. **Always check your working directory:**
   ```r
   getwd()  # Should be .../test_engine_standalone
   ```

2. **Verify data loaded correctly:**
   ```r
   head(life_table)
   nrow(life_table)
   ```

3. **Check trace dimensions:**
   ```r
   dim(results$trace)  # Should be [n_cycles x n_columns]
   ```

4. **Validate totals:**
   ```r
   # Total population should equal initial (minus deaths)
   rowSums(results$trace[, c("K1_Total", "K2_Total", "K3_Total",
                              "K4a_Total", "K4b_Total", "D_Total")])
   ```

5. **Save your parameters:**
   - Copy `simple_test.R` to `my_scenario.R` with your specific parameters
   - Document what changed and why
