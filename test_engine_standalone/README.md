# Economic Engine Standalone Testing

This directory contains scripts to test the economic engine in pure R without using Shiny. You can directly run the model and get trace dataframes as output.

## Files

### 1. `simple_test.R` - Quick Single Test
**Recommended for most users**

Easy-to-use script with all parameters at the top. Modify the parameters and run to get results.

**How to use:**
1. Open `simple_test.R`
2. Modify parameters in the "MODIFY THESE PARAMETERS" section:
   - `TREATMENT_GROUP`: Choose "AMX", "Edarvone", "Control", or "Hypothetical"
   - `MIN_AGE`, `MAX_AGE`: Age range for simulation
   - `HR_*` and `RR_*`: Hazard ratios and relative risks
   - `P_DISC_*`: Discontinuation probabilities
   - And more...
3. Run the script in RStudio or from command line: `Rscript simple_test.R`
4. View results in console and trace CSV file

**Output:**
- Console summary of costs, QALYs, and LYs
- CSV file: `trace_[TREATMENT_GROUP].csv` with full trace data
- `results` object in R environment for interactive exploration

### 2. `run_engine_test.R` - Comprehensive Test Suite
**For comparing multiple scenarios**

Runs all four treatment groups (AMX, Edarvone, Control, Hypothetical) and saves all traces.

**How to use:**
1. Run the script: `Rscript run_engine_test.R`
2. Wait for all four scenarios to complete
3. Review summary and individual trace files

**Output:**
- `trace_AMX.csv` - AMX group trace
- `trace_Edarvone.csv` - Edarvone group trace
- `trace_Control.csv` - Control group trace
- `trace_Hypothetical.csv` - Hypothetical treatment trace
- `summary_results.csv` - Summary comparison table

## Quick Start

From this directory in R:
```r
# Run simple test
source("simple_test.R")

# Access the trace dataframe
head(results$trace)

# View specific columns
results$trace$K1_Total
results$trace$cycle_QALYs
results$trace$total_cost

# Plot something
plot(results$trace$Age, results$trace$K1_Total, type = "l",
     xlab = "Age", ylab = "Population in K1",
     main = "K1 State Over Time")
```

## Understanding the Trace Dataframe

The trace dataframe contains columns for each health state and various outcomes:

### Age and Discounting
- `Age`: Current age in the cycle
- `Discount`: Discount factor for the cycle

### State Populations
For each state (K1, K2, K3, K4a, K4b, D):
- `{State}_OnTx`: Population on treatment
- `{State}_OffTx`: Population off treatment
- `{State}_Total`: Total population in state

For AMX group only:
- `{State}_OnAMX_OnIV`: On both AMX and IV
- `{State}_OnAMX_OffIV`: On AMX, off IV
- `{State}_OffAMX_OnIV`: Off AMX, on IV
- `{State}_OffAMX_OffIV`: Off both
- `{State}_OnIV_Total`: Total on IV (for costing)

### Outcomes per Cycle
- `QALY_{State}`: QALYs accrued in each state
- `cycle_QALYs`: Total QALYs for the cycle
- `LY_{State}`: Life years in each state
- `cycle_LYs`: Total life years for the cycle
- `Rec_Cost_{State}`: Recurring costs by state
- `recurring_cost`: Total recurring costs
- `trans_cost`: Transitional costs (e.g., hospitalization)
- `drug_cost`: Drug costs (AMX, Edarvone, Riluzole)
- `total_cost`: Sum of all costs

## Common Modifications

### Change Treatment Effect
```r
# In simple_test.R, modify:
HR_AMX_DEATH <- 0.70  # Stronger death effect
RR_AMX_PROGRESSION <- 0.85  # Stronger progression effect
```

### Change Discontinuation Rates
```r
P_DISC_AMX <- 0.10  # 10% discontinue AMX per month
P_DISC_EDARV <- 0.05  # 5% discontinue IV per month
```

### Change Initial Population Distribution
```r
# In the script, modify:
init_dist <- c(K1 = 500, K2 = 300, K3 = 200, K4a = 0, K4b = 0, D = 0)
```

### Run Different Age Ranges
```r
MIN_AGE <- 50
MAX_AGE <- 90
```

## Exporting Results for Analysis

```r
# After running simple_test.R

# Export to Excel-friendly format
library(writexl)
write_xlsx(list(
  Summary = summary_df,
  Trace = results$trace
), "economic_model_results.xlsx")

# Create visualizations
library(ggplot2)

# Plot state populations over time
trace_long <- results$trace %>%
  select(Age, K1_Total, K2_Total, K3_Total, K4a_Total, K4b_Total) %>%
  pivot_longer(-Age, names_to = "State", values_to = "Population")

ggplot(trace_long, aes(x = Age, y = Population, color = State)) +
  geom_line() +
  theme_minimal() +
  labs(title = "Disease State Progression Over Time")

# Plot cumulative costs and QALYs
results$trace$cumulative_cost <- cumsum(results$trace$total_cost)
results$trace$cumulative_qaly <- cumsum(results$trace$cycle_QALYs)

plot(results$trace$Age, results$trace$cumulative_cost / 1000,
     type = "l", col = "blue",
     xlab = "Age", ylab = "Cumulative Cost ($1000s)",
     main = "Cumulative Costs Over Time")
```

## Troubleshooting

### Error: Cannot find file
Make sure you're running from the `test_engine_standalone` directory, or adjust relative paths.

### Debug mode
To see detailed output from the engine, look for print statements in the console. The engine prints:
- Group option
- Sum of K1_Total
- Sum of K1_OnTx
- Full trace preview

### Validate against Excel
Compare key outputs:
1. Total population should equal initial population (minus deaths)
2. Check that state transitions match expected probabilities
3. Verify costs against manual calculations for a few cycles

## Notes

- All simulations use monthly cycles
- Half-cycle correction is applied by default (USE_HCC = TRUE)
- Life table adjustment is enabled by default (USE_LIFE_TABLE = TRUE)
- Costs are already monthly, no conversion needed
- Discount factor accounts for monthly cycles: 1/(1+r)^(month/12)

## Contact

For questions about the economic engine, refer to:
- Main app: `../app.R`
- Engine code: `../R/Modeling/economic_engine.R`
- Model inputs: `../R/Modeling/model_inputs.R`
