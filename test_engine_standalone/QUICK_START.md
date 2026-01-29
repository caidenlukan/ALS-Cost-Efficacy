# Quick Start Guide

## Which Script Should I Use?

### 🚀 **minimal_example.R** - Start Here!
**Best for:** First time users, debugging, learning the basics
```r
Rscript minimal_example.R
```
- Runs one AMX scenario
- Shows basic output
- Saves trace to `minimal_trace.csv`
- ~50 lines of code, easy to understand

---

### ⚙️ **simple_test.R** - Most Common Use
**Best for:** Testing different parameters, day-to-day use
```r
Rscript simple_test.R
```
- Edit parameters at top of file
- Run any treatment group
- Detailed output with state-specific results
- Saves trace to `trace_{GROUP}.csv`

**Quick Edit:**
1. Open file
2. Change `TREATMENT_GROUP <- "AMX"` to your choice
3. Modify hazard ratios, discontinuation rates, etc.
4. Run!

---

### 📊 **compare_scenarios.R** - Scenario Analysis
**Best for:** Comparing multiple parameter sets, sensitivity analysis
```r
Rscript compare_scenarios.R
```
- Runs 7 pre-defined scenarios
- Calculates ICERs vs control
- Saves all traces and summary table
- Easy to add more scenarios

---

### 🔬 **run_engine_test.R** - Full Test Suite
**Best for:** Validation, testing all groups at once
```r
Rscript run_engine_test.R
```
- Runs all 4 treatment groups
- Saves all traces
- Creates comparison summary
- Takes ~1-2 minutes

---

## One-Liner Tests

From this directory in R:

```r
# Run minimal example
source("minimal_example.R")

# Run simple test (edit params first)
source("simple_test.R")

# Run scenario comparison
source("compare_scenarios.R")

# Access results
head(results$trace)  # View trace data
results$Cost         # Total cost
results$QALY         # Total QALYs
```

---

## Common Tasks

### Change treatment group
```r
# In simple_test.R, line ~33:
TREATMENT_GROUP <- "AMX"       # or "Edarvone", "Control", "Hypothetical"
```

### Modify treatment effects
```r
# In simple_test.R, lines ~48-53:
HR_AMX_DEATH <- 0.70          # Stronger = lower value
RR_AMX_PROGRESSION <- 0.85    # Stronger = lower value
```

### Change discontinuation
```r
# In simple_test.R, lines ~64-65:
P_DISC_AMX <- 0.10    # 10% per month
P_DISC_EDARV <- 0.05  # 5% per month
```

### Export to Excel
```r
source("simple_test.R")
library(writexl)
write_xlsx(results$trace, "my_results.xlsx")
```

---

## Output Files

| File | Contents |
|------|----------|
| `trace_*.csv` | Full Markov trace with all states and outcomes |
| `minimal_trace.csv` | From minimal_example.R |
| `scenario_comparison_summary.csv` | Summary table from compare_scenarios.R |
| `summary_results.csv` | Summary table from run_engine_test.R |

---

## Understanding Output

### Console Output
```
Total Cost:  $XXX,XXX
Total QALYs: XX.XX
Total LYs:   XX.XX
```

### Trace Columns (CSV)
- `Age`: Current age
- `K1_Total`, `K2_Total`, etc.: Population in each state
- `cycle_QALYs`: QALYs gained this cycle
- `total_cost`: Total costs this cycle
- `drug_cost`, `recurring_cost`, `trans_cost`: Cost breakdown

For AMX group:
- `{State}_OnAMX_OnIV`: On both treatments
- `{State}_OnAMX_OffIV`: Only on AMX
- `{State}_OffAMX_OnIV`: Only on IV/Edarvone
- `{State}_OffAMX_OffIV`: On neither

---

## Troubleshooting

**Error: Cannot find file**
```r
# Make sure you're in the right directory
setwd("path/to/test_engine_standalone")
```

**Want more detail?**
- Look for `print()` statements in console output
- The engine prints debug info including K1 totals

**Results don't match Excel?**
- Check discount rate
- Verify half-cycle correction setting
- Compare transition probabilities
- Check initial distribution

---

## Next Steps

1. Start with `minimal_example.R` to understand the basics
2. Move to `simple_test.R` for real analyses
3. Use `compare_scenarios.R` for sensitivity analysis
4. Read full documentation in `README.md`

---

## Tips

✅ **DO:**
- Test with `minimal_example.R` first
- Save different parameter sets as separate scripts
- Check that total population = initial - deaths
- Validate a few cycles manually

❌ **DON'T:**
- Forget to source model_inputs.R (already done in scripts)
- Use negative hazard ratios
- Set discontinuation > 1.0
- Forget to save your trace!

---

**Need help?** Check `README.md` for detailed documentation.
