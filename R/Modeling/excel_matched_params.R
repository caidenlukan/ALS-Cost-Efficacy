# Excel-Matched Parameters for AMX0035 Model
# These parameters are extracted from ICER_IM_Modeling_ALS_082422 copy.xlsm
# Sheet: AMX0035
# Date: 2025-12-15
#
# Use these exact values to match Excel life years calculation (36.103305)

# ============================================================================
# INITIAL POPULATION DISTRIBUTION
# ============================================================================
# Baseline distribution across King's stages at cycle 0
# Excel row 8, columns AA-AE (combined populations)

init_dist_excel <- c(
  K1  = 0.211003,   # Stage 1
  K2  = 0.279775,   # Stage 2
  K3  = 0.251329,   # Stage 3
  K4a = 0.214129,   # Stage 4a
  K4b = 0.043764,   # Stage 4b
  D   = 0.000000    # Death (starts at 0)
)

# Verify it sums to 1.0
stopifnot(abs(sum(init_dist_excel[1:5]) - 1.0) < 0.0001)

# ============================================================================
# BASELINE IV EDARAVONE USAGE
# ============================================================================
# Proportion of AMX patients who also receive IV Edaravone at baseline
# Calculated from Excel: E8/(E8+J8) where E8=AMX+IV, J8=AMX only

b_IVe_excel <- 0.253000

# ============================================================================
# DISCOUNT RATE
# ============================================================================
# Annual discount rate for outcomes
# Excel: o_disc parameter, used in discount formula: 1/(1+o_disc)^(month/12)

discount_rate_excel <- 0.03  # 3% annual

# ============================================================================
# DISCONTINUATION PROBABILITIES
# ============================================================================
# Monthly discontinuation probabilities
# Excel parameters: dc_AMX, dc_oralE
# Note: You'll need to get these from the Excel Inputs sheet

# Placeholders - replace with actual values from Excel
dc_AMX_excel <- NA     # Monthly discontinuation prob for AMX0035
dc_oralE_excel <- NA   # Monthly discontinuation prob for IV/oral Edaravone

# ============================================================================
# HAZARD RATIOS FOR TREATMENT EFFECTS
# ============================================================================
# Excel parameters from Inputs sheet
# You'll need to extract these from the Excel file

# For Edaravone (IV)
hr_oralEprog_excel <- NA          # HR for progression, stages 1-3
hr_oralEprog_4a4b_excel <- NA     # HR for progression, stages 4a-4b
hr_oralEsurv_excel <- NA          # HR for death

# For AMX0035 (on top of Edaravone effects)
rr_AMXprog_excel <- NA            # RR for progression (multiplicative)
hr_AMXsurv_excel <- NA            # HR for death (multiplicative)

# ============================================================================
# HELPER FUNCTION TO CALCULATE INITIAL COMPARTMENT POPULATIONS
# ============================================================================

#' Calculate initial populations for the 4 compartments
#'
#' @param init_dist Initial distribution across health states (K1-K4b)
#' @param b_IVe Baseline IV edaravone usage (proportion)
#' @return List with initial populations for each compartment
calculate_initial_compartments <- function(init_dist, b_IVe) {

  # Compartment 1: AMX ON + IV ON
  comp1 <- init_dist * b_IVe

  # Compartment 2: AMX ON + IV OFF
  comp2 <- init_dist * (1 - b_IVe)

  # Compartment 3: AMX OFF + IV ON (starts at 0)
  comp3 <- init_dist * 0

  # Compartment 4: AMX OFF + IV OFF (starts at 0)
  comp4 <- init_dist * 0

  list(
    comp1 = comp1,
    comp2 = comp2,
    comp3 = comp3,
    comp4 = comp4
  )
}

# ============================================================================
# VERIFICATION
# ============================================================================

# Example usage:
initial_compartments <- calculate_initial_compartments(init_dist_excel, b_IVe_excel)

cat("\n=== EXCEL-MATCHED PARAMETERS ===\n\n")
cat("Initial Distribution:\n")
print(init_dist_excel)
cat("\nSum (should be 1.0):", sum(init_dist_excel[1:5]), "\n")

cat("\nBaseline IV Usage:", b_IVe_excel, "\n")

cat("\nInitial Compartment Populations:\n")
cat("\nCompartment 1 (AMX ON + IV ON):\n")
print(initial_compartments$comp1)
cat("  K1 =", initial_compartments$comp1["K1"], "(Excel E8)\n")

cat("\nCompartment 2 (AMX ON + IV OFF):\n")
print(initial_compartments$comp2)
cat("  K1 =", initial_compartments$comp2["K1"], "(Excel J8)\n")

cat("\nDiscount Rate:", discount_rate_excel, "\n")

cat("\n=== EXPECTED OUTCOMES ===\n")
cat("Target Total LYs: 36.103305\n\n")

# ============================================================================
# USAGE IN YOUR MODEL
# ============================================================================

# Replace your current base_dist with:
# base_dist <- init_dist_excel
#
# Ensure your model uses:
# - b_IVe <- b_IVe_excel
# - discount_rate <- discount_rate_excel
# - Half-cycle correction: AVERAGE(current, next)
# - LY calculation: HCC_population * discount_factor (NO division by 12)
