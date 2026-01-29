library(dplyr)
library(reshape2)

# Helper: Get Gamma parameters (shape & scale) from Mean and SE
get_gamma_params <- function(mu, se) {
  shape <- (mu / se)^2
  scale <- (se^2) / mu
  return(list(shape = shape, scale = scale))
}

# Helper: Get Beta parameters (alpha & beta) from Mean and SE
get_beta_params <- function(mu, se) {
  if (mu <= 0 || mu >= 1) stop("Mean must be between 0 and 1 for Beta distribution")
  var <- se^2
  if (var >= mu * (1 - mu)) stop("Variance is too high for Beta distribution")
  v <- (mu * (1 - mu) / var) - 1
  alpha <- mu * v
  beta  <- (1 - mu) * v
  return(list(alpha = alpha, beta = beta))
}

# Helper: Get Dirichlet alpha parameters from transition probability vector
# variability: proportion to vary each probability (e.g., 0.1 for 10%)
get_dirichlet_alphas <- function(prob_vector, variability = 0.1) {
  # Convert probabilities to Dirichlet concentration parameters
  # Using method of moments: alpha_i = mean_i * precision
  # Higher precision = lower variance
  # We'll set precision based on desired variability

  # Ensure probabilities sum to 1
  prob_vector <- prob_vector / sum(prob_vector)

  # Calculate precision (kappa) from desired coefficient of variation
  # Lower variability -> higher precision -> more concentrated around mean
  # For 10% variability, use precision that gives CV ≈ 0.1
  kappa <- 1 / (variability^2)

  # Alpha parameters are mean * precision
  alphas <- prob_vector * kappa

  # Ensure minimum alpha of 0.01 to avoid numerical issues
  alphas <- pmax(alphas, 0.01)

  return(alphas)
}

# Helper: Sample transition probabilities using Dirichlet distribution
# Returns a new transition probability data frame with sampled values
sample_transition_probs_dirichlet <- function(transition_probs_df, variability = 0.1) {
  library(gtools) # For rdirichlet function

  tp_new <- transition_probs_df
  states <- unique(tp_new$From)

  # Sample each row of the transition matrix independently
  for (state in states) {
    # Get all transitions from this state
    state_rows <- which(tp_new$From == state)

    if (length(state_rows) > 0) {
      # Get current probabilities for this row
      current_probs <- tp_new$Probability[state_rows]

      # Ensure they sum to 1 (in case of numerical issues)
      current_probs <- current_probs / sum(current_probs)

      # Get Dirichlet alpha parameters
      alphas <- get_dirichlet_alphas(current_probs, variability)

      # Sample new probabilities from Dirichlet distribution
      new_probs <- as.numeric(rdirichlet(1, alphas))

      # Update the probabilities
      tp_new$Probability[state_rows] <- new_probs
    }
  }

  return(tp_new)
}

clean_utility <- function(utility_df, perspective) {
  utility_df$Live <- ifelse(is.na(utility_df$Live), utility_df$Default.utility, utility_df$Live)

  # Helper function to safely get utility values
  get_util <- function(var_name) {
    val <- utility_df[utility_df$name == var_name, 'Live']
    if(length(val) == 0) return(0) else return(val)
  }

  # Patient utilities (always needed)
  u_k1 <- get_util('u_k1')
  u_k2 <- get_util('u_k2')
  u_k3 <- get_util('u_k3')
  u_k4a <- get_util('u_k4a')
  u_k4b <- get_util('u_k4b')

  # Caregiver disutilities (needed for societal perspective)
  du_k1 <- get_util('d_u_k1')
  du_k2 <- get_util('d_u_k2')
  du_k3 <- get_util('d_u_k3')
  du_k4a <- get_util('d_u_k4a')
  du_k4b <- get_util('d_u_k4b')
  du_death <- get_util('d_u_berev')  # Bereavement disutility for death state

  if (perspective == "P") {
    # Payer perspective: Only patient utilities
    return(list(
      K1 = u_k1, K2 = u_k2, K3 = u_k3, K4a = u_k4a, K4b = u_k4b
    ))
  } else if (perspective == "S") {
    # Societal perspective: Patient utilities only (caregiver calculated separately using life table)
    # Return patient utilities + disutilities for caregiver QALY calculation
    return(list(
      K1 = u_k1, K2 = u_k2, K3 = u_k3, K4a = u_k4a, K4b = u_k4b,
      du_k1 = du_k1, du_k2 = du_k2, du_k3 = du_k3,
      du_k4a = du_k4a, du_k4b = du_k4b, du_death = du_death
    ))
  } else {
    # Default to payer perspective
    return(list(
      K1 = u_k1, K2 = u_k2, K3 = u_k3, K4a = u_k4a, K4b = u_k4b
    ))
  }
}

clean_costs <- function(cost_df, perspective = "P"){
  cost_df$Live <- ifelse(is.na(cost_df$Live), cost_df$Default.cost, cost_df$Live)
  
  get_val <- function(var_name) {
    val <- cost_df[cost_df$name == var_name, 'Live']
    if(length(val) == 0) return(0) else return(val)
  }
  
  # Health State Costs
  c_hrmstg1  <- get_val('c_hrmstg1'); c_srmstg1  <- get_val('c_srmstg1')
  c_hrmstg2  <- get_val('c_hrmstg2'); c_srmstg2  <- get_val('c_srmstg2')
  c_hrmstg3  <- get_val('c_hrmstg3'); c_srmstg3  <- get_val('c_srmstg3')
  c_hrmstg4a <- get_val('c_hrmstg4a'); c_srmstg4a <- get_val('c_srmstg4a')
  c_hrmstg4b <- get_val('c_hrmstg4b'); c_srmstg4b <- get_val('c_srmstg4b')
  
  c_htstg1   <- get_val('c_htstg1'); c_ststg1   <- get_val('c_ststg1')
  c_htstg2   <- get_val('c_htstg2'); c_ststg2   <- get_val('c_ststg2')
  c_htstg3   <- get_val('c_htstg3'); c_ststg3   <- get_val('c_ststg3')
  c_htstg4a  <- get_val('c_htstg4a'); c_ststg4a  <- get_val('c_ststg4a')
  c_htstg4b  <- get_val('c_htstg4b'); c_ststg4b  <- get_val('c_ststg4b')

  # Death cost (societal perspective only)
  c_stdeath  <- get_val('c_stdeath')

  # Drug Costs
  hyp_tx_cost   <- get_val('hyp_tx_cost')
  hyp_tx_initiation <- get_val('hyp_tx_initiation_cost')
  rilu_monthly  <- get_val('rilu_monthly')
  edarv_monthly <- get_val('edarv_monthly')
  edarv_initial <- get_val('c_oralE_i')
  iv_edarv_initial <- get_val('c_IVe_i')
  iv_edarv_monthly <- get_val('c_IVe_m')

  amx_monthly   <- get_val('c_AMX_m') # Added AMX cost if available, otherwise assume input
  amx_initial <- get_val('c_AMX_i')

  p_disc        <- get_val('p_discontinuation')

  # Headache costs
  p_headache <- get_val('p_headache')
  c_headache <- get_val('c_headache')

  # Immunotherapy cost for CRISPR
  c_immunotherapy <- get_val('c_immunotherapy')


  if (perspective == "P"){ 
    rec_vec <- c(K1=c_hrmstg1, K2=c_hrmstg2, K3=c_hrmstg3, K4a=c_hrmstg4a, K4b=c_hrmstg4b)
    trans_vec <- c(K1=0, K2=c_htstg2, K3=c_htstg3, K4a=c_htstg4a, K4b=c_htstg4b)
  } else { 
    rec_vec <- c(K1 = c_hrmstg1 + c_srmstg1, K2 = c_hrmstg2 + c_srmstg2,
                 K3 = c_hrmstg3 + c_srmstg3, K4a = c_hrmstg4a + c_srmstg4a,
                 K4b = c_hrmstg4b + c_srmstg4b)
    trans_vec <- c(K1 = c_htstg1 + c_ststg1, K2 = c_htstg2 + c_ststg2,
                   K3 = c_htstg3 + c_ststg3, K4a = c_htstg4a + c_ststg4a,
                   K4b = c_htstg4b + c_ststg4b)
  }
  
  return(list(
    recurring = rec_vec,
    transitional = trans_vec,
    death_cost = c_stdeath,
    drugs = list(
      hyp_tx_cost = hyp_tx_cost,
      hyp_tx_initiation = hyp_tx_initiation,
      rilu_monthly = rilu_monthly,
      edarv_initial = edarv_initial,
      edarv_monthly = edarv_monthly,
      iv_edarv_initial = iv_edarv_initial,
      iv_edarv_monthly = iv_edarv_monthly,
      amx_monthly = amx_monthly,
      amx_initial = amx_initial,
      p_disc = p_disc,
      p_headache = p_headache,
      c_headache = c_headache,
      c_immunotherapy = c_immunotherapy
    )
  ))
}

transition_matrix_creator <- function(
  transition_probs_df,
  hr_tx_progression_var,
  hr_tx_4a_4b_var,
  hr_tx_death_var,
  hr_tx_death2_var,
  rr_tx_progression_var,
  rr_tx_death_var = FALSE,
  tx_benefit_var,
  iv_use_var,
  tx_group_var
) {

  tp <- transition_probs_df

  ## ---- Convert probabilities to rates (non-treatment) ----
  # Prevent log(0) error if probability is 1 (Death to Death)
  tp$RateNTx <- ifelse(tp$Probability >= 1, 0, -log(1 - tp$Probability))
  tp$RateTx  <- tp$RateNTx  # default

  ## ---- Define state groups ----
  early_states <- c("K1", "K2", "K3")
  late_states  <- c("K4a", "K4b")

  ## ---- Apply HRs to rates ----
  for (i in seq_len(nrow(tp))) {

    from <- tp$From[i]
    to   <- tp$To[i]
    
    # Skip diagonal or impossible transitions for HR application
    if(from == to) next 

    ## Progression within K1–K3
    if (from %in% early_states & to %in% c(early_states, late_states)) {
      tp$RateTx[i] <- hr_tx_progression_var * tp$RateNTx[i]

    ## Progression K4a → K4b
    } else if (from %in% late_states & to %in% late_states) {
      tp$RateTx[i] <- hr_tx_4a_4b_var * tp$RateNTx[i]

    ## Death transitions
    } else if (to == "D") {
      tp$RateTx[i] <- hr_tx_death_var * tp$RateNTx[i]
    }
  }

  ## ---- Convert rates back to probabilities ----
  tp$ProbabilityNTx <- 1 - exp(-tp$RateNTx)

  # Apply Treatment Benefit (weighted average of Rates)
  tp$ProbabilityTx <- 1 - exp(
    -(tx_benefit_var * tp$RateTx + (1 - tx_benefit_var) * tp$RateNTx)
  )

  ## ---- IV edaravone mixing ----
  # Only apply if group is standard Edarvone OR Placeholder with IV
  if ((tx_group_var == "Edarvone" & iv_use_var > 0) | tx_group_var == "AMX_IV_on" | tx_group_var == "AMX" | tx_group_var == "Placeholder") {
    tp$ProbabilityTx <-
      tp$ProbabilityNTx * (1 - iv_use_var) +
      tp$ProbabilityTx  * iv_use_var
  }

  ## ---- Additional death and progression effects ----
  if (tx_group_var %in% c("AMX_IV_off", "AMX_IV_on", "AMX", "Placeholder", "Hypothetical")) {

    for (i in seq_len(nrow(tp))) {

      if (tp$To[i] == "D") {
        # Check if hr_tx_death2_var is valid number and not FALSE
        if (!isFALSE(hr_tx_death2_var) && is.numeric(hr_tx_death2_var)) {
          # Recalculate rate based on current ProbabilityTx, then apply 2nd HR
          current_rate <- ifelse(tp$ProbabilityTx[i] >= 1, 0, -log(1 - tp$ProbabilityTx[i]))
          tp$ProbabilityTx[i] <- 1 - exp(-(current_rate * hr_tx_death2_var))
        }

        # Apply RR death if provided
        if (!isFALSE(rr_tx_death_var) && is.numeric(rr_tx_death_var)) {
          tp$ProbabilityTx[i] <- tp$ProbabilityTx[i] * rr_tx_death_var
        }

      } else {
        # Check if rr_tx_progression_var is valid number and not FALSE
        if (!isFALSE(rr_tx_progression_var) && is.numeric(rr_tx_progression_var)) {
           if(tp$From[i] != tp$To[i]) { # Only apply RR to transitions
              tp$ProbabilityTx[i] <- tp$ProbabilityTx[i] * rr_tx_progression_var
           }
        }
      }
    }
  }

  ## ---- Build transition matrix ----
  states <- c("K1", "K2", "K3", "K4a", "K4b", "D")
  
  if (tx_group_var == "Control") {
    p_mat <- tapply(tp$ProbabilityNTx, list(factor(tp$From, levels=states), factor(tp$To, levels=states)), sum)
  } else {
    p_mat <- tapply(tp$ProbabilityTx, list(factor(tp$From, levels=states), factor(tp$To, levels=states)), sum)
  }

  p_mat[is.na(p_mat)] <- 0

  ## ---- Fix diagonals to ensure rows sum to 1 ----
  for (i in seq_len(nrow(p_mat))) {
    # Zero out diagonal first to sum the off-diagonals
    p_mat[i, i] <- 0
    # Diagonal is whatever is left
    p_mat[i, i] <- max(0, 1 - sum(p_mat[i, ]))
  }

  return(p_mat)
}

run_markov_discontinuation <- function(markov_matrix, life_table, initial_input_distribution, baseline_use,
                                       min_age, max_age, cycle_length_units = "M",
                                       adj_life_table, discount_rate = 0.03,
                                       prob_discontinuation = 0.0,
                                       prob_discontinuation_iv = 0.0, # NEW: Second disc prob for IV/Edarvone in AMX group
                                       discontinue_4a_4b = FALSE,
                                       tx_group, control_group, group_option,
                                       hyp_tx_initiation_stages = c("K1", "K2", "K3"),
                                       placeholder_delay_hr_rr = FALSE) {
  
  # --- 1. SETUP ---
  cycle_unit_to_years <- switch(cycle_length_units, "Y"=1, "M"=1/12, "W"=1/52, "D"=1/365, stop("Invalid Unit"))
  n_t <- ceiling((max_age - min_age) / cycle_unit_to_years)
  base_states <- colnames(markov_matrix[[1]])
  
  lt_col <- switch(cycle_length_units, "Y"="Y", "M"="M", "W"="W", "D"="D", "Q2W"="Q2W", "Q3M"="Q3M", "Q6M"="Q6M")
  life_table$Prob_Death <- life_table[[lt_col]]

  # --- 2. BRANCHING LOGIC ---
  
  if (tx_group == "Placeholder") {
    # ================= 4-STATE LOGIC (Placeholder) =================
    # 1. Treatment_On_IV_On (Uses Placeholder matrix with IV)
    # 2. Treatment_On_IV_Off (Uses Placeholder matrix without IV)
    # 3. Treatment_Off_IV_On (Uses Control matrix - patients continue Riluzole)
    # 4. Treatment_Off_IV_Off (Uses Control matrix)

    # Initialize with appropriate matrices based on delay setting
    if (placeholder_delay_hr_rr && !is.null(markov_matrix[["Placeholder_no_effect"]])) {
      # Start with no-effect matrix (will switch to full effect after cycle 12)
      mat_1 <- markov_matrix[["Placeholder_no_effect"]]
      mat_2 <- markov_matrix[["Placeholder_no_effect"]]
    } else {
      # Standard behavior: use full effect matrix from start
      mat_1 <- markov_matrix[[tx_group]]
      mat_2 <- markov_matrix[[tx_group]]
    }
    mat_3 <- markov_matrix[["Control"]]
    mat_4 <- markov_matrix[["Control"]]

    # Define Column Names for 4 compartments (using legacy AMX naming for compatibility)
    cols_1 <- paste0(base_states, "_OnAMX_OnIV")
    cols_2 <- paste0(base_states, "_OnAMX_OffIV")
    cols_3 <- paste0(base_states, "_OffAMX_OnIV")
    cols_4 <- paste0(base_states, "_OffAMX_OffIV")
    all_trace_cols <- c(cols_1, cols_2, cols_3, cols_4)
    
    # Initialize Matrix
    m_M <- matrix(0, nrow = n_t + 1, ncol = length(all_trace_cols) + 2, 
                  dimnames = list(NULL, c("Age", "Discount", all_trace_cols)))
    
    m_M[, "Age"] <- min_age + (0:n_t) * cycle_unit_to_years
    m_M[, "Discount"] <- 1 / ((1 + discount_rate)^((0:n_t) * cycle_unit_to_years))
    
    # Initial Population
    # Excel logic: Everyone starts on AMX, but split by IV usage (b_IVe)
    # Compartment 1 (AMX ON + IV ON):  b_IVe proportion
    # Compartment 2 (AMX ON + IV OFF): (1 - b_IVe) proportion
    # Compartment 3 (AMX OFF + IV ON): starts at 0
    # Compartment 4 (AMX OFF + IV OFF): starts at 0

    # baseline_use[["AMX_IV_on"]] represents b_IVe (proportion with IV at baseline)
    comp1_pop <- initial_input_distribution * baseline_use[["AMX_IV_on"]]
    comp2_pop <- initial_input_distribution * (1 - baseline_use[["AMX_IV_on"]])

    m_M[1, cols_1] <- comp1_pop  # AMX ON + IV ON
    m_M[1, cols_2] <- comp2_pop  # AMX ON + IV OFF
    m_M[1, cols_3] <- 0          # AMX OFF + IV ON (starts empty)
    m_M[1, cols_4] <- 0          # AMX OFF + IV OFF (starts empty) 
    
    # Simulation Loop
    for (t in 1:n_t) {
      current_age <- m_M[t, "Age"]

      # Check if we need to switch to full-effect matrices after cycle 12
      if (placeholder_delay_hr_rr && t == 13 && !is.null(markov_matrix[["Placeholder"]])) {
        # Switch to full effect matrices starting at cycle 13 (after 12 cycles/1 year)
        mat_1 <- markov_matrix[["Placeholder"]]
        mat_2 <- markov_matrix[["Placeholder"]]
      }

      # Life Table Adjustment (applied to all 4 matrices)
      mats <- list(mat_1, mat_2, mat_3, mat_4)
      if((adj_life_table == TRUE) && "D" %in% base_states) {
        lt_prob <- life_table$Prob_Death[which.min(abs(life_table$Age - current_age))]
        adjust_matrix_for_death <- function(mat, prob_d) {
          for(state in rownames(mat)) {
            if(prob_d > mat[state, "D"]) {
              rem_prob <- 1 - mat[state, "D"]
              if(rem_prob > 0) {
                scaler <- (1 - prob_d) / rem_prob
                targets <- setdiff(colnames(mat), "D")
                mat[state, targets] <- mat[state, targets] * scaler
                mat[state, "D"] <- prob_d
              }
            }
          }
          return(mat)
        }
        mats <- lapply(mats, adjust_matrix_for_death, prob_d = lt_prob)
      }
      
      # Transitions
      v1 <- m_M[t, cols_1]; v2 <- m_M[t, cols_2]; v3 <- m_M[t, cols_3]; v4 <- m_M[t, cols_4]
      
      n1 <- v1 %*% mats[[1]]
      n2 <- v2 %*% mats[[2]]
      n3 <- v3 %*% mats[[3]]
      n4 <- v4 %*% mats[[4]]
      
      names(n1) <- base_states; names(n2) <- base_states
      names(n3) <- base_states; names(n4) <- base_states
      
      # Discontinuation Logic - Using Excel's Simultaneous Joint Probability Approach
      # Following Excel formula logic where discontinuation is integrated with transitions
      alive_states <- setdiff(base_states, "D")

      # Store post-transition values before discontinuation
      n1_post_trans <- n1[1, alive_states]
      n2_post_trans <- n2[1, alive_states]
      n3_post_trans <- n3[1, alive_states]
      n4_post_trans <- n4[1, alive_states]

      # Calculate joint probabilities (matching Excel logic)
      # P(stop AMX only) = dc_AMX - (dc_AMX * dc_IV)
      # P(stop IV only) = dc_IV - (dc_AMX * dc_IV)
      # P(stop both) = dc_AMX * dc_IV
      # P(stop neither) = (1 - dc_AMX) * (1 - dc_IV)

      p_stop_amx_only <- prob_discontinuation - (prob_discontinuation * prob_discontinuation_iv)
      p_stop_iv_only <- prob_discontinuation_iv - (prob_discontinuation * prob_discontinuation_iv)
      p_stop_both <- prob_discontinuation * prob_discontinuation_iv
      p_stop_neither <- (1 - prob_discontinuation) * (1 - prob_discontinuation_iv)

      # Apply discontinuation from Compartment 1 (AMX ON + IV ON)
      # Match Excel: E9 formula uses *(1-dc_AMX)*(1-dc_oralE)
      n1_stay <- n1_post_trans * p_stop_neither
      n1_to_2 <- n1_post_trans * p_stop_iv_only      # Stop IV only -> AMX ON + IV OFF
      n1_to_3 <- n1_post_trans * p_stop_amx_only     # Stop AMX only -> AMX OFF + IV ON
      n1_to_4 <- n1_post_trans * p_stop_both         # Stop both -> AMX OFF + IV OFF

      # Apply discontinuation from Compartment 2 (AMX ON + IV OFF)
      # Match Excel: K9 formula uses *(1-dc_AMX) + inflows with dc_oralE adjustments
      n2_stay <- n2_post_trans * (1 - prob_discontinuation)
      n2_to_4 <- n2_post_trans * prob_discontinuation  # Stop AMX -> AMX OFF + IV OFF

      # Apply discontinuation from Compartment 3 (AMX OFF + IV ON)
      # Match Excel: P9 formula uses *(1-dc_oralE) + inflows with dc_AMX adjustments
      n3_stay <- n3_post_trans * (1 - prob_discontinuation_iv)
      n3_to_4 <- n3_post_trans * prob_discontinuation_iv  # Stop IV -> AMX OFF + IV OFF

      # Update compartments with discontinuation flows
      n1[1, alive_states] <- n1_stay
      n2[1, alive_states] <- n2_stay + n1_to_2
      n3[1, alive_states] <- n3_stay + n1_to_3
      n4[1, alive_states] <- n4_post_trans + n1_to_4 + n2_to_4 + n3_to_4
      
      # Save
      m_M[t + 1, cols_1] <- n1; m_M[t + 1, cols_2] <- n2
      m_M[t + 1, cols_3] <- n3; m_M[t + 1, cols_4] <- n4
    }
    
    # Aggregation for Output
    df_results <- as.data.frame(m_M)

    # Create aggregated columns for compatibility
    for(state in base_states) {
      # OnTx = On AMX (Columns 1 & 2)
      df_results[[paste0(state, "_OnTx")]] <- df_results[[paste0(state, "_OnAMX_OnIV")]] + df_results[[paste0(state, "_OnAMX_OffIV")]]
      # OffTx = Off AMX (Columns 3 & 4)
      df_results[[paste0(state, "_OffTx")]] <- df_results[[paste0(state, "_OffAMX_OnIV")]] + df_results[[paste0(state, "_OffAMX_OffIV")]]

      # Total
      df_results[[paste0(state, "_Total")]] <- df_results[[paste0(state, "_OnTx")]] + df_results[[paste0(state, "_OffTx")]]

      # Special Column for Cost Calculation: Who is on IV? (Cols 1 & 3)
      df_results[[paste0(state, "_OnIV_Total")]] <- df_results[[paste0(state, "_OnAMX_OnIV")]] + df_results[[paste0(state, "_OffAMX_OnIV")]]
    }

    # Add attribute to identify this as AMX trace
    attr(df_results, "tx_group") <- "AMX"

    return(df_results)
    
  } else {
    # ================= STANDARD LOGIC (2 STATES) =================

    if (tx_group == "Hypothetical") {
      mat_on <- markov_matrix[["Hypothetical"]]
    } else if (tx_group == "Edarvone") {
      mat_on <- markov_matrix[["Edarvone"]]
    } else {
      mat_on <- markov_matrix[["Control"]]
    }
    mat_off <- markov_matrix[["Control"]]

    if (is.null(mat_on) || is.null(mat_off)) stop("Matrix not found.")

    cols_on  <- paste0(base_states, "_OnTx")
    cols_off <- paste0(base_states, "_OffTx")
    all_trace_cols <- c(cols_on, cols_off)

    m_M <- matrix(0, nrow = n_t + 1, ncol = length(all_trace_cols) + 2,
                  dimnames = list(NULL, c("Age", "Discount", all_trace_cols)))

    m_M[, "Age"] <- min_age + (0:n_t) * cycle_unit_to_years
    m_M[, "Discount"] <- 1 / ((1 + discount_rate)^((0:n_t) * cycle_unit_to_years))

    # Initial Pop
    ## For Hypothetical treatment, need to handle stage-specific initiation
    if(tx_group == "Hypothetical") {
      # Split population based on allowed initiation stages
      # Those in allowed stages start OnTx with treatment efficacy
      # Those NOT in allowed stages start OffTx with control efficacy
      for(state in base_states) {
        state_pop <- initial_input_distribution[state]

        # Check if this state is in allowed initiation stages
        if(state %in% hyp_tx_initiation_stages) {
          # This stage is allowed for initiation - population gets treatment
          m_M[1, paste0(state, "_OnTx")] <- state_pop
          m_M[1, paste0(state, "_OffTx")] <- 0
        } else {
          # This stage is NOT allowed - population uses control efficacy
          m_M[1, paste0(state, "_OnTx")] <- 0
          m_M[1, paste0(state, "_OffTx")] <- state_pop
        }
      }
    } else if(tx_group == "Edarvone") {
      baseline_val <- baseline_use[["Edarvone"]]
      m_M[1, cols_on] <- initial_input_distribution * baseline_val
      m_M[1, cols_off] <- initial_input_distribution * (1 - baseline_val)
    } else {
      baseline_val <- baseline_use[["Control"]]
      m_M[1, cols_on] <- initial_input_distribution * baseline_val
      m_M[1, cols_off] <- initial_input_distribution * (1 - baseline_val)
    }
    
    for (t in 1:n_t) {
      current_age <- m_M[t, "Age"]
      curr_mat_on  <- mat_on; curr_mat_off <- mat_off
      
      if((adj_life_table == TRUE) && "D" %in% base_states) {
        lt_prob <- life_table$Prob_Death[which.min(abs(life_table$Age - current_age))]
        adjust_matrix_for_death <- function(mat, prob_d) {
          for(state in rownames(mat)) {
            if(prob_d > mat[state, "D"]) {
              rem_prob <- 1 - mat[state, "D"]
              if(rem_prob > 0) {
                scaler <- (1 - prob_d) / rem_prob
                targets <- setdiff(colnames(mat), "D")
                mat[state, targets] <- mat[state, targets] * scaler
                mat[state, "D"] <- prob_d
              }
            }
          }
          return(mat)
        }
        curr_mat_on  <- adjust_matrix_for_death(curr_mat_on, lt_prob)
        curr_mat_off <- adjust_matrix_for_death(curr_mat_off, lt_prob)
      }
      
      vec_on <- m_M[t, cols_on]; vec_off <- m_M[t, cols_off]
      next_on <- vec_on %*% curr_mat_on; next_off <- vec_off %*% curr_mat_off
      names(next_on) <- base_states; names(next_off) <- base_states
      
      alive_states <- setdiff(base_states, "D")
      move_to_off <- setNames(numeric(length(base_states)), base_states)
      
      if (tx_group == "Hypothetical") {
        # Hypothetical usually has 0 disc, but use param just in case
        move_to_off[alive_states] <- next_on[1, alive_states] * prob_discontinuation
      } else {
        move_to_off[alive_states] <- next_on[1, alive_states] * prob_discontinuation
      }
      
      next_on[1, alive_states] <- next_on[1, alive_states] - move_to_off[alive_states]
      next_off[1, alive_states] <- next_off[1, alive_states] + move_to_off[alive_states]
      
      if (discontinue_4a_4b) {
        forced_states <- intersect(c("K4a", "K4b"), base_states)
        for(st in forced_states) {
          rem <- next_on[1, st]
          if(rem > 0) {
            next_on[1, st] <- 0
            next_off[1, st] <- next_off[1, st] + rem
          }
        }
      }
      
      m_M[t + 1, cols_on] <- next_on; m_M[t + 1, cols_off] <- next_off
    }
    
    df_results <- as.data.frame(m_M)
    for(state in base_states) {
      df_results[[paste0(state, "_Total")]] <- df_results[[paste0(state, "_OnTx")]] + df_results[[paste0(state, "_OffTx")]]
    }
    return(df_results)
  }
}

calculate_outcomes <- function(trace_df, markov_matrix, cost_vectors, utility_vectors,
                               params, use_hcc = FALSE, life_table = NULL,
                               perspective = "P", min_age = 56) {

  # Note: markov_matrix is passed but mostly unused for costs, except transitional costs.
  # We use the mat_on passed in for transition probabilities.
  mat_on  <- markov_matrix[[1]]
  mat_off <- if(length(markov_matrix) > 1) markov_matrix[[2]] else markov_matrix[[1]]
  base_states <- colnames(mat_on)

  rc <- cost_vectors$recurring
  tc <- cost_vectors$transitional
  death_cost <- cost_vectors$death_cost
  drug_params <- cost_vectors$drugs

  # Handle utility_vectors - keep as list to preserve structure
  if (is.list(utility_vectors)) {
    u <- utility_vectors
  } else {
    u <- as.list(utility_vectors)
  }

  discount <- trace_df$Discount
  n_rows <- nrow(trace_df)
  qaly_cost_states <- setdiff(base_states, "D")

  # Get life table for caregiver utilities (if societal perspective)
  if(is.null(life_table) && !is.null(params$life_table)) {
    life_table <- params$life_table
  }
  if(is.null(perspective) && !is.null(params$perspective)) {
    perspective <- params$perspective
  }

  # --- QALYs, LYs, Recurring Costs ---
  # These are identical across all groups because they depend on Total state populations
  trace_df$cycle_QALYs <- 0
  trace_df$cycle_LYs <- 0
  trace_df$recurring_cost <- 0
  trace_df$total_alive <- 0  # Track total alive patients for average QALY calculation

  for (state in qaly_cost_states) {
    tot_col <- paste0(state, "_Total")
    tot_current <- trace_df[[tot_col]]

    # Apply half-cycle correction if requested
    # Excel formula: =AVERAGE(current_cycle, next_cycle)
    if (use_hcc) {
      # Create next cycle vector (shift down by 1, repeat last value)
      tot_next <- c(tot_current[-1], tot_current[length(tot_current)])
      # Average of current and next cycle
      tot <- (tot_current + tot_next) / 2
    } else {
      tot <- tot_current
    }

    # QALY - NO division by 12 needed (discount factor already accounts for monthly cycles)
    # Excel formula: =HCC_population * utility * discount_factor
    # where discount_factor = 1/(1+disc_rate)^(month/12)
    q_col <- paste0("QALY_", state)
    trace_df[[q_col]] <- tot * u[[state]] * discount
    trace_df$cycle_QALYs <- trace_df$cycle_QALYs + trace_df[[q_col]]

    # LY - NO division by 12 needed (discount factor already accounts for monthly cycles)
    # Excel formula: =HCC_population * discount_factor
    # Excel columns: =SUM(CA:CE)*CH where CA-CE are HCC populations, CH is discount
    ly_col <- paste0("LY_", state)
    trace_df[[ly_col]] <- tot * discount
    trace_df$cycle_LYs <- trace_df$cycle_LYs + trace_df[[ly_col]]

    # Rec Cost - costs are already monthly, so no division needed
    rc_col <- paste0("Rec_Cost_", state)
    trace_df[[rc_col]] <- tot * rc[state] * discount
    trace_df$recurring_cost <- trace_df$recurring_cost + trace_df[[rc_col]]

    # Accumulate total alive patients (using tot_current, not discounted)
    trace_df$total_alive <- trace_df$total_alive + tot_current
  }

  # Calculate average QALY per patient per cycle
  # Avoid division by zero - if no patients alive, average QALY is 0
  trace_df$avg_QALY_per_patient <- ifelse(trace_df$total_alive > 0,
                                           trace_df$cycle_QALYs / trace_df$total_alive,
                                           0)

  # Add cumulative LY column for evLY calculations
  trace_df$LY <- cumsum(trace_df$cycle_LYs)

  # --- CAREGIVER QALYs (Societal Perspective Only) ---
  # Excel Logic: Caregiver QALYs = Caregiver_alive * (Life_table_utility - Disease_disutilities) * Discount
  trace_df$caregiver_QALYs <- 0
  trace_df$caregiver_alive <- 1  # Initialize caregiver survival

  



  # Only calculate if societal perspective and we have the necessary data
  if(!is.null(perspective) && perspective == "S" && !is.null(life_table)) {
    # Get disutility values from utility vectors
    du_k1 <- if(!is.null(u$du_k1)) u$du_k1 else 0
    du_k2 <- if(!is.null(u$du_k2)) u$du_k2 else 0
    du_k3 <- if(!is.null(u$du_k3)) u$du_k3 else 0
    du_k4a <- if(!is.null(u$du_k4a)) u$du_k4a else 0
    du_k4b <- if(!is.null(u$du_k4b)) u$du_k4b else 0
    du_death <- if(!is.null(u$du_death)) u$du_death else 0

    for(i in 1:n_rows) {
      # Get patient's age for this cycle (starts at min_age and increases monthly)
      patient_age <- floor(min_age + (i-1)/12)

      # Look up caregiver utility from life table for this age
      # Life table rows are indexed by age: row 1 = age 0, row 2 = age 1, etc.
      # So we need to use patient_age + 1 as the row index
      life_table_row <- patient_age + 1

      life_table_utility <- if(life_table_row > 0 && life_table_row <= nrow(life_table)) {
        life_table$Caregiver_Utility[life_table_row]
      } else {
        0.86  # Default to elderly caregiver utility if age exceeds table
      }

      # Calculate disease-related disutility based on patient's health state distribution
      # Weighted sum of disutilities (state populations are already proportions that sum to 1)
      disease_disutility <- (trace_df$K1_Total[i] * du_k1 +
                             trace_df$K2_Total[i] * du_k2 +
                             trace_df$K3_Total[i] * du_k3 +
                             trace_df$K4a_Total[i] * du_k4a +
                             trace_df$K4b_Total[i] * du_k4b +
                             trace_df$D_Total[i] * du_death) 

      # Adjust caregiver survival based on life table mortality (if enabled)
      if(!is.null(params$life_table_option_caregivers) && params$life_table_option_caregivers == TRUE) {
        if(i > 1 && patient_age > min_age) {
          # Get mortality rate from previous cycle's age
          prev_age <- floor(min_age + (i-2)/12)
          prev_life_table_row <- prev_age + 1

          # Look up monthly mortality rate from life table
          if(prev_life_table_row > 0 && prev_life_table_row <= nrow(life_table)) {
            monthly_mortality <- life_table$M[prev_life_table_row]  # Monthly mortality column
            # Update caregiver survival: current = previous * (1 - mortality)
            trace_df$caregiver_alive[i] <- trace_df$caregiver_alive[i-1] * (1 - monthly_mortality)
          }
        }
      }
      # Caregiver QALY for this cycle
      # Formula: alive * (life_table_utility - disease_disutility) * discount
      trace_df$caregiver_QALYs[i] <- trace_df$caregiver_alive[i] *
                                      (life_table_utility - disease_disutility) *
                                      discount[i]

      # Update caregiver survival for next cycle (caregiver "dies" when patient dies)
      # If patient has transitioned fully to death state, caregiver is bereaved
      if(i < n_rows) {
        if(params$caregiver_99 == TRUE) {
          trace_df$caregiver_alive[i+1] <- if(trace_df$D_Total[i] >= 0.99) 0 else 1
        } else {
          trace_df$caregiver_alive[i+1] <- if(trace_df$D_Total[i] >= 0.99) 1 else 1
        }
        
      }
    }
  }

  # --- Transitional Costs ---
  # Excel Logic: Cumulative transitional costs for patients passing through intermediate states
  # Example: K1→K4a pays tc["K2"] + tc["K3"] + tc["K4a"]

  trace_df$trans_cost <- 0
  trace_df$Trans_Cost_K2 <- 0
  trace_df$Trans_Cost_K3 <- 0
  trace_df$Trans_Cost_K4a <- 0
  trace_df$Trans_Cost_K4b <- 0
  trace_df$Trans_Cost_Death <- 0

  for(i in 2:n_rows) {
    prev <- trace_df[i-1, ]
    curr <- trace_df[i, ]

    # Check if we have branching logic (OnTx/OffTx columns exist)
    has_branching <- "K1_OnTx" %in% names(trace_df)

    # Apply half-cycle correction if requested
    # Excel formula: =AVERAGE(previous_cycle, current_cycle)
    if (has_branching) {
      # For branching logic: calculate OnTx and OffTx populations separately
      if (use_hcc) {
        k1_on_hcc <- (prev$K1_OnTx + curr$K1_OnTx) / 2
        k2_on_hcc <- (prev$K2_OnTx + curr$K2_OnTx) / 2
        k3_on_hcc <- (prev$K3_OnTx + curr$K3_OnTx) / 2
        k4a_on_hcc <- (prev$K4a_OnTx + curr$K4a_OnTx) / 2
        k4b_on_hcc <- (prev$K4b_OnTx + curr$K4b_OnTx) / 2

        k1_off_hcc <- (prev$K1_OffTx + curr$K1_OffTx) / 2
        k2_off_hcc <- (prev$K2_OffTx + curr$K2_OffTx) / 2
        k3_off_hcc <- (prev$K3_OffTx + curr$K3_OffTx) / 2
        k4a_off_hcc <- (prev$K4a_OffTx + curr$K4a_OffTx) / 2
        k4b_off_hcc <- (prev$K4b_OffTx + curr$K4b_OffTx) / 2
      } else {
        k1_on_hcc <- prev$K1_OnTx
        k2_on_hcc <- prev$K2_OnTx
        k3_on_hcc <- prev$K3_OnTx
        k4a_on_hcc <- prev$K4a_OnTx
        k4b_on_hcc <- prev$K4b_OnTx

        k1_off_hcc <- prev$K1_OffTx
        k2_off_hcc <- prev$K2_OffTx
        k3_off_hcc <- prev$K3_OffTx
        k4a_off_hcc <- prev$K4a_OffTx
        k4b_off_hcc <- prev$K4b_OffTx
      }

      # Calculate transitions for OnTx population using mat_on
      cost_to_k2_on <- k1_on_hcc * mat_on["K1", "K2"] * tc["K2"]
      cost_to_k3_on <- (k1_on_hcc * mat_on["K1", "K3"] * (tc["K2"] + tc["K3"])) +
                       (k2_on_hcc * mat_on["K2", "K3"] * tc["K3"])
      cost_to_k4a_on <- (k1_on_hcc * mat_on["K1", "K4a"] * (tc["K2"] + tc["K3"] + tc["K4a"])) +
                        (k2_on_hcc * mat_on["K2", "K4a"] * (tc["K3"] + tc["K4a"])) +
                        (k3_on_hcc * mat_on["K3", "K4a"] * tc["K4a"])
      cost_to_k4b_on <- (k1_on_hcc * mat_on["K1", "K4b"] * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"])) +
                        (k2_on_hcc * mat_on["K2", "K4b"] * (tc["K3"] + tc["K4a"] + tc["K4b"])) +
                        (k3_on_hcc * mat_on["K3", "K4b"] * (tc["K4a"] + tc["K4b"])) +
                        (k4a_on_hcc * mat_on["K4a", "K4b"] * tc["K4b"])

      # Calculate transitions for OffTx population using mat_off
      cost_to_k2_off <- k1_off_hcc * mat_off["K1", "K2"] * tc["K2"]
      cost_to_k3_off <- (k1_off_hcc * mat_off["K1", "K3"] * (tc["K2"] + tc["K3"])) +
                        (k2_off_hcc * mat_off["K2", "K3"] * tc["K3"])
      cost_to_k4a_off <- (k1_off_hcc * mat_off["K1", "K4a"] * (tc["K2"] + tc["K3"] + tc["K4a"])) +
                         (k2_off_hcc * mat_off["K2", "K4a"] * (tc["K3"] + tc["K4a"])) +
                         (k3_off_hcc * mat_off["K3", "K4a"] * tc["K4a"])
      cost_to_k4b_off <- (k1_off_hcc * mat_off["K1", "K4b"] * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"])) +
                         (k2_off_hcc * mat_off["K2", "K4b"] * (tc["K3"] + tc["K4a"] + tc["K4b"])) +
                         (k3_off_hcc * mat_off["K3", "K4b"] * (tc["K4a"] + tc["K4b"])) +
                         (k4a_off_hcc * mat_off["K4a", "K4b"] * tc["K4b"])

      # Combine OnTx and OffTx costs
      cost_to_k2 <- cost_to_k2_on + cost_to_k2_off
      cost_to_k3 <- cost_to_k3_on + cost_to_k3_off
      cost_to_k4a <- cost_to_k4a_on + cost_to_k4a_off
      cost_to_k4b <- cost_to_k4b_on + cost_to_k4b_off

      # Death Transitions (only for societal perspective)
      cost_to_death <- 0
      if(!is.null(perspective) && perspective == "S" && !is.null(death_cost) && death_cost > 0) {
        cost_to_death <- ((k1_on_hcc * mat_on["K1", "D"] +
                          k2_on_hcc * mat_on["K2", "D"] +
                          k3_on_hcc * mat_on["K3", "D"] +
                          k4a_on_hcc * mat_on["K4a", "D"] +
                          k4b_on_hcc * mat_on["K4b", "D"]) +
                         (k1_off_hcc * mat_off["K1", "D"] +
                          k2_off_hcc * mat_off["K2", "D"] +
                          k3_off_hcc * mat_off["K3", "D"] +
                          k4a_off_hcc * mat_off["K4a", "D"] +
                          k4b_off_hcc * mat_off["K4b", "D"])) * death_cost
      }
    } else {
      # No branching logic: use Total populations
      if (use_hcc) {
        k1_hcc <- (prev$K1_Total + curr$K1_Total) / 2
        k2_hcc <- (prev$K2_Total + curr$K2_Total) / 2
        k3_hcc <- (prev$K3_Total + curr$K3_Total) / 2
        k4a_hcc <- (prev$K4a_Total + curr$K4a_Total) / 2
        k4b_hcc <- (prev$K4b_Total + curr$K4b_Total) / 2
      } else {
        k1_hcc <- prev$K1_Total
        k2_hcc <- prev$K2_Total
        k3_hcc <- prev$K3_Total
        k4a_hcc <- prev$K4a_Total
        k4b_hcc <- prev$K4b_Total
      }

      # K2 Transitions (from K1 only)
      # Excel: F8 * tp1_2 * c_htstg2
      cost_to_k2 <- k1_hcc * mat_on["K1", "K2"] * tc["K2"]

      # K3 Transitions with cumulative costs
      # Excel: F8 * tp1_3 * (c_htstg2 + c_htstg3) + G8 * tp2_3 * c_htstg3
      cost_to_k3 <- (k1_hcc * mat_on["K1", "K3"] * (tc["K2"] + tc["K3"])) +
                     (k2_hcc * mat_on["K2", "K3"] * tc["K3"])

      # K4a Transitions with cumulative costs
      # Excel: F8 * tp1_4a * (c_htstg2 + c_htstg3 + c_htstg4a) +
      #        G8 * tp2_4a * (c_htstg3 + c_htstg4a) +
      #        H8 * tp3_4a * c_htstg4a
      cost_to_k4a <- (k1_hcc * mat_on["K1", "K4a"] * (tc["K2"] + tc["K3"] + tc["K4a"])) +
                      (k2_hcc * mat_on["K2", "K4a"] * (tc["K3"] + tc["K4a"])) +
                      (k3_hcc * mat_on["K3", "K4a"] * tc["K4a"])

      # K4b Transitions with cumulative costs
      # Excel: F8 * tp1_4b * (c_htstg2 + c_htstg3 + c_htstg4a + c_htstg4b) +
      #        G8 * tp2_4b * (c_htstg3 + c_htstg4a + c_htstg4b) +
      #        H8 * tp3_4b * (c_htstg4a + c_htstg4b) +
      #        I8 * tp4a_4b * c_htstg4b
      cost_to_k4b <- (k1_hcc * mat_on["K1", "K4b"] * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"])) +
                      (k2_hcc * mat_on["K2", "K4b"] * (tc["K3"] + tc["K4a"] + tc["K4b"])) +
                      (k3_hcc * mat_on["K3", "K4b"] * (tc["K4a"] + tc["K4b"])) +
                      (k4a_hcc * mat_on["K4a", "K4b"] * tc["K4b"])

      # Death Transitions (only for societal perspective)
      # Excel formula: (F10*tp1_death + G10*tp2_death + H10*tp3_death + I10*tp4a_death + J10*tp4b_death) * c_stdeath
      cost_to_death <- 0
      if(!is.null(perspective) && perspective == "S" && !is.null(death_cost) && death_cost > 0) {
        # Calculate total population transitioning to death from all states
        # Use HCC-corrected populations
        cost_to_death <- (k1_hcc * mat_on["K1", "D"] +
                          k2_hcc * mat_on["K2", "D"] +
                          k3_hcc * mat_on["K3", "D"] +
                          k4a_hcc * mat_on["K4a", "D"] +
                          k4b_hcc * mat_on["K4b", "D"]) * death_cost
      }
    }

    # Store individual transition costs (discounted)
    trace_df$Trans_Cost_K2[i] <- cost_to_k2 * discount[i]
    trace_df$Trans_Cost_K3[i] <- cost_to_k3 * discount[i]
    trace_df$Trans_Cost_K4a[i] <- cost_to_k4a * discount[i]
    trace_df$Trans_Cost_K4b[i] <- cost_to_k4b * discount[i]
    trace_df$Trans_Cost_Death[i] <- cost_to_death #*discount[i] Note: Cost of death is not discounted in excel


    # Total transition cost for this cycle
    trace_df$trans_cost[i] <- trace_df$Trans_Cost_K2[i] + trace_df$Trans_Cost_K3[i] +
                               trace_df$Trans_Cost_K4a[i] + trace_df$Trans_Cost_K4b[i] +
                               trace_df$Trans_Cost_Death[i]
  }
  
  # --- DRUG COSTS ---
  cov_setting <- if(!is.null(params$drug_coverage)) params$drug_coverage else FALSE

  # Define eligible population based on coverage
  # If cov=TRUE (stages 1-3 only), else all stages
  eligible_states <- if(cov_setting) c("K1","K2","K3") else c("K1","K2","K3","K4a","K4b")

  # Initialize drug cost columns (total and by state)
  trace_df$drug_cost <- 0
  trace_df$drug_cost_amx <- 0
  trace_df$drug_cost_edarv <- 0
  trace_df$drug_cost_rilu <- 0

  # Initialize drug cost by state columns
  for(state in c("K1", "K2", "K3", "K4a", "K4b")) {
    trace_df[[paste0("Drug_Cost_", state)]] <- 0
  }

  if (params$tx_group == "Placeholder") {
    # Complex Treatment Costing (Placeholder with IV option)
    # 1. Primary Treatment Cost: Initial + Monthly for those On Treatment (Columns 1 & 2 in branching logic -> mapped to _OnTx)
    # 2. IV Cost: Initial + Monthly for those On IV (Columns 1 & 3 in branching logic -> mapped to _OnIV_Total)
    # 3. Riluzole Cost: Paid by everyone (OnTx + OffTx)

    # Get allowed initiation stages (default to K1, K2, K3 if not specified)
    allowed_stages_placeholder <- if(!is.null(params$placeholder_tx_initiation_stages)) {
      params$placeholder_tx_initiation_stages
    } else {
      c("K1", "K2", "K3")
    }

    # Only count patients in allowed initiation stages for drug costs
    allowed_states_for_cost <- intersect(eligible_states, allowed_stages_placeholder)

    pop_on_amx <- rowSums(trace_df[, paste0(allowed_states_for_cost, "_OnTx")])
    pop_on_iv  <- rowSums(trace_df[, paste0(allowed_states_for_cost, "_OnIV_Total")])
    pop_total  <- rowSums(trace_df[, paste0(eligible_states, "_Total")])

    # Get treatment frequency (default to monthly if not specified to maintain backward compatibility)
    placeholder_frequency <- if(!is.null(params$placeholder_tx_frequency)) {
      params$placeholder_tx_frequency
    } else {
      "monthly"
    }

    # Get Riluzole inclusion flag (default to TRUE if not specified for backward compatibility)
    include_riluzole_placeholder <- if(!is.null(params$placeholder_include_riluzole)) {
      params$placeholder_include_riluzole
    } else {
      TRUE
    }

    # Initialize cost vectors
    cost_amx <- numeric(n_rows)
    cost_edarv <- numeric(n_rows)
    cost_rilu <- numeric(n_rows)

    # Apply half-cycle correction if requested
    if (use_hcc) {
      pop_on_amx_hcc <- (pop_on_amx + c(pop_on_amx[-1], pop_on_amx[length(pop_on_amx)])) / 2
      pop_on_iv_hcc <- (pop_on_iv + c(pop_on_iv[-1], pop_on_iv[length(pop_on_iv)])) / 2
      pop_total_hcc <- (pop_total + c(pop_total[-1], pop_total[length(pop_total)])) / 2

      # Headache cost for placeholder: probability * cost, applied each time drug is administered
      headache_cost_per_admin_placeholder <- drug_params$p_headache * drug_params$c_headache

      # Apply costs based on treatment frequency
      if (placeholder_frequency == "one_time") {
        # One-time cost at t=0 only (initial cost only, no monthly costs)
        cost_amx[1] <- pop_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv_hcc[1] * drug_params$iv_edarv_initial
      } else if (placeholder_frequency == "monthly") {
        # Original behavior: Initial cost at t=0, then monthly costs from t=1 onwards
        cost_amx[1] <- pop_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv_hcc[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          cost_amx[2:n_rows] <- pop_on_amx_hcc[2:n_rows] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[2:n_rows] <- pop_on_iv_hcc[2:n_rows] * drug_params$iv_edarv_monthly
        }
      } else if (placeholder_frequency == "quarterly") {
        # Initial cost at t=0, then quarterly costs (every 3 months)
        cost_amx[1] <- pop_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv_hcc[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          quarterly_cycles <- seq(4, n_rows, by = 3)  # Start from cycle 4 (3 months after initial)
          cost_amx[quarterly_cycles] <- pop_on_amx_hcc[quarterly_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[quarterly_cycles] <- pop_on_iv_hcc[quarterly_cycles] * drug_params$iv_edarv_monthly
        }
      } else if (placeholder_frequency == "biannual") {
        # Initial cost at t=0, then biannual costs (every 6 months)
        cost_amx[1] <- pop_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv_hcc[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          biannual_cycles <- seq(7, n_rows, by = 6)  # Start from cycle 7 (6 months after initial)
          cost_amx[biannual_cycles] <- pop_on_amx_hcc[biannual_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[biannual_cycles] <- pop_on_iv_hcc[biannual_cycles] * drug_params$iv_edarv_monthly
        }
      }

      # Riluzole costs (always monthly regardless of Placeholder frequency)
      # Only apply if user selected to include Riluzole costs
      if (include_riluzole_placeholder) {
        if (n_rows > 1) {
          cost_rilu[2:n_rows] <- pop_total_hcc[2:n_rows] * drug_params$rilu_monthly
        }
        # Riluzole at t=0 with HCC
        cost_rilu[1] <- pop_total_hcc[1] * drug_params$rilu_monthly
      }

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_on_amx <- trace_df[[paste0(state, "_OnTx")]]
        pop_state_on_iv <- trace_df[[paste0(state, "_OnIV_Total")]]
        pop_state_total <- trace_df[[paste0(state, "_Total")]]

        # Apply HCC
        pop_state_on_amx_hcc <- (pop_state_on_amx + c(pop_state_on_amx[-1], pop_state_on_amx[length(pop_state_on_amx)])) / 2
        pop_state_on_iv_hcc <- (pop_state_on_iv + c(pop_state_on_iv[-1], pop_state_on_iv[length(pop_state_on_iv)])) / 2
        pop_state_total_hcc <- (pop_state_total + c(pop_state_total[-1], pop_state_total[length(pop_state_total)])) / 2

        state_cost_amx <- numeric(n_rows)
        state_cost_edarv <- numeric(n_rows)
        state_cost_rilu <- numeric(n_rows)

        # Only apply Placeholder/AMX drug costs if this state is in allowed initiation stages
        if(state %in% allowed_stages_placeholder) {
          # Apply costs based on treatment frequency
          if (placeholder_frequency == "one_time") {
            # One-time cost at t=0 only
            state_cost_amx[1] <- pop_state_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv_hcc[1] * drug_params$iv_edarv_initial
          } else if (placeholder_frequency == "monthly") {
            # Original behavior: Initial cost at t=0, then monthly costs
            state_cost_amx[1] <- pop_state_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv_hcc[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              state_cost_amx[2:n_rows] <- pop_state_on_amx_hcc[2:n_rows] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[2:n_rows] <- pop_state_on_iv_hcc[2:n_rows] * drug_params$iv_edarv_monthly
            }
          } else if (placeholder_frequency == "quarterly") {
            # Initial cost at t=0, then quarterly costs
            state_cost_amx[1] <- pop_state_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv_hcc[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              quarterly_cycles <- seq(4, n_rows, by = 3)
              state_cost_amx[quarterly_cycles] <- pop_state_on_amx_hcc[quarterly_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[quarterly_cycles] <- pop_state_on_iv_hcc[quarterly_cycles] * drug_params$iv_edarv_monthly
            }
          } else if (placeholder_frequency == "biannual") {
            # Initial cost at t=0, then biannual costs
            state_cost_amx[1] <- pop_state_on_amx_hcc[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv_hcc[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              biannual_cycles <- seq(7, n_rows, by = 6)
              state_cost_amx[biannual_cycles] <- pop_state_on_amx_hcc[biannual_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[biannual_cycles] <- pop_state_on_iv_hcc[biannual_cycles] * drug_params$iv_edarv_monthly
            }
          }
        }

        # Riluzole costs (always monthly for all states)
        # Only apply if user selected to include Riluzole costs
        if (include_riluzole_placeholder) {
          state_cost_rilu[1] <- pop_state_total_hcc[1] * drug_params$rilu_monthly
          if (n_rows > 1) {
            state_cost_rilu[2:n_rows] <- pop_state_total_hcc[2:n_rows] * drug_params$rilu_monthly
          }
        }

        trace_df[[paste0("Drug_Cost_", state)]] <- (state_cost_amx + state_cost_edarv + state_cost_rilu) * discount
      }
    } else {
      # Headache cost for placeholder: probability * cost, applied each time drug is administered
      headache_cost_per_admin_placeholder <- drug_params$p_headache * drug_params$c_headache

      # Apply costs based on treatment frequency (without HCC)
      if (placeholder_frequency == "one_time") {
        # One-time cost at t=0 only
        cost_amx[1] <- pop_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv[1] * drug_params$iv_edarv_initial
      } else if (placeholder_frequency == "monthly") {
        # Original behavior: Initial cost at t=0, then monthly costs from t=1 onwards
        cost_amx[1] <- pop_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          cost_amx[2:n_rows] <- pop_on_amx[2:n_rows] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[2:n_rows] <- pop_on_iv[2:n_rows] * drug_params$iv_edarv_monthly
        }
      } else if (placeholder_frequency == "quarterly") {
        # Initial cost at t=0, then quarterly costs
        cost_amx[1] <- pop_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          quarterly_cycles <- seq(4, n_rows, by = 3)
          cost_amx[quarterly_cycles] <- pop_on_amx[quarterly_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[quarterly_cycles] <- pop_on_iv[quarterly_cycles] * drug_params$iv_edarv_monthly
        }
      } else if (placeholder_frequency == "biannual") {
        # Initial cost at t=0, then biannual costs
        cost_amx[1] <- pop_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
        cost_edarv[1] <- pop_on_iv[1] * drug_params$iv_edarv_initial
        if (n_rows > 1) {
          biannual_cycles <- seq(7, n_rows, by = 6)
          cost_amx[biannual_cycles] <- pop_on_amx[biannual_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
          cost_edarv[biannual_cycles] <- pop_on_iv[biannual_cycles] * drug_params$iv_edarv_monthly
        }
      }

      # Riluzole costs (always monthly)
      # Only apply if user selected to include Riluzole costs
      if (include_riluzole_placeholder) {
        cost_rilu[1] <- pop_total[1] * drug_params$rilu_monthly
        if (n_rows > 1) {
          cost_rilu[2:n_rows] <- pop_total[2:n_rows] * drug_params$rilu_monthly
        }
      }

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_on_amx <- trace_df[[paste0(state, "_OnTx")]]
        pop_state_on_iv <- trace_df[[paste0(state, "_OnIV_Total")]]
        pop_state_total <- trace_df[[paste0(state, "_Total")]]

        state_cost_amx <- numeric(n_rows)
        state_cost_edarv <- numeric(n_rows)
        state_cost_rilu <- numeric(n_rows)

        # Only apply Placeholder/AMX drug costs if this state is in allowed initiation stages
        if(state %in% allowed_stages_placeholder) {
          # Apply costs based on treatment frequency
          if (placeholder_frequency == "one_time") {
            # One-time cost at t=0 only
            state_cost_amx[1] <- pop_state_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv[1] * drug_params$iv_edarv_initial
          } else if (placeholder_frequency == "monthly") {
            # Original behavior: Initial cost at t=0, then monthly costs
            state_cost_amx[1] <- pop_state_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              state_cost_amx[2:n_rows] <- pop_state_on_amx[2:n_rows] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[2:n_rows] <- pop_state_on_iv[2:n_rows] * drug_params$iv_edarv_monthly
            }
          } else if (placeholder_frequency == "quarterly") {
            # Initial cost at t=0, then quarterly costs
            state_cost_amx[1] <- pop_state_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              quarterly_cycles <- seq(4, n_rows, by = 3)
              state_cost_amx[quarterly_cycles] <- pop_state_on_amx[quarterly_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[quarterly_cycles] <- pop_state_on_iv[quarterly_cycles] * drug_params$iv_edarv_monthly
            }
          } else if (placeholder_frequency == "biannual") {
            # Initial cost at t=0, then biannual costs
            state_cost_amx[1] <- pop_state_on_amx[1] * (drug_params$amx_initial + headache_cost_per_admin_placeholder)
            state_cost_edarv[1] <- pop_state_on_iv[1] * drug_params$iv_edarv_initial
            if (n_rows > 1) {
              biannual_cycles <- seq(7, n_rows, by = 6)
              state_cost_amx[biannual_cycles] <- pop_state_on_amx[biannual_cycles] * (drug_params$amx_monthly + headache_cost_per_admin_placeholder)
              state_cost_edarv[biannual_cycles] <- pop_state_on_iv[biannual_cycles] * drug_params$iv_edarv_monthly
            }
          }
        }

        # Riluzole costs (always monthly for all states)
        # Only apply if user selected to include Riluzole costs
        if (include_riluzole_placeholder) {
          state_cost_rilu[1] <- pop_state_total[1] * drug_params$rilu_monthly
          if (n_rows > 1) {
            state_cost_rilu[2:n_rows] <- pop_state_total[2:n_rows] * drug_params$rilu_monthly
          }
        }

        trace_df[[paste0("Drug_Cost_", state)]] <- (state_cost_amx + state_cost_edarv + state_cost_rilu) * discount
      }
    }

    # Store individual components in trace
    trace_df$drug_cost_amx <- cost_amx * discount
    trace_df$drug_cost_edarv <- cost_edarv * discount
    trace_df$drug_cost_rilu <- cost_rilu * discount
    trace_df$drug_cost <- (cost_amx + cost_edarv + cost_rilu) * discount

  

  } else if (params$tx_group == "Edarvone") {
    pop_on_tx <- rowSums(trace_df[, paste0(eligible_states, "_OnTx")])
    pop_total <- rowSums(trace_df[, paste0(eligible_states, "_Total")])

    # Get IV use proportion
    iv_prop <- params$iv_use  # This should be between 0-1

    # Initialize cost vectors
    cost_edarv <- numeric(n_rows)
    cost_rilu <- numeric(n_rows)

    # Apply half-cycle correction if requested
    if (use_hcc) {
      pop_on_tx_hcc <- (pop_on_tx + c(pop_on_tx[-1], pop_on_tx[length(pop_on_tx)])) / 2
      pop_total_hcc <- (pop_total + c(pop_total[-1], pop_total[length(pop_total)])) / 2

      # When IV switch is "Off" (iv_prop = 1): Use oral Edarvone for everyone
      if (iv_prop == 1) {
        # Initial costs at t=0 with HCC
        cost_edarv[1] <- pop_on_tx_hcc[1] * drug_params$edarv_initial

        # Monthly costs starting from t=1 onwards (not t=0)
        if (n_rows > 1) {
          cost_edarv[2:n_rows] <- pop_on_tx_hcc[2:n_rows] * drug_params$edarv_monthly
        }
      } else {
        # When IV switch is "On" (iv_prop < 1): Only iv_prop % get IV Edarvone, rest get nothing
        # Initial costs at t=0 with HCC
        cost_edarv[1] <- pop_on_tx_hcc[1]  * drug_params$iv_edarv_initial

        # Monthly costs starting from t=1 onwards (not t=0)
        if (n_rows > 1) {
          cost_edarv[2:n_rows] <- pop_on_tx_hcc[2:n_rows]  * drug_params$iv_edarv_monthly
        }
      }

      # Riluzole monthly cost at all periods including t=0 with HCC
      cost_rilu <- pop_total_hcc * drug_params$rilu_monthly

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_on_tx <- trace_df[[paste0(state, "_OnTx")]]
        pop_state_total <- trace_df[[paste0(state, "_Total")]]

        # Apply HCC
        pop_state_on_tx_hcc <- (pop_state_on_tx + c(pop_state_on_tx[-1], pop_state_on_tx[length(pop_state_on_tx)])) / 2
        pop_state_total_hcc <- (pop_state_total + c(pop_state_total[-1], pop_state_total[length(pop_state_total)])) / 2

        state_cost_edarv <- numeric(n_rows)
        state_cost_rilu <- numeric(n_rows)

        if (iv_prop == 1) {
          state_cost_edarv[1] <- pop_state_on_tx_hcc[1] * drug_params$edarv_initial
          if (n_rows > 1) {
            state_cost_edarv[2:n_rows] <- pop_state_on_tx_hcc[2:n_rows] * drug_params$edarv_monthly
          }
        } else {
          state_cost_edarv[1] <- pop_state_on_tx_hcc[1] * drug_params$iv_edarv_initial
          if (n_rows > 1) {
            state_cost_edarv[2:n_rows] <- pop_state_on_tx_hcc[2:n_rows] * drug_params$iv_edarv_monthly
          }
        }

        state_cost_rilu <- pop_state_total_hcc * drug_params$rilu_monthly
        trace_df[[paste0("Drug_Cost_", state)]] <- (state_cost_edarv + state_cost_rilu) * discount
      }
    } else {
      # When IV switch is "Off" (iv_prop = 1): Use oral Edarvone for everyone
      if (iv_prop == 1) {
        # Initial costs at t=0 ONLY (no monthly cost at t=0)
        cost_edarv[1] <- pop_on_tx[1] * drug_params$edarv_initial

        # Monthly costs starting from t=1 onwards (not t=0)
        if (n_rows > 1) {
          cost_edarv[2:n_rows] <- pop_on_tx[2:n_rows] * drug_params$edarv_monthly
        }
      } else {
        # When IV switch is "On" (iv_prop < 1): Only iv_prop % get IV Edarvone, rest get nothing
        # Initial costs at t=0 ONLY (no monthly cost at t=0)
        cost_edarv[1] <- pop_on_tx[1]  * drug_params$iv_edarv_initial

        # Monthly costs starting from t=1 onwards (not t=0)
        if (n_rows > 1) {
          cost_edarv[2:n_rows] <- pop_on_tx[2:n_rows]  * drug_params$iv_edarv_monthly
        }
      }

      # Riluzole monthly cost at all periods including t=0
      cost_rilu <- pop_on_tx * drug_params$rilu_monthly

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_on_tx <- trace_df[[paste0(state, "_OnTx")]]
        pop_state_total <- trace_df[[paste0(state, "_Total")]]

        state_cost_edarv <- numeric(n_rows)
        state_cost_rilu <- numeric(n_rows)

        if (iv_prop == 1) {
          state_cost_edarv[1] <- pop_state_on_tx[1] * drug_params$edarv_initial
          if (n_rows > 1) {
            state_cost_edarv[2:n_rows] <- pop_state_on_tx[2:n_rows] * drug_params$edarv_monthly
          }
        } else {
          state_cost_edarv[1] <- pop_state_on_tx[1] * drug_params$iv_edarv_initial
          if (n_rows > 1) {
            state_cost_edarv[2:n_rows] <- pop_state_on_tx[2:n_rows] * drug_params$iv_edarv_monthly
          }
        }

        state_cost_rilu <- pop_state_on_tx * drug_params$rilu_monthly
        trace_df[[paste0("Drug_Cost_", state)]] <- (state_cost_edarv + state_cost_rilu) * discount
      }
    }

    # Store individual components in trace
    trace_df$drug_cost_edarv <- cost_edarv * discount
    trace_df$drug_cost_rilu <- cost_rilu * discount
    trace_df$drug_cost <- (cost_edarv + cost_rilu) * discount



  } else if (params$tx_group == "Hypothetical") {
    # Hypothetical: One-time cost at t=0 for those who initiated treatment
    # Plus ongoing Riluzole cost ONLY for patients who did NOT receive hypothetical drug (OffTx)

    # Get allowed initiation stages (default to K1, K2, K3 if not specified)
    allowed_stages <- if(!is.null(params$hyp_tx_initiation_stages)) {
      params$hyp_tx_initiation_stages
    } else {
      c("K1", "K2", "K3")
    }

    # Calculate populations
    pop_on_tx_total <- rowSums(trace_df[, paste0(eligible_states, "_OnTx")])
    pop_off_tx_total <- rowSums(trace_df[, paste0(eligible_states, "_OffTx")])
    pop_total <- rowSums(trace_df[, paste0(eligible_states, "_Total")])

    # Initialize cost vectors
    cost_hyp_tx <- numeric(n_rows)
    cost_hyp_initiation <- numeric(n_rows)
    cost_rilu <- numeric(n_rows)

    # Get treatment frequency (default to one-time if not specified)
    tx_frequency <- if(!is.null(params$hyp_tx_frequency)) {
      params$hyp_tx_frequency
    } else {
      "one_time"
    }

    # Get Riluzole inclusion flag (default to TRUE if not specified for backward compatibility)
    include_riluzole <- if(!is.null(params$hyp_include_riluzole)) {
      params$hyp_include_riluzole
    } else {
      TRUE
    }

    # Initiation cost: Always applied at t=0 only for OnTx population
    cost_hyp_initiation[1] <- pop_on_tx_total[1] * drug_params$hyp_tx_initiation

    # Hypothetical drug: Apply cost based on frequency for OnTx population
    # (These are patients who initiated in allowed stages)
    # Headache cost: probability * cost, applied when drug is administered
    # Immunotherapy cost: applied when CRISPR is administered
    headache_cost_per_admin <- drug_params$p_headache * drug_params$c_headache
    cost_per_admin <- drug_params$hyp_tx_cost + headache_cost_per_admin + drug_params$c_immunotherapy

    if (tx_frequency == "one_time") {
      # One-time cost at t=0 only
      cost_hyp_tx[1] <- pop_on_tx_total[1] * cost_per_admin
    } else if (tx_frequency == "monthly") {
      # Apply cost every month (all cycles)
      cost_hyp_tx <- pop_on_tx_total * cost_per_admin
    } else if (tx_frequency == "quarterly") {
      # Apply cost every 3 months (cycles 1, 4, 7, 10, ...)
      quarterly_cycles <- seq(1, n_rows, by = 3)
      cost_hyp_tx[quarterly_cycles] <- pop_on_tx_total[quarterly_cycles] * cost_per_admin
    } else if (tx_frequency == "biannual") {
      # Apply cost every 6 months (cycles 1, 7, 13, 19, ...)
      biannual_cycles <- seq(1, n_rows, by = 6)
      cost_hyp_tx[biannual_cycles] <- pop_on_tx_total[biannual_cycles] * cost_per_admin
    }

    # Riluzole: Monthly cost ONLY for OffTx patients (those who did NOT receive hypothetical drug)
    # Only apply if user selected to include Riluzole costs
    if (include_riluzole) {
      cost_rilu <- pop_off_tx_total * drug_params$rilu_monthly
    } else {
      cost_rilu <- numeric(n_rows)  # Zero cost if Riluzole not included
    }

    # Total drug cost (includes initiation cost)
    trace_df$drug_cost <- (cost_hyp_initiation + cost_hyp_tx + cost_rilu) * discount
    trace_df$drug_cost_rilu <- cost_rilu * discount

    # Calculate drug costs by state
    for(state in eligible_states) {
      pop_state_on_tx <- trace_df[[paste0(state, "_OnTx")]]
      pop_state_off_tx <- trace_df[[paste0(state, "_OffTx")]]
      pop_state_total <- trace_df[[paste0(state, "_Total")]]

      state_cost_hyp <- numeric(n_rows)
      state_cost_hyp_initiation <- numeric(n_rows)
      state_cost_rilu <- numeric(n_rows)

      # Hypothetical drug: Only charge if this state is in allowed initiation stages
      # Apply cost based on frequency for OnTx population
      if(state %in% allowed_stages) {
        # Initiation cost: Always applied at t=0 only
        state_cost_hyp_initiation[1] <- pop_state_on_tx[1] * drug_params$hyp_tx_initiation

        if (tx_frequency == "one_time") {
          # One-time cost at t=0 only
          state_cost_hyp[1] <- pop_state_on_tx[1] * cost_per_admin
        } else if (tx_frequency == "monthly") {
          # Apply cost every month (all cycles)
          state_cost_hyp <- pop_state_on_tx * cost_per_admin
        } else if (tx_frequency == "quarterly") {
          # Apply cost every 3 months (cycles 1, 4, 7, 10, ...)
          quarterly_cycles <- seq(1, n_rows, by = 3)
          state_cost_hyp[quarterly_cycles] <- pop_state_on_tx[quarterly_cycles] * cost_per_admin
        } else if (tx_frequency == "biannual") {
          # Apply cost every 6 months (cycles 1, 7, 13, 19, ...)
          biannual_cycles <- seq(1, n_rows, by = 6)
          state_cost_hyp[biannual_cycles] <- pop_state_on_tx[biannual_cycles] * cost_per_admin
        }
      }

      # Riluzole: Charge ONLY for OffTx patients in this state (those who did NOT receive hypothetical drug)
      # Only apply if user selected to include Riluzole costs
      if (include_riluzole) {
        state_cost_rilu <- pop_state_off_tx * drug_params$rilu_monthly
      } else {
        state_cost_rilu <- numeric(n_rows)  # Zero cost if Riluzole not included
      }

      # Total drug cost for this state (includes initiation cost)
      trace_df[[paste0("Drug_Cost_", state)]] <- (state_cost_hyp_initiation + state_cost_hyp + state_cost_rilu) * discount
    }

  } else {
    # Control (Riluzole only)
    pop_total <- rowSums(trace_df[, paste0(eligible_states, "_Total")])

    # Apply half-cycle correction if requested
    if (use_hcc) {
      pop_total_hcc <- (pop_total + c(pop_total[-1], pop_total[length(pop_total)])) / 2
      cost_rilu <- pop_total_hcc * drug_params$rilu_monthly

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_total <- trace_df[[paste0(state, "_Total")]]
        pop_state_total_hcc <- (pop_state_total + c(pop_state_total[-1], pop_state_total[length(pop_state_total)])) / 2
        state_cost_rilu <- pop_state_total_hcc * drug_params$rilu_monthly
        trace_df[[paste0("Drug_Cost_", state)]] <- state_cost_rilu * discount
      }
    } else {
      cost_rilu <- pop_total * drug_params$rilu_monthly

      # Calculate drug costs by state
      for(state in eligible_states) {
        pop_state_total <- trace_df[[paste0(state, "_Total")]]
        state_cost_rilu <- pop_state_total * drug_params$rilu_monthly
        trace_df[[paste0("Drug_Cost_", state)]] <- state_cost_rilu * discount
      }
    }

    # Store individual component in trace
    trace_df$drug_cost_rilu <- cost_rilu * discount
    trace_df$drug_cost <- cost_rilu * discount
  }
  
  trace_df$total_cost <- trace_df$recurring_cost + trace_df$trans_cost + trace_df$drug_cost
  
  # --- Totals ---
  # Calculate patient and caregiver QALYs separately for reporting
  patient_QALYs <- 0
  caregiver_QALYs <- 0

  for(st in qaly_cost_states) {
    patient_QALYs <- patient_QALYs + sum(trace_df[[paste0("QALY_", st)]])
  }

  # Sum caregiver QALYs (will be 0 if not societal perspective)
  caregiver_QALYs <- sum(trace_df$caregiver_QALYs, na.rm = TRUE)

  # For societal perspective, total QALYs include both patient and caregiver
  # For payer perspective, total QALYs are just patient QALYs
  total_QALYs <- if(!is.null(perspective) && perspective == "S") {
    patient_QALYs + caregiver_QALYs
  } else {
    patient_QALYs
  }

  out <- list(
    Total_Cost = sum(trace_df$total_cost),
    Total_QALY = total_QALYs / 12,  # Convert from monthly to annual
    Patient_QALY = patient_QALYs / 12,  # Convert from monthly to annual
    Caregiver_QALY = caregiver_QALYs / 12,  # Convert from monthly to annual
    Total_LY   = sum(trace_df$cycle_LYs) / 12,  # Convert from monthly to annual
    Trace      = trace_df
  )

  # Expand per-state totals for UI
  for(st in qaly_cost_states) {
    out[[paste0("QALY_", st)]] <- sum(trace_df[[paste0("QALY_", st)]]) / 12  # Convert from monthly to annual
    out[[paste0("LY_", st)]] <- sum(trace_df[[paste0("LY_", st)]]) / 12  # Convert from monthly to annual
    out[[paste0("Rec_Cost_", st)]] <- sum(trace_df[[paste0("Rec_Cost_", st)]])
  }

  return(out)
}

run_model_wrapper <- function(params, static_data, use_hcc, group_option) {

  # Generate Matrices
  tx_mat <- transition_matrix_creator(static_data$trans_probs, params$hr_tx_progression, params$hr_tx_4a_4b, params$hr_tx_death, FALSE, params$rr_tx_progression, params$rr_tx_death, params$tx_benefit_tx, params$iv_use, "Hypothetical")

  # Placeholder matrices (use Placeholder parameters instead of AMX)
  # Check if we should delay HR/RR application for Placeholder
  if (!is.null(params$placeholder_delay_hr_rr) && params$placeholder_delay_hr_rr == TRUE) {
    # Create two matrices: one without HR/RR (for first year) and one with HR/RR (after first year)
    Placeholder_mat_no_effect <- transition_matrix_creator(static_data$trans_probs, 1, 1, 1, FALSE, 1, 1, params$tx_benefit_placeholder, params$iv_use, "Placeholder")
    Placeholder_mat <- transition_matrix_creator(static_data$trans_probs, params$hr_placeholder_progression, params$hr_placeholder_4a_4b, params$hr_placeholder_death, FALSE, params$rr_placeholder_progression, params$rr_placeholder_death, params$tx_benefit_placeholder, params$iv_use, "Placeholder")
  } else {
    # Standard behavior: apply HR/RR from the beginning
    Placeholder_mat <- transition_matrix_creator(static_data$trans_probs, params$hr_placeholder_progression, params$hr_placeholder_4a_4b, params$hr_placeholder_death, FALSE, params$rr_placeholder_progression, params$rr_placeholder_death, params$tx_benefit_placeholder, params$iv_use, "Placeholder")
    Placeholder_mat_no_effect <- NULL
  }

  # For backward compatibility with 4-state logic, keep AMX_IV_on and AMX_IV_off names
  # but use Placeholder parameters
  AMX_IV_on_mat <- Placeholder_mat
  AMX_IV_off_mat <- Placeholder_mat

  edarv_mat <- transition_matrix_creator(static_data$trans_probs, params$hr_edarv_progression, params$hr_edarv_4a_4b, params$hr_edarv_death, FALSE, FALSE, params$rr_edarv_death, params$tx_benefit_edarv, params$iv_use, "Edarvone")

  control_mat <- transition_matrix_creator(static_data$trans_probs, params$hr_control_progression, params$hr_control_4a_4b, params$hr_control_death, FALSE, params$rr_control_progression, params$rr_control_death, params$tx_benefit_control, params$iv_use, "Control")
  
  #print(tx_mat)
  #print(AMX_IV_on_mat)
  #print(AMX_IV_off_mat)
  #print(edarv_mat)
  #print(control_mat)

  markov_matrices_list <- list(
    Hypothetical = tx_mat,
    Placeholder = Placeholder_mat,
    Placeholder_no_effect = Placeholder_mat_no_effect,  # Matrix without HR/RR for first year
    AMX_IV_on = AMX_IV_on_mat,
    AMX_IV_off = AMX_IV_off_mat,
    Edarvone = edarv_mat,
    Control = control_mat
  )
  
  # Discontinuation Logic Setup
  p_disc <- switch(params$tx_group,
                   "Hypothetical" = params$p_disc_tx,
                   "Placeholder" = params$p_disc_placeholder,
                   "Edarvone" = params$p_disc_edarv,
                   "Control" = params$p_disc_control,
                   0)

  # IV/Edarvone Discontinuation (Only relevant for Placeholder group logic)
  p_disc_iv <- if(params$tx_group == "Placeholder") params$p_disc_edarv else 0

  baseline_use_list <- list(
    Hypothetical = 1,
    AMX_IV_on = params$iv_use,
    Edarvone = params$iv_use,
    Control = 1
  )
  
  # Get hypothetical treatment initiation stages
  hyp_init_stages <- if(!is.null(params$hyp_tx_initiation_stages)) {
    params$hyp_tx_initiation_stages
  } else {
    c("K1", "K2", "K3")
  }

  trace_df <- run_markov_discontinuation(
    markov_matrix = markov_matrices_list,
    prob_discontinuation = p_disc,
    prob_discontinuation_iv = p_disc_iv, # Pass secondary disc prob
    baseline_use = baseline_use_list,
    life_table = static_data$life_table,
    initial_input_distribution = static_data$init_dist,
    min_age = params$min_age, max_age = params$max_age, cycle_length_units = "M",
    adj_life_table = params$lifetable_option, discount_rate = params$discount_rate,
    discontinue_4a_4b = params$drug_coverage,
    tx_group = params$tx_group,
    control_group = params$control_group,
    group_option = group_option,
    hyp_tx_initiation_stages = hyp_init_stages,
    placeholder_delay_hr_rr = if(!is.null(params$placeholder_delay_hr_rr)) params$placeholder_delay_hr_rr else FALSE
  )

  # print(group_option)




  # Prepare for outcomes
  mat_on_for_outcomes <- if (params$tx_group == "Placeholder") {
    Placeholder_mat
  } else {
    markov_matrices_list[[params$tx_group]]
  }
  markov_matrix_for_outcomes <- list(mat_on_for_outcomes, control_mat)
  
  current_costs <- if(!is.null(params$cost_vectors)) params$cost_vectors else static_data$cost_vectors
  current_utils <- if(!is.null(params$util_vectors)) params$util_vectors else static_data$util_vectors

  outcomes <- calculate_outcomes(trace_df, markov_matrix_for_outcomes, current_costs, current_utils,
                                 params, use_hcc = use_hcc, life_table = static_data$life_table,
                                 perspective = params$perspective, min_age = params$min_age)
  
  # Calculate Cost Breakdowns
  Recurring_Cost <- sum(outcomes$Trace$recurring_cost, na.rm = TRUE)
  Trans_Cost <- sum(outcomes$Trace$trans_cost, na.rm = TRUE)
  Drug_Cost <- sum(outcomes$Trace$drug_cost, na.rm = TRUE)

  # Calculate breakdown by state for transition costs
  Trans_Cost_K2 <- sum(outcomes$Trace$Trans_Cost_K2, na.rm = TRUE)
  Trans_Cost_K3 <- sum(outcomes$Trace$Trans_Cost_K3, na.rm = TRUE)
  Trans_Cost_K4a <- sum(outcomes$Trace$Trans_Cost_K4a, na.rm = TRUE)
  Trans_Cost_K4b <- sum(outcomes$Trace$Trans_Cost_K4b, na.rm = TRUE)
  Trans_Cost_Death <- sum(outcomes$Trace$Trans_Cost_Death, na.rm = TRUE)

  # Calculate breakdown by state for drug costs
  Drug_Cost_K1 <- sum(outcomes$Trace$Drug_Cost_K1, na.rm = TRUE)
  Drug_Cost_K2 <- sum(outcomes$Trace$Drug_Cost_K2, na.rm = TRUE)
  Drug_Cost_K3 <- sum(outcomes$Trace$Drug_Cost_K3, na.rm = TRUE)
  Drug_Cost_K4a <- sum(outcomes$Trace$Drug_Cost_K4a, na.rm = TRUE)
  Drug_Cost_K4b <- sum(outcomes$Trace$Drug_Cost_K4b, na.rm = TRUE)

  # Get caregiver QALY from outcomes
  Caregiver_QALY <- sum(outcomes$Trace$caregiver_QALYs, na.rm = TRUE) / 12  # Convert from monthly to annual
  # print(outcomes$Trace)
  if (group_option == "group1"){
    write.csv(outcomes$Trace, "trace.csv")

  }
  



  # Standardize Output
  out_list <- list(
    Cost = outcomes$Total_Cost,
    QALY = outcomes$Total_QALY,
    Patient_QALY = outcomes$Patient_QALY,
    Caregiver_QALY = Caregiver_QALY,
    LY = outcomes$Total_LY,
    trace = outcomes$Trace,
    Recurring_Cost = Recurring_Cost,
    Trans_Cost = Trans_Cost,
    Drug_Cost = Drug_Cost,
    Trans_Cost_K2 = Trans_Cost_K2,
    Trans_Cost_K3 = Trans_Cost_K3,
    Trans_Cost_K4a = Trans_Cost_K4a,
    Trans_Cost_K4b = Trans_Cost_K4b,
    Trans_Cost_Death = Trans_Cost_Death,
    Drug_Cost_K1 = Drug_Cost_K1,
    Drug_Cost_K2 = Drug_Cost_K2,
    Drug_Cost_K3 = Drug_Cost_K3,
    Drug_Cost_K4a = Drug_Cost_K4a,
    Drug_Cost_K4b = Drug_Cost_K4b
  )

  # Copy detailed state results
  for(n in names(outcomes)) {
    if(!n %in% names(out_list)) out_list[[n]] <- outcomes[[n]]
  }

  return(out_list)
}