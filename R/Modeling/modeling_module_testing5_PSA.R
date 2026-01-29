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
  # Ensure data fits Beta constraints
  if (mu <= 0 || mu >= 1) stop("Mean must be between 0 and 1 for Beta distribution")
  
  # Method of moments for Beta
  var <- se^2
  if (var >= mu * (1 - mu)) stop("Variance is too high for Beta distribution")
  
  v <- (mu * (1 - mu) / var) - 1
  alpha <- mu * v
  beta  <- (1 - mu) * v
  return(list(alpha = alpha, beta = beta))
}

clean_utility <- function(utility_df, perspective) {
  utility_df$Live <- utility_df$Default.utility
  # Returns a utility vector
  if (perspective == "P") {
    u_k1 <- utility_df[utility_df$name == 'u_k1', "Live"]
    u_k2 <- utility_df[utility_df$name == 'u_k2', "Live"]
    u_k3 <- utility_df[utility_df$name == 'u_k3', "Live"]
    u_k4a <- utility_df[utility_df$name == 'u_k4a', "Live"]
    u_k4b <- utility_df[utility_df$name == 'u_k4b', "Live"]
    
    # Return as a named vector
    return(c(
      K1 = u_k1,
      K2 = u_k2,
      K3 = u_k3,
      K4a = u_k4a,
      K4b = u_k4b
    ))
  } else {
    return(NULL)
  }
}
clean_costs <- function(cost_df, perspective = "P"){
  
  cost_df$Live <- ifelse(
    is.na(cost_df$Live),
    cost_df$Default.cost,
    cost_df$Live
  )
  
  get_val <- function(var_name) {
    val <- cost_df[cost_df$name == var_name, 'Live']
    if(length(val) == 0) return(0) else return(val)
  }
  
  # --- Existing Health State Costs ---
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
  
  # --- NEW: Drug & Discontinuation Inputs ---
  hyp_tx_cost   <- get_val('hyp_tx_cost')
  rilu_monthly  <- get_val('rilu_monthly')
  edarv_monthly <- get_val('edarv_monthly')
  # Note: p_disc might be in cost_df or separate. Assuming it's in cost_df for PSA purposes.
  p_disc        <- get_val('p_discontinuation') 
  
  # Prepare Health State Vectors
  if (perspective == "P"){ 
    rec_vec <- c(K1=c_hrmstg1, K2=c_hrmstg2, K3=c_hrmstg3, K4a=c_hrmstg4a, K4b=c_hrmstg4b)
    trans_vec <- c(K1=0, K2=c_htstg2, K3=c_htstg3, K4a=c_htstg4a, K4b=c_htstg4b)
  } else { 
    rec_vec <- c(
      K1 = c_hrmstg1 + c_srmstg1, K2 = c_hrmstg2 + c_srmstg2,
      K3 = c_hrmstg3 + c_srmstg3, K4a = c_hrmstg4a + c_srmstg4a,
      K4b = c_hrmstg4b + c_srmstg4b
    )
    trans_vec <- c(
      K1 = c_htstg1 + c_ststg1, K2 = c_htstg2 + c_ststg2,
      K3 = c_htstg3 + c_ststg3, K4a = c_htstg4a + c_ststg4a,
      K4b = c_htstg4b + c_ststg4b
    )
  }
  
  # Return structured list including the new drug parameters
  return(list(
    recurring = rec_vec,
    transitional = trans_vec,
    drugs = list(
      hyp_tx_cost = hyp_tx_cost,
      rilu_monthly = rilu_monthly,
      edarv_monthly = edarv_monthly,
      p_disc = p_disc
    )
  ))
}

# ==============================================================================
# MODULE 1: Core Matrix & Trace Engines (Your existing logic, slightly cleaned)
# ==============================================================================

transition_matrix_creator <- function(transition_probs_df, hr_tx, tx_benefit, tx_group) {
  # Create a local copy to avoid modifying global objects
  tp <- transition_probs_df 
  
  tp$RateNTx <- -log(1 - tp$Probability)
  tp$RateTx  <- hr_tx * tp$RateNTx
  
  tp$ProbabilityNTx <- 1 - exp(-tp$RateNTx)
  
  
  if (tx_group != "Edarvone"){
    tx_benefit <- 1
  }
  
  tp$ProbabilityTx <- 1 - exp(-(tx_benefit * tp$RateTx + 
                                  (1 - tx_benefit) * tp$RateNTx))
  
  
  if (tx_group == "Control") {
    p_mat <- tapply(tp$ProbabilityNTx, list(tp$From, tp$To), sum, default = 0)
  }  else {
    p_mat <- tapply(tp$ProbabilityTx, list(tp$From, tp$To), sum, default = 0)
  }
  
  
  p_mat[is.na(p_mat)] <- 0
  desired_order <- c("K1", "K2", "K3", "K4a", "K4b", "D")
  p_mat <- p_mat[desired_order, desired_order]
  
  # Ensure row sums = 1
  for (i in rownames(p_mat)) {
    p_mat[i, i] <- 0 # Reset diagonal to Calc remaining
    other_sum <- sum(p_mat[i, ], na.rm = TRUE)
    p_mat[i, i] <- max(0, 1 - other_sum)
  }
  
  return(p_mat)
}

run_markov <- function(markov_matrix, life_table, initial_input_distribution, 
                       min_age, max_age, cycle_length_units = "M", 
                       adj_life_table = "Y", discount_rate = 0.03) {
  
  cycle_unit_to_years <- switch(cycle_length_units, "Y"=1, "M"=1/12, "W"=1/52, "D"=1/365, stop("Invalid Unit"))
  n_t <- ceiling((max_age - min_age) / cycle_unit_to_years)
  v_n <- colnames(markov_matrix)
  
  # Initialize Trace
  m_M <- matrix(0, nrow = n_t + 1, ncol = length(v_n) + 2, 
                dimnames = list(NULL, c("Age", "Discount", v_n)))
  
  m_M[, "Age"] <- min_age + (0:n_t) * cycle_unit_to_years
  m_M[, "Discount"] <- 1 / ((1 + discount_rate)^((0:n_t) * cycle_unit_to_years)) 
  m_M[1, v_n] <- initial_input_distribution
  
  # Pre-fetch mortality column
  lt_col <- switch(cycle_length_units, "Y"="Y", "M"="M", "W"="W", "D"="D", "Q2W"="Q2W", "Q3M"="Q3M", "Q6M"="Q6M")
  life_table$Prob_Death <- life_table[[lt_col]]
  
  # Simulation Loop
  current_mat <- markov_matrix # default
  
  for (t in 1:n_t) {
    current_age <- m_M[t, "Age"]
    
    # Background Mortality adjustment
    if(adj_life_table == "Y" && "D" %in% v_n) {
      lt_prob <- life_table$Prob_Death[which.min(abs(life_table$Age - current_age))]
      
      # Reset matrix for this cycle
      current_mat <- markov_matrix 
      
      for(state in rownames(current_mat)) {
        # If background mortality > disease specific mortality
        if(lt_prob > current_mat[state, "D"]) {
          rem_prob <- 1 - current_mat[state, "D"]
          if(rem_prob > 0) {
            scaler <- (1 - lt_prob) / rem_prob
            # Scale all non-death states
            targets <- setdiff(colnames(current_mat), "D")
            current_mat[state, targets] <- current_mat[state, targets] * scaler
            current_mat[state, "D"] <- lt_prob
          }
        }
      }
    }
    m_M[t + 1, v_n] <- m_M[t, v_n] %*% current_mat
  }
  return(as.data.frame(m_M))
}


# ==============================================================================
# MODULE 2: The Economic Engine (Encapsulating your Cost Loop)
# ==============================================================================
calculate_outcomes <- function(trace_df, markov_matrix, cost_vectors, utility_vectors, 
                               params, use_hcc = TRUE) {
  
  # 1. Extract Vectors
  rc <- cost_vectors$recurring
  tc <- cost_vectors$transitional
  drug_params <- cost_vectors$drugs
  u  <- utility_vectors
  
  discount <- trace_df$Discount
  
  # 2. Calculate QALYs
  trace_df$cycle_QALYs <- (
    (trace_df$K1 * u["K1"]) + (trace_df$K2 * u["K2"]) + 
      (trace_df$K3 * u["K3"]) + (trace_df$K4a * u["K4a"]) + 
      (trace_df$K4b * u["K4b"])
  ) * discount
  
  # 3. Calculate Recurring Health State Costs
  trace_df$recurring_cost <- (
    (trace_df$K1 * rc["K1"]) + (trace_df$K2 * rc["K2"]) + 
      (trace_df$K3 * rc["K3"]) + (trace_df$K4a * rc["K4a"]) + 
      (trace_df$K4b * rc["K4b"])
  ) * discount
  
  # 4. Calculate Transition Costs
  n_rows <- nrow(trace_df)
  trans_cost_vec <- numeric(n_rows)
  m <- markov_matrix
  
  for(i in 2:n_rows) {
    p_prev <- trace_df[i-1, ]
    
    cost_to_k2 <- p_prev$K1 * tc["K2"] * m["K1","K2"]
    
    cost_to_k3 <- (p_prev$K1 * (tc["K2"] + tc["K3"]) * m["K1", "K3"]) + 
      (p_prev$K2 * (tc["K3"]) * m["K2", "K3"])
    
    cost_to_k4a <- (p_prev$K1 * (tc["K2"] + tc["K3"] + tc["K4a"]) * m["K1", "K4a"]) + 
      (p_prev$K2 * (tc["K3"] + tc["K4a"]) * m["K2", "K4a"]) + 
      (p_prev$K3 * (tc["K4a"]) * m["K3", "K4a"])
    
    cost_to_k4b <- (p_prev$K1 * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"]) * m["K1", "K4b"]) + 
      (p_prev$K2 * (tc["K3"] + tc["K4a"] + tc["K4b"]) * m["K2", "K4b"]) + 
      (p_prev$K3 * (tc["K4a"] + tc["K4b"]) * m["K3", "K4b"]) +
      (p_prev$K4a * (tc["K4b"]) * m["K4a", "K4b"])
    
    trans_cost_vec[i] <- (cost_to_k2 + cost_to_k3 + cost_to_k4a + cost_to_k4b) * discount[i]
  }
  trace_df$trans_cost <- trans_cost_vec
  
  # ============================================================================
  # 5. NEW: Drug Costing Module (3-Branch Logic)
  # ============================================================================
  
  # A. Define Eligible Population (Based on Coverage Switch)
  cov_setting <- if(!is.null(params$drug_coverage)) params$drug_coverage else "Stages_1_4b"
  
  if (cov_setting == "Stages_1_3") {
    trace_df$drug_eligible_pop <- trace_df$K1 + trace_df$K2 + trace_df$K3
  } else {
    trace_df$drug_eligible_pop <- trace_df$K1 + trace_df$K2 + trace_df$K3 + trace_df$K4a + trace_df$K4b
  }
  
  drug_cost_vec <- numeric(n_rows) # Initialize empty vector
  
  # B. BRANCH 1: CONTROL (Riluzole Only)
  if (params$tx_group == "Control") {
    
    # Simple monthly cost for everyone in eligible states
    drug_cost_vec <- trace_df$drug_eligible_pop * drug_params$rilu_monthly
    
    
    # C. BRANCH 2: edarvone (edarvone + Riluzole w/ Discontinuation)
  } else if (params$tx_group == "edarvone") {
    
    # 1. Calculate Adherence Decay (100%, 95%, 90%...)
    cycle_num <- 0:(n_rows - 1)
    prop_adherent <- (1 - drug_params$p_disc) ^ cycle_num
    
    # 2. edarvone Cost (Only for the adherent portion)
    cost_edarvone <- (trace_df$drug_eligible_pop * prop_adherent) * drug_params$edarv_monthly
    
    # 3. Riluzole Cost (Everyone eligible gets this, even if they quit edarvone)
    cost_riluzole  <- trace_df$drug_eligible_pop * drug_params$rilu_monthly
    
    drug_cost_vec <- cost_edarvone + cost_riluzole
    
    
    # D. BRANCH 3: HYPOTHETICAL (One-Time Cost Only)
  } else if (params$tx_group == "Hypothetical") {
    
    # We apply the cost ONLY at the very first cycle (row 1)
    # Applied to the eligible population present at t=0
    
    one_time_cost <- numeric(n_rows)
    # Cost = Pop at t=0 * Cost Per Patient
    one_time_cost[1] <- trace_df$drug_eligible_pop[1] * drug_params$hyp_tx_cost
    
    drug_cost_vec <- one_time_cost
    
    # NOTE: If this arm ALSO gets Riluzole background, uncomment the line below:
    # drug_cost_vec <- drug_cost_vec + (trace_df$drug_eligible_pop * drug_params$rilu_monthly)
  }
  
  # Apply Discounting to the calculated vector
  trace_df$drug_cost <- drug_cost_vec * discount
  
  # ============================================================================
  
  # 6. Total Costs
  trace_df$total_cost <- trace_df$recurring_cost + trace_df$trans_cost + trace_df$drug_cost
  use_hcc = FALSE
  # Apply Half-Cycle Correction if enabled
  if (use_hcc) {
    # For recurring costs and QALYs, we take the full sum and subtract half of the
    # first and last cycle's values. This is more robust than other methods.
    n_rows <- nrow(trace_df)
    
    total_qaly <- sum(trace_df$cycle_QALYs) - 0.5 * (trace_df$cycle_QALYs[1] + trace_df$cycle_QALYs[n_rows])
    total_recurring_cost <- sum(trace_df$recurring_cost) - 0.5 * (trace_df$recurring_cost[1] + trace_df$recurring_cost[n_rows])
    total_drug_cost <- sum(trace_df$drug_cost) - 0.5 * (trace_df$drug_cost[1] + trace_df$drug_cost[n_rows])
    total_transition_cost <- sum(trace_df$trans_cost) # Transitions happen between cycles, no HCC needed.
    
  } else {
    total_transition_cost <- sum(trace_df$trans_cost)
    total_drug_cost <- sum(trace_df$drug_cost)
    total_recurring_cost <- sum(trace_df$recurring_cost)
    total_qaly <- sum(trace_df$cycle_QALYs)
  }
  
  #print(params$tx_group)
  #print(trace_df$drug_cost)
  total_cost <- total_recurring_cost + total_transition_cost + total_drug_cost
  return(list(
    Total_Recurring_Cost = total_recurring_cost, 
    Total_Trans_Cost = total_transition_cost, 
    Total_Drug_Cost = total_drug_cost, 
    Total_Cost = total_cost,
    Total_QALY = total_qaly,
    Trace = trace_df
  ))
}


# ==============================================================================
# MODULE 3: The Master Wrapper (The Key for PSA/OWSA)
# ==============================================================================
run_model_wrapper <- function(params, static_data) {
  
  # 1. Generate Matrix
  mat <- transition_matrix_creator(
    transition_probs_df = static_data$trans_probs,
    hr = params$hr,
    tx_benefit = params$tx_benefit, 
    tx_group = params$tx_group
  )
  
  # 2. Run Trace
  trace <- run_markov(
    markov_matrix = mat,
    life_table = static_data$life_table,
    initial_input_distribution = static_data$init_dist,
    min_age = 65, max_age = 99, cycle_length_units = "M",
    adj_life_table = "Y", discount_rate = params$discount_rate
  )
  
  # 3. Get Economics
  current_costs <- if(!is.null(params$cost_vectors)) params$cost_vectors else static_data$cost_vectors
  current_utils <- if(!is.null(params$util_vectors)) params$util_vectors else static_data$util_vectors
  
  # UPDATED: We now pass 'params' to calculate_outcomes so it can see 
  # 'tx_group' and 'drug_coverage'
  # We also pass the HCC toggle, defaulting to TRUE
  outcomes <- calculate_outcomes(trace, mat, current_costs, current_utils, params, use_hcc = TRUE)
  
  return(c(Cost = outcomes$Total_Cost, QALY = outcomes$Total_QALY))
}
# ==============================================================================
# The Engine 
# ==============================================================================
# 1. Load Raw Files
source("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/R/Modeling/model_inputs.R")


lt_data <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/life_table.csv")
cost_df <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/cost_inputs.csv" ,header = TRUE)
util_df <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/utility_inputs.csv" ,header = TRUE)
# Assuming 'transition_probabilities' is loaded from your source file:

# 2. Prepare "Base Case" Vectors using your clean functions
base_costs <- clean_costs(cost_df, perspective = "P")
base_utils <- clean_utility(util_df, perspective = "P")
base_dist  <- c(0.211, 0.2798, 0.2513, 0.2141, 0.0438, 0)

# 3. Bundle into a "Static Data" Object
my_static_data <- list(
  life_table = lt_data,
  trans_probs = transition_probabilities, # From your sourced file
  init_dist = base_dist,
  cost_vectors = base_costs,
  util_vectors = base_utils
)




library(dplyr)
library(ggplot2)
library(scales)
library(reshape2)

# ==============================================================================
# 1. SETUP: Define Arms & Base Case
# ==============================================================================

# --- A. Define the 3 Potential Arms ---
params_control <- list(
  hr = 1,
  tx_benefit = 1,
  tx_group = "Control",
  drug_coverage = "Stages_1_4b",
  discount_rate = 0.03
)

params_edarv <- list(
  hr = 0.66,
  tx_benefit = 0.35,
  tx_group = "edarvone",
  drug_coverage = "Stages_1_4b",
  discount_rate = 0.03
)

params_treatment <- list(
  hr = 0.5, # Base assumption for Hypothetical drug
  tx_benefit = 1,
  tx_group = "Hypothetical",
  drug_coverage = "Stages_1_4b",
  discount_rate = 0.03
)

# --- B. Select Comparator Strategy ---
# TOGGLE THIS: "Control" or "edarvone"
base_group <- "Edarvone" 

# --- C. Run Deterministic Base Case ---
# Run all three for safety
res_c_run <- run_model_wrapper(params_control, my_static_data)
res_e_run <- run_model_wrapper(params_edarv, my_static_data)
res_t_run <- run_model_wrapper(params_treatment, my_static_data)

# Select the Base Object based on switch
if (base_group == "Edarvone"){
  res_base <- res_e_run
  # We also define a "params_base" for use in loops later
  params_base_def <- params_edarv
} else {
  res_base <- res_c_run
  params_base_def <- params_control
}

# Calculate Base ICER (Treatment - Base)
delta_c_base <- res_t_run["Cost"] - res_base["Cost"]
delta_q_base <- res_t_run["QALY"] - res_base["QALY"]
base_icer <- delta_c_base / delta_q_base

print(paste("Comparator:", base_group))
print(paste("Base Case ICER: $", format(round(base_icer, 0), big.mark=","), "/QALY", sep=""))

# ==============================================================================
# MODULE 3: One-Way Sensitivity Analysis (OWSA)
# ==============================================================================

# 1. Prepare Parameter Table
# Reset Live columns
cost_df$Live <- cost_df$Default.cost
util_df$Live <- util_df$Default.utility

param_table <- bind_rows(
  cost_df %>% select(name, value = Live) %>% mutate(type = "cost"),
  util_df %>% select(name, value = Live) %>% mutate(type = "utility")
)

# Add Treatment HR (Hypothetical)
param_table <- bind_rows(
  param_table,
  data.frame(name = "Hazard Ratio (Hypothetical)", value = params_treatment$hr, type = "hr_tx")
)

# Calculate +/- 20% ranges
param_table <- param_table %>%
  mutate(
    low_input = value * 0.8,
    high_input = value * 1.2
  ) %>%
  filter(value != 0)

icer_results <- data.frame(
  Parameter = character(),
  ICER_Low_Input = numeric(),
  ICER_High_Input = numeric(),
  Range_Width = numeric(),
  stringsAsFactors = FALSE
)

print("Running ICER Sensitivity Analysis...")

for(i in 1:nrow(param_table)) {
  
  row <- param_table[i, ]
  p_name <- row$name
  p_type <- row$type
  
  # Function to calculate ICER for a specific input value
  calc_scenario_icer <- function(input_val) {
    
    # Create temp copies of inputs
    t_costs <- cost_df
    t_utils <- util_df
    
    # Create temp copies of params
    # IMPORTANT: We load the definitions based on the 'base_group' switch
    if (base_group == "Edarvone"){
      p_base_loop <- params_edarv
    } else {
      p_base_loop <- params_control
    }
    p_treat_loop <- params_treatment
    
    # Update the specific parameter in the dataframes OR the params list
    if (p_type == "cost") {
      t_costs[t_costs$name == p_name, "Live"] <- input_val
    } else if (p_type == "utility") {
      t_utils[t_utils$name == p_name, "Live"] <- input_val
    } else if (p_type == "hr_tx") {
      p_treat_loop$hr <- input_val # Only update Hypothetical HR
    }
    
    # Clean Vectors (Apply the updated costs/utils to objects)
    current_cost_vecs <- clean_costs(t_costs, perspective = "P")
    current_util_vecs <- clean_utility(t_utils, perspective = "P")
    
    # Inject vectors into BOTH arms
    p_base_loop$cost_vectors  <- current_cost_vecs
    p_base_loop$util_vectors  <- current_util_vecs
    p_treat_loop$cost_vectors <- current_cost_vecs
    p_treat_loop$util_vectors <- current_util_vecs
    
    # Run Both Arms
    run_b <- run_model_wrapper(p_base_loop, my_static_data)
    run_t <- run_model_wrapper(p_treat_loop, my_static_data)
    
    # Calc ICER
    d_cost <- run_t["Cost"] - run_b["Cost"]
    d_qaly <- run_t["QALY"] - run_b["QALY"]
    
    return(d_cost / d_qaly)
  }
  
  # --- Calculate ---
  icer_low_input  <- calc_scenario_icer(row$low_input)
  icer_high_input <- calc_scenario_icer(row$high_input)
  
  # Store
  width <- abs(icer_high_input - icer_low_input)
  icer_results[i, ] <- c(p_name, icer_low_input, icer_high_input, width)
}

# Numeric conversion
icer_results$ICER_Low_Input <- as.numeric(icer_results$ICER_Low_Input)
icer_results$ICER_High_Input <- as.numeric(icer_results$ICER_High_Input)
icer_results$Range_Width <- as.numeric(icer_results$Range_Width)

# --- Plotting Tornado ---
top_icers <- icer_results %>% arrange(desc(Range_Width)) %>% head(10)
top_icers <- top_icers %>% rowwise() %>%
  mutate(min_val = min(ICER_Low_Input, ICER_High_Input),
         max_val = max(ICER_Low_Input, ICER_High_Input))

top_icers$Parameter <- factor(top_icers$Parameter, levels = top_icers$Parameter[order(top_icers$Range_Width)])

ggplot(top_icers, aes(x = Parameter, ymin = min_val, ymax = max_val)) +
  geom_linerange(size = 8, color = "steelblue", alpha = 0.7) +
  geom_hline(yintercept = base_icer, linetype = "dashed", color = "red", size = 1) +
  coord_flip() + theme_minimal() +
  labs(title = paste0("Tornado Diagram (Comparator: ", base_group, ")"),
       subtitle = paste("Base Case ICER: $", format(round(base_icer,0), big.mark=","), "/QALY", sep=""),
       y = "ICER ($/QALY)", x = "Parameter") +
  scale_y_continuous(labels = scales::dollar_format())


# ==============================================================================
# MODULE 4: Probabilistic Sensitivity Analysis (PSA)
# ==============================================================================

# 1. Setup PSA Parameters
n_sim <- 100        # Increase to 1000 for final run
set.seed(12345)     
wtp_threshold <- 100000 

print(paste("Initializing PSA with", n_sim, "iterations..."))

# --- A. Generate Probabilistic Inputs ---

# Check/Impute SE for Costs
if(!"se" %in% colnames(cost_df)) {
  cost_df$se <- cost_df$Default.cost * 0.2 
  warning("SE not found in cost_df. Imputed 20%.")
}

cost_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(cost_df))
colnames(cost_psa_matrix) <- cost_df$name

for (i in 1:nrow(cost_df)) {
  mu <- cost_df$Default.cost[i]
  sigma <- cost_df$se[i]
  if (mu > 0 && sigma > 0) {
    params <- get_gamma_params(mu, sigma)
    cost_psa_matrix[, i] <- rgamma(n_sim, shape = params$shape, scale = params$scale)
  } else {
    cost_psa_matrix[, i] <- mu 
  }
}

# Check/Impute SE for Utilities
if(!"se" %in% colnames(util_df)) {
  util_df$se <- util_df$Default.utility * 0.1
  warning("SE not found in util_df. Imputed 10%.")
}

util_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(util_df))
colnames(util_psa_matrix) <- util_df$name

for (i in 1:nrow(util_df)) {
  mu <- util_df$Default.utility[i]
  sigma <- util_df$se[i]
  if (mu > 0 && mu < 1 && sigma > 0) {
    if (sigma^2 < mu * (1 - mu)) {
      params <- get_beta_params(mu, sigma)
      util_psa_matrix[, i] <- rbeta(n_sim, shape1 = params$alpha, shape2 = params$beta)
    } else {
      util_psa_matrix[, i] <- mu 
    }
  } else {
    util_psa_matrix[, i] <- mu
  }
}

# --- B. The PSA Simulation Loop ---

# Initialize Results Dataframe (Renamed Control to Base for flexibility)
psa_results <- data.frame(
  Iteration = 1:n_sim,
  Cost_Base = numeric(n_sim), 
  QALY_Base = numeric(n_sim),
  Cost_Tx   = numeric(n_sim),
  QALY_Tx   = numeric(n_sim)
)

print("Running Simulations...")

temp_cost_df <- cost_df
temp_util_df <- util_df

for (i in 1:n_sim) {
  if(i %% 100 == 0) print(paste("Iteration", i, "/", n_sim))
  
  # 1. Inject Sampled Values
  temp_cost_df$Live <- cost_psa_matrix[i, ]
  temp_util_df$Live <- util_psa_matrix[i, ]
  
  # 2. Clean Vectors
  current_cost_vecs <- clean_costs(temp_cost_df, perspective = "P")
  current_util_vecs <- clean_utility(temp_util_df, perspective = "P")
  
  # 3. Update Parameters List
  # Logic: Check base_group to decide which parameters to load for the comparator
  if (base_group == "edarvone") {
    p_base_psa <- params_edarv
  } else {
    p_base_psa <- params_control
  }
  p_treat_psa <- params_treatment
  
  # Assign cost/utils to BOTH
  p_base_psa$cost_vectors  <- current_cost_vecs
  p_base_psa$util_vectors  <- current_util_vecs
  p_treat_psa$cost_vectors <- current_cost_vecs
  p_treat_psa$util_vectors <- current_util_vecs
  
  # 4. Run Model
  res_b <- run_model_wrapper(p_base_psa, my_static_data)
  res_t <- run_model_wrapper(p_treat_psa, my_static_data)
  
  # 5. Store Results
  psa_results$Cost_Base[i] <- res_b["Cost"]
  psa_results$QALY_Base[i] <- res_b["QALY"]
  psa_results$Cost_Tx[i]   <- res_t["Cost"]
  psa_results$QALY_Tx[i]   <- res_t["QALY"]
}

# --- C. Calculate Outcomes ---

psa_results <- psa_results %>%
  mutate(
    Delta_Cost = Cost_Tx - Cost_Base,
    Delta_QALY = QALY_Tx - QALY_Base,
    ICER = Delta_Cost / Delta_QALY,
    NMB = (Delta_QALY * wtp_threshold) - Delta_Cost
  )

# --- D. Visualizations ---

# 1. CE Plane
p_plane <- ggplot(psa_results, aes(x = Delta_QALY, y = Delta_Cost)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_abline(slope = wtp_threshold, intercept = 0, linetype = "dashed", color = "red") +
  labs(title = paste0("PSA (Comparator: ", base_group, ")"),
       subtitle = paste0(n_sim, " Iterations"),
       x = "Incremental QALYs", y = "Incremental Cost ($)") +
  theme_minimal() + scale_y_continuous(labels = dollar_format())
print(p_plane)

# 2. CEAC
wtp_range <- seq(0, 200000, by = 5000)
ceac_data <- data.frame(WTP = numeric(), Strategy = character(), Probability = numeric())

for(w in wtp_range) {
  # Calculate NMB for every simulation
  nmb_base <- (psa_results$QALY_Base * w) - psa_results$Cost_Base
  nmb_tx   <- (psa_results$QALY_Tx * w)   - psa_results$Cost_Tx
  
  tx_wins <- nmb_tx > nmb_base
  prob_tx <- mean(tx_wins)
  prob_base <- 1 - prob_tx
  
  ceac_data <- rbind(ceac_data, 
                     data.frame(WTP = w, Strategy = base_group, Probability = prob_base),
                     data.frame(WTP = w, Strategy = "Hypothetical", Probability = prob_tx))
}

p_ceac <- ggplot(ceac_data, aes(x = WTP, y = Probability, color = Strategy)) +
  geom_line(size = 1.5) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "CEAC", subtitle = paste("Comparator:", base_group)) +
  theme_minimal() + theme(legend.position = "bottom")
print(p_ceac)


# ==============================================================================
# MODULE 5: Value of Information Analysis (EVPI)
# ==============================================================================

# 1. Define WTP Range
evpi_wtp_range <- seq(0, 200000, by = 5000)
evpi_results <- data.frame(WTP = numeric(), EVPI = numeric())

print("Calculating EVPI...")

for (w in evpi_wtp_range) {
  
  # A. Calculate NMB columns for every simulation at this WTP
  nmb_base_vec <- (psa_results$QALY_Base * w) - psa_results$Cost_Base
  nmb_tx_vec   <- (psa_results$QALY_Tx * w)   - psa_results$Cost_Tx
  
  # B. Perfect Information (Max of each row, then mean)
  best_nmb_per_iter <- pmax(nmb_base_vec, nmb_tx_vec)
  expected_value_perfect_info <- mean(best_nmb_per_iter)
  
  # C. Current Information (Mean of each col, then max)
  mean_nmb_base <- mean(nmb_base_vec)
  mean_nmb_tx   <- mean(nmb_tx_vec)
  max_expected_value_current <- max(mean_nmb_base, mean_nmb_tx)
  
  # D. EVPI
  val_evpi <- expected_value_perfect_info - max_expected_value_current
  evpi_results <- rbind(evpi_results, data.frame(WTP = w, EVPI = val_evpi))
}

# 4. EVPI Plot
p_evpi <- ggplot(evpi_results, aes(x = WTP, y = EVPI)) +
  geom_area(fill = "steelblue", alpha = 0.4) +
  geom_line(color = "steelblue", size = 1) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "Expected Value of Perfect Information (EVPI)",
       subtitle = paste("Comparator:", base_group),
       x = "Willingness-to-Pay ($/QALY)", y = "EVPI ($)") +
  theme_minimal()

print(p_evpi)
