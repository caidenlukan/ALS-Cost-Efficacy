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
  
  # Helper to extract value safely by name
  get_val <- function(var_name) {
    val <- cost_df[cost_df$name == var_name, 'Live']
    if(length(val) == 0) return(0) else return(val)
  }
  
  # Extract Recurring Health
  c_hrmstg1  <- get_val('c_hrmstg1'); c_srmstg1  <- get_val('c_srmstg1')
  c_hrmstg2  <- get_val('c_hrmstg2'); c_srmstg2  <- get_val('c_srmstg2')
  c_hrmstg3  <- get_val('c_hrmstg3'); c_srmstg3  <- get_val('c_srmstg3')
  c_hrmstg4a <- get_val('c_hrmstg4a'); c_srmstg4a <- get_val('c_srmstg4a')
  c_hrmstg4b <- get_val('c_hrmstg4b'); c_srmstg4b <- get_val('c_srmstg4b')
  
  # Extract Transitional Health
  c_htstg1   <- get_val('c_htstg1'); c_ststg1   <- get_val('c_ststg1')
  c_htstg2   <- get_val('c_htstg2'); c_ststg2   <- get_val('c_ststg2')
  c_htstg3   <- get_val('c_htstg3'); c_ststg3   <- get_val('c_ststg3')
  c_htstg4a  <- get_val('c_htstg4a'); c_ststg4a  <- get_val('c_ststg4a')
  c_htstg4b  <- get_val('c_htstg4b'); c_ststg4b  <- get_val('c_ststg4b')
  
  if (perspective == "P"){ # Normal / Payer
    list(
      recurring = c(K1=c_hrmstg1, K2=c_hrmstg2, K3=c_hrmstg3, K4a=c_hrmstg4a, K4b=c_hrmstg4b),
      transitional = c(K1=0, K2=c_htstg2, K3=c_htstg3, K4a=c_htstg4a, K4b=c_htstg4b)
    )
  } else { # Modified Societal
    list(
      recurring = c(
        K1 = c_hrmstg1 + c_srmstg1,
        K2 = c_hrmstg2 + c_srmstg2,
        K3 = c_hrmstg3 + c_srmstg3,
        K4a = c_hrmstg4a + c_srmstg4a,
        K4b = c_hrmstg4b + c_srmstg4b
      ),
      # UPDATED: Added societal transition costs (ststg) to match your logic
      transitional = c(
        K1 = c_htstg1 + c_ststg1, 
        K2 = c_htstg2 + c_ststg2,
        K3 = c_htstg3 + c_ststg3,
        K4a = c_htstg4a + c_ststg4a,
        K4b = c_htstg4b + c_ststg4b
      )
    )
  }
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

calculate_outcomes <- function(trace_df, markov_matrix, cost_vectors, utility_vectors) {
  
  # 1. Extract Vectors
  rc <- cost_vectors$recurring
  tc <- cost_vectors$transitional
  u  <- utility_vectors
  
  states <- c("K1", "K2", "K3", "K4a", "K4b")
  discount <- trace_df$Discount
  
  # 2. Calculate Utilities (QALYs)
  # Multiply state columns by utility weights and discount
  trace_df$cycle_QALYs <- (
    (trace_df$K1 * u["K1"]) + (trace_df$K2 * u["K2"]) + 
      (trace_df$K3 * u["K3"]) + (trace_df$K4a * u["K4a"]) + 
      (trace_df$K4b * u["K4b"])
  ) * discount
  
  # 3. Calculate Recurring Costs
  trace_df$recurring_cost <- (
    (trace_df$K1 * rc["K1"]) + (trace_df$K2 * rc["K2"]) + 
      (trace_df$K3 * rc["K3"]) + (trace_df$K4a * rc["K4a"]) + 
      (trace_df$K4b * rc["K4b"])
  ) * discount
  
  # 4. Calculate Transition Costs (The Complex Loop)
  n_rows <- nrow(trace_df)
  trans_cost_vec <- numeric(n_rows)
  
  # Pre-fetch matrix values to speed up loop
  m <- markov_matrix
  
  # Loop starts at 2 because we look at t-1
  for(i in 2:n_rows) {
    p_prev <- trace_df[i-1, ]
    
    # Logic preserved exactly from your snippet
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
  trace_df$total_cost <- trace_df$recurring_cost + trace_df$trans_cost
  
  # Sum results (adjust for cycle length if needed, assuming annual sums here)
  # Note: If cycle is Months, QALYs/Costs need to be divided by 12 usually. 
  # Assuming your inputs are per-cycle costs/utilities.
  
  total_cost <- sum(trace_df$total_cost)
  total_qaly <- sum(trace_df$cycle_QALYs)
  
  return(list(
    Total_Cost = total_cost,
    Total_QALY = total_qaly,
    Trace = trace_df # return trace if you want to inspect it
  ))
}

# ==============================================================================
# MODULE 3: The Master Wrapper (The Key for PSA/OWSA)
# ==============================================================================

run_model_wrapper <- function(params, static_data) {
  # params: A list containing values that change (HR, specific costs, utilities)
  # static_data: A list containing heavy dataframes (life table, raw transition probs)
  
  # 1. Generate Matrix
  mat <- transition_matrix_creator(
    transition_probs_df = static_data$trans_probs,
    hr_tx = params$hr,
    tx_benefit = params$tx_benefit, # or 1 if constant
    tx_group = params$tx_group
  )
  
  # 2. Run Trace
  trace <- run_markov(
    markov_matrix = mat,
    life_table = static_data$life_table,
    initial_input_distribution = static_data$init_dist,
    min_age = 20, max_age = 99, cycle_length_units = "M",
    adj_life_table = "Y", discount_rate = params$discount_rate
  )
  
  # 3. Get Economics
  # In a PSA, 'params' will contain the specific cost/utility values for this iteration.
  # If 'params' doesn't have them, fallback to static defaults.
  
  # Use passed cost vectors or defaults
  current_costs <- if(!is.null(params$cost_vectors)) params$cost_vectors else static_data$cost_vectors
  current_utils <- if(!is.null(params$util_vectors)) params$util_vectors else static_data$util_vectors
  
  outcomes <- calculate_outcomes(trace, mat, current_costs, current_utils)
  
  # Return simplified vector for PSA/OWSA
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



# 1. Define the Two Arms
params_control <- list(
  hr = 1,
  tx_benefit = 1,
  tx_group = "Control",
  discount_rate = 0.03
)

params_edarv <- list(
  hr = 0.66,
  tx_benefit = 0.35,
  tx_group = "Edarvone",
  discount_rate = 0.03
)


params_treatment <- list(
  hr = 0.5, # Base assumption for the drug
  tx_benefit = 1,
  tx_group = "Treatment",
  discount_rate = 0.03
)

# 2. Calculate Base Case ICER
res_c_base <- run_model_wrapper(params_control, my_static_data)
res_e_base <- run_model_wrapper(params_edarv, my_static_data)
res_t_base <- run_model_wrapper(params_treatment, my_static_data)

base_group <- "Edarvone"
if (base_group == "Edarvone"){
  res_c_base <- res_e_base
}

#This reflects the ICER between the treatment and the new
delta_c_base <- res_t_base["Cost"] - res_c_base["Cost"]
delta_q_base <- res_t_base["QALY"] - res_c_base["QALY"]
base_icer <- delta_c_base / delta_q_base

print(paste("Base Case ICER:", round(base_icer, 2)))

# ==============================================================================
# The OWSA
# ==============================================================================

# 3. Prepare Parameter Table (Costs, Utilities, and Treatment HR)
cost_df$Live <- cost_df$Default.cost
util_df$Live <- util_df$Default.utility
# Assuming cost_data and util_data are loaded
param_table <- bind_rows(
  cost_df %>% select(name, value = Live) %>% mutate(type = "cost"),
  util_df %>% select(name, value = Live) %>% mutate(type = "utility")
)

# Add the Treatment HR specifically (We vary the 0.5, not the control 1.0)
param_table <- bind_rows(
  param_table,
  data.frame(name = "Hazard Ratio (Tx)", value = 0.5, type = "hr_tx")
)

# Calculate +/- 20% (or 10%) ranges
param_table <- param_table %>%
  mutate(
    low_input = value * 0.8,  # Varying by 20% for better visibility
    high_input = value * 1.2
  ) %>%
  filter(value != 0) # Remove zero-cost items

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
    
    # Create temp copies
    t_costs <- cost_df
    t_utils <- util_df
    if (base_group == "Edarvone"){
      p_cont <- params_edarv
    } else {
      p_con <- params_control
    }
    
    p_treat <- params_treatment
    
    # Update the specific parameter
    if (p_type == "cost") {
      t_costs[t_costs$name == p_name, "Live"] <- input_val
    } else if (p_type == "utility") {
      t_utils[t_utils$name == p_name, "Live"] <- input_val
    } else if (p_type == "hr_tx") {
      p_treat$hr <- input_val # Only update Treatment HR
    }
    print(t_costs)
    # Clean Vectors
    # Note: We pass these vectors to BOTH arms (unless it's HR)
    current_cost_vecs <- clean_costs(t_costs, perspective = "P")
    current_util_vecs <- clean_utility(t_utils, perspective = "P")
    
    print(current_cost_vecs)
    # Assign vectors to params so run_model_wrapper uses them
    p_cont$cost_vectors <- current_cost_vecs
    p_cont$util_vectors <- current_util_vecs
    p_treat$cost_vectors <- current_cost_vecs
    p_treat$util_vectors <- current_util_vecs
    
    # Run Both Arms
    run_c <- run_model_wrapper(p_cont, my_static_data)
    run_t <- run_model_wrapper(p_treat, my_static_data)
    
    # Calc ICER
    d_cost <- run_t["Cost"] - run_c["Cost"]
    d_qaly <- run_t["QALY"] - run_c["QALY"]
    
    return(d_cost / d_qaly)
  }
  
  # --- Calculate for Low and High Inputs ---
  icer_low_input  <- calc_scenario_icer(row$low_input)
  icer_high_input <- calc_scenario_icer(row$high_input)
  print(p_name)
  print(row$low_input)
  print(icer_high_input)
  print(icer_low_input)
  
  # Store
  # We calculate range width for sorting the diagram later
  width <- abs(icer_high_input - icer_low_input)
  
  icer_results[i, ] <- c(p_name, icer_low_input, icer_high_input, width)
}

# Numeric conversion
icer_results$ICER_Low_Input <- as.numeric(icer_results$ICER_Low_Input)
icer_results$ICER_High_Input <- as.numeric(icer_results$ICER_High_Input)
icer_results$Range_Width <- as.numeric(icer_results$Range_Width)

print("Done.")


# 1. Filter Top 10 Drivers
top_icers <- icer_results %>%
  arrange(desc(Range_Width)) %>%
  head(10)

# 2. Organize Data for Plotting
# We need 'min_val' and 'max_val' specifically for geom_linerange
top_icers <- top_icers %>%
  rowwise() %>%
  mutate(
    min_val = min(ICER_Low_Input, ICER_High_Input),
    max_val = max(ICER_Low_Input, ICER_High_Input)
  )

# 3. Factor Reordering (so largest bar is at top)
top_icers$Parameter <- factor(top_icers$Parameter, 
                              levels = top_icers$Parameter[order(top_icers$Range_Width)])

# 4. Plot
ggplot(top_icers, aes(x = Parameter, ymin = min_val, ymax = max_val)) +
  # The Range Bars
  geom_linerange(size = 8, color = "steelblue", alpha = 0.7) +
  # The Base Case Line
  geom_hline(yintercept = base_icer, linetype = "dashed", color = "red", size = 1) +
  # Flip to horizontal
  coord_flip() +
  theme_minimal() +
  labs(title = "Tornado Diagram: ICER Sensitivity",
       subtitle = paste("Base Case ICER: $", format(round(base_icer,0), big.mark=","), "/QALY", sep=""),
       y = "ICER ($/QALY)",
       x = "Parameter") +
  scale_y_continuous(labels = scales::dollar_format()) +
  theme(axis.text.y = element_text(size = 10))


# ==============================================================================
# MODULE 4: Probabilistic Sensitivity Analysis (PSA)
# ==============================================================================

library(ggplot2)
library(scales)

# 1. Setup PSA Parameters
n_sim <- 100       # Number of simulations
set.seed(12345)     # For reproducibility
wtp_threshold <- 100000 # Willingness-to-pay threshold for plotting

print(paste("Initializing PSA with", n_sim, "iterations..."))

# ------------------------------------------------------------------------------
# A. Generate Probabilistic Inputs (Sampling)
# ------------------------------------------------------------------------------

# We create matrices to hold the sampled values for every iteration
# Rows = Iterations, Cols = Parameters

# --- Sample Costs (Gamma Distribution) ---
# We assume cost_df has 'Default.cost' (Mean) and 'se' columns.
# If 'se' is missing in your CSV, we will impute it as 20% of the mean for demonstration.
if(!"se" %in% colnames(cost_df)) {
  cost_df$se <- cost_df$Default.cost * 0.2 
  warning("SE not found in cost_df. Imputing SE as 20% of Mean.")
}

cost_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(cost_df))
colnames(cost_psa_matrix) <- cost_df$name

for (i in 1:nrow(cost_df)) {
  mu <- cost_df$Default.cost[i]
  sigma <- cost_df$se[i]
  
  # Handle zero costs or missing SE
  if (mu > 0 && sigma > 0) {
    
    params <- get_gamma_params(mu, sigma)
    cost_psa_matrix[, i] <- rgamma(n_sim, shape = params$shape, scale = params$scale)
  } else {
    cost_psa_matrix[, i] <- mu # Keep deterministic if 0 or no SE
  }
}



# --- Sample Utilities (Beta Distribution) ---
if(!"se" %in% colnames(util_df)) {
  util_df$se <- util_df$Default.utility * 0.1
  warning("SE not found in util_df. Imputing SE as 10% of Mean.")
}

util_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(util_df))
colnames(util_psa_matrix) <- util_df$name

for (i in 1:nrow(util_df)) {
  mu <- util_df$Default.utility[i]
  sigma <- util_df$se[i]
  
  # Beta requires 0 < mu < 1. If perfect health (1) or dead (0), keep deterministic
  if (mu > 0 && mu < 1 && sigma > 0) {
    # Check variance constraint for Beta
    if (sigma^2 < mu * (1 - mu)) {
      params <- get_beta_params(mu, sigma)
      util_psa_matrix[, i] <- rbeta(n_sim, shape1 = params$alpha, shape2 = params$beta)
    } else {
      util_psa_matrix[, i] <- mu # Variance too high, revert to mean
    }
  } else {
    util_psa_matrix[, i] <- mu
  }
}

# ------------------------------------------------------------------------------
# B. The PSA Simulation Loop
# ------------------------------------------------------------------------------

# Initialize Results Dataframe
psa_results <- data.frame(
  Iteration = 1:n_sim,
  Cost_Control = numeric(n_sim),
  QALY_Control = numeric(n_sim),
  Cost_Tx      = numeric(n_sim),
  QALY_Tx      = numeric(n_sim)
)

print("Running Simulations...")

# To optimize speed, we modify the dataframes inside the loop
# and use your existing 'clean_' functions and wrappers.

# Create temp DFs to avoid overwriting originals constantly
temp_cost_df <- cost_df
temp_util_df <- util_df

for (i in 1:n_sim) {
  if(i %% 100 == 0) print(paste("Iteration", i, "/", n_sim))
  
  # 1. Inject Sampled Values into the Dataframes
  # We map the sampled row 'i' back to the 'Live' column
  temp_cost_df$Live <- cost_psa_matrix[i, ]
  temp_util_df$Live <- util_psa_matrix[i, ]
  
  # 2. Create Vectors using your Clean functions
  current_cost_vecs <- clean_costs(temp_cost_df, perspective = "P")
  current_util_vecs <- clean_utility(temp_util_df, perspective = "P")
  
  # 3. Update Parameters List
  if (base_group == "Edarvone") {
    p_cont_psa <- params_edarv
  } else {
    p_cont_psa <- params_control
  }
  p_treat_psa <- params_treatment
  
  p_cont_psa$cost_vectors <- current_cost_vecs
  p_cont_psa$util_vectors <- current_util_vecs
  p_treat_psa$cost_vectors <- current_cost_vecs
  p_treat_psa$util_vectors <- current_util_vecs
  
  # 4. Run Model
  res_c <- run_model_wrapper(p_cont_psa, my_static_data)
  res_t <- run_model_wrapper(p_treat_psa, my_static_data)
  
  # 5. Store Results
  psa_results$Cost_Control[i] <- res_c["Cost"]
  psa_results$QALY_Control[i] <- res_c["QALY"]
  psa_results$Cost_Tx[i]      <- res_t["Cost"]
  psa_results$QALY_Tx[i]      <- res_t["QALY"]
}

# ------------------------------------------------------------------------------
# C. Calculate PSA Outcomes
# ------------------------------------------------------------------------------

psa_results <- psa_results %>%
  mutate(
    Delta_Cost = Cost_Tx - Cost_Control,
    Delta_QALY = QALY_Tx - QALY_Control,
    ICER = Delta_Cost / Delta_QALY,
    # Net Monetary Benefit at WTP threshold
    NMB = (Delta_QALY * wtp_threshold) - Delta_Cost
  )

# Summary Statistics
cat("\n--- PSA Summary Results ---\n")
cat("Mean Delta Cost: ", round(mean(psa_results$Delta_Cost), 2), "\n")
cat("Mean Delta QALY: ", round(mean(psa_results$Delta_QALY), 4), "\n")
cat("Prob. Cost Effective at $100k: ", round(mean(psa_results$NMB > 0) * 100, 2), "%\n")


# ------------------------------------------------------------------------------
# D. Visualization OPTION 1: Gives DELTA NMB
# ------------------------------------------------------------------------------

# 1. Cost-Effectiveness Plane (Scatterplot)
p_plane <- ggplot(psa_results, aes(x = Delta_QALY, y = Delta_Cost)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  # WTP Line (Slope = WTP)
  geom_abline(slope = wtp_threshold, intercept = 0, linetype = "dashed", color = "red") +
  annotate("text", x = max(psa_results$Delta_QALY)*0.8, 
           y = max(psa_results$Delta_QALY)*wtp_threshold, 
           label = paste("WTP = $", format(wtp_threshold, big.mark=",")), color="red") +
  labs(title = "Probabilistic Sensitivity Analysis (CE Plane)",
       subtitle = paste0(n_sim, " Iterations"),
       x = "Incremental QALYs",
       y = "Incremental Cost ($)") +
  theme_minimal() +
  scale_y_continuous(labels = dollar_format())

print(p_plane)

# 2. Cost-Effectiveness Acceptability Curve (CEAC)
wtp_range <- seq(0, 200000, by = 5000)
ceac_data <- data.frame(WTP = wtp_range, Probability = NA)

for(i in 1:length(wtp_range)) {
  wtp <- wtp_range[i]
  # Calculate NMB for this specific WTP
  nmb_iter <- (psa_results$Delta_QALY * wtp) - psa_results$Delta_Cost
  # Fraction of iterations where NMB > 0
  ceac_data$Probability[i] <- mean(nmb_iter > 0)
}

p_ceac <- ggplot(ceac_data, aes(x = WTP, y = Probability)) +
  geom_line(size = 1.5, color = "darkgreen") +
  labs(title = "Cost-Effectiveness Acceptability Curve (CEAC)",
       x = "Willingness to Pay ($/QALY)",
       y = "Probability of being Cost-Effectiveness") +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = percent_format()) +
  theme_minimal()

print(p_ceac)

# ------------------------------------------------------------------------------
# D. Visualization OPTION 2: Gives BOTH NMB's
# ------------------------------------------------------------------------------

wtp_range <- seq(0, 200000, by = 10000) # $0 to $200k in $10k steps
nmb_summary <- data.frame()

for(w in wtp_range) {
  # Calculate Mean NMB for this specific WTP threshold across all simulations
  mean_nmb_control <- mean((psa_results$QALY_Control * w) - psa_results$Cost_Control)
  mean_nmb_tx      <- mean((psa_results$QALY_Tx * w) - psa_results$Cost_Tx)
  
  # Bind Control Row
  nmb_summary <- rbind(nmb_summary, data.frame(
    WTP = w,
    Strategy = "Control",
    Mean_NMB = mean_nmb_control
  ))
  
  # Bind Treatment Row
  nmb_summary <- rbind(nmb_summary, data.frame(
    WTP = w,
    Strategy = "Treatment",
    Mean_NMB = mean_nmb_tx
  ))
}

# Plot 1: Expected NMB by WTP
# The strategy with the HIGHER line is the preferred strategy.
ggplot(nmb_summary, aes(x = WTP, y = Mean_NMB, color = Strategy)) +
  geom_line(size = 1.2) +
  scale_y_continuous(labels = dollar_format()) +
  scale_x_continuous(labels = dollar_format()) +
  scale_color_manual(values = c("Control" = "grey50", "Treatment" = "steelblue")) +
  labs(title = "Expected Net Monetary Benefit (NMB) by Strategy",
       subtitle = "The strategy with the highest NMB at a given WTP is preferred",
       x = "Willingness to Pay ($/QALY)",
       y = "Net Monetary Benefit ($)") +
  theme_minimal() +
  theme(legend.position = "bottom")


# This allows you to see the VARIANCE (Risk) of each strategy at a specific threshold.

target_wtp <- 100000 # Change this to 50000 or 150000 to test sensitivities

# Create a temporary dataframe for plotting
nmb_dist_df <- data.frame(
  Control = (psa_results$QALY_Control * target_wtp) - psa_results$Cost_Control,
  Treatment = (psa_results$QALY_Tx * target_wtp) - psa_results$Cost_Tx
)

# Melt for ggplot
nmb_dist_long <- melt(nmb_dist_df, variable.name = "Strategy", value.name = "NMB")

# Plot 2: Distribution Boxplot
ggplot(nmb_dist_long, aes(x = Strategy, y = NMB, fill = Strategy)) +
  geom_boxplot(alpha = 0.6, outlier.alpha = 0.1) +
  scale_y_continuous(labels = dollar_format()) +
  scale_fill_manual(values = c("Control" = "grey50", "Treatment" = "steelblue")) +
  labs(title = paste("Distribution of NMB at WTP =", dollar(target_wtp)),
       subtitle = "Boxplots show the spread (uncertainty) of results from the PSA",
       y = "Net Monetary Benefit ($)",
       x = "") +
  theme_minimal() +
  theme(legend.position = "none")

####CEAC CURVE
library(ggplot2)
library(scales)
library(reshape2) # You loaded this earlier, we use it for 'melt' if needed

# 1. Define WTP Range
wtp_range <- seq(0, 200000, by = 5000)

# 2. Initialize Data Frame
ceac_combined <- data.frame(
  WTP = numeric(),
  Strategy = character(),
  Probability = numeric(),
  stringsAsFactors = FALSE
)

print("Calculating Strategy Probabilities...")

for(w in wtp_range) {
  
  # Calculate NMB for every simulation
  nmb_control <- (psa_results$QALY_Control * w) - psa_results$Cost_Control
  nmb_tx      <- (psa_results$QALY_Tx * w)      - psa_results$Cost_Tx
  
  # Determine the Winner for each simulation
  # We create a logical vector: TRUE if Tx wins, FALSE if Control wins
  tx_wins <- nmb_tx > nmb_control
  
  # Calculate Probabilities
  prob_tx      <- mean(tx_wins)
  prob_control <- 1 - prob_tx # In a 2-arm model, they sum to 1
  
  # Append to Data Frame
  ceac_combined <- rbind(ceac_combined, 
                         data.frame(WTP = w, Strategy = "Control", Probability = prob_control),
                         data.frame(WTP = w, Strategy = "Treatment", Probability = prob_tx))
}

# 3. Plot
ggplot(ceac_combined, aes(x = WTP, y = Probability, color = Strategy)) +
  geom_line(size = 1.5) +
  
  # Colors: Grey for Control, Blue for Treatment
  scale_color_manual(values = c("Control" = "grey60", "Treatment" = "#3498db")) +
  
  # Formatting
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = percent_format(), limits = c(0,1), expand = c(0,0)) +
  
  # Add Reference Line at 50%
  geom_hline(yintercept = 0.5, linetype = "dotted", color = "black") +
  
  labs(title = "Cost-Effectiveness Acceptability Curve (CEAC)",
       subtitle = "Probability that each strategy is the optimal choice",
       x = "Willingness-to-Pay ($/QALY)",
       y = "Probability of Being Cost-Effective") +
  
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 10)
  )


# ==============================================================================
# MODULE 5: Value of Information Analysis (EVPI)
# ==============================================================================

library(ggplot2)
library(scales)

# 1. Define WTP Range
evpi_wtp_range <- seq(0, 200000, by = 5000)

# 2. Initialize Storage
evpi_results <- data.frame(
  WTP = numeric(),
  EVPI = numeric(),
  stringsAsFactors = FALSE
)

print("Calculating EVPI...")

# 3. Calculation Loop
for (w in evpi_wtp_range) {
  
  # A. Calculate NMB columns for every simulation at this WTP
  nmb_control_vec <- (psa_results$QALY_Control * w) - psa_results$Cost_Control
  nmb_tx_vec      <- (psa_results$QALY_Tx * w)      - psa_results$Cost_Tx
  
  # B. Calculate "Expected Value with Perfect Information"
  # Logic: If we knew the specific iteration was truth, we'd pick the max NMB of that row.
  # We then average those "perfect choices".
  # pmax compares the two vectors element-wise and takes the higher value.
  best_nmb_per_iter <- pmax(nmb_control_vec, nmb_tx_vec)
  expected_value_perfect_info <- mean(best_nmb_per_iter)
  
  # C. Calculate "Expected Value with Current Information"
  # Logic: Based on current data, we pick the strategy with the highest MEAN NMB.
  mean_nmb_control <- mean(nmb_control_vec)
  mean_nmb_tx      <- mean(nmb_tx_vec)
  max_expected_value_current <- max(mean_nmb_control, mean_nmb_tx)
  
  # D. EVPI = Difference
  val_evpi <- expected_value_perfect_info - max_expected_value_current
  
  # E. Store
  evpi_results <- rbind(evpi_results, data.frame(WTP = w, EVPI = val_evpi))
}

# 4. EVPI Per Patient Plot
p_evpi <- ggplot(evpi_results, aes(x = WTP, y = EVPI)) +
  geom_area(fill = "steelblue", alpha = 0.4) +
  geom_line(color = "steelblue", size = 1) +
  
  # Formatting
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  
  labs(title = "Expected Value of Perfect Information (EVPI)",
       subtitle = "Per-Patient value of resolving all uncertainty",
       x = "Willingness-to-Pay Threshold ($/QALY)",
       y = "EVPI ($)") +
  
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(p_evpi)

# ==============================================================================
# OPTIONAL: Population EVPI
# ==============================================================================
# Often requested to justify research grants.
# e.g., If the prevalence is 10,000 patients over the decision lifetime:

affected_population <- 10000 
evpi_results$Pop_EVPI <- evpi_results$EVPI * affected_population

p_pop_evpi <- ggplot(evpi_results, aes(x = WTP, y = Pop_EVPI)) +
  geom_line(color = "darkred", size = 1.2) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format(scale = 1e-6, suffix = "M")) + # Millions
  
  labs(title = paste0("Population EVPI (N = ", format(affected_population, big.mark=","), ")"),
       subtitle = "Total value of future research to society",
       x = "Willingness-to-Pay Threshold ($/QALY)",
       y = "Population EVPI ($ Millions)") +
  
  theme_minimal()

print(p_pop_evpi)










