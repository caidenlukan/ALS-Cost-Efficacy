library(ggplot2)
#library(dampack)
library(dplyr)
library(scales)
#library(ellipse)
library(truncnorm)
library(reshape2)
library(tidyr)

life_table <- read.csv("ModelInputs/life_table.csv")
life_table <- life_table[life_table$Age <= 100, ]
#print(life_table)

transition_matrix_creator <- function(transition_probabilities, hr, tx_benefit, tx_group) {
  # Convert transition probabilities to rates
  transition_probabilities$RateNTx <- -log(1 - transition_probabilities$Probability)
  transition_probabilities$RateTx  <- hr * transition_probabilities$RateNTx
  
  # Convert back to probabilities
  transition_probabilities$ProbabilityNTx <- 1 - exp(-transition_probabilities$RateNTx)
  transition_probabilities$ProbabilityTx  <- 1 - exp(-(tx_benefit * transition_probabilities$RateTx + 
                                                         (1 - tx_benefit) * transition_probabilities$RateNTx))
  
  # Build transition matrix
  if (tx_group == "Control") {
    p_mat <- with(transition_probabilities,
                  tapply(Probability, list(From, To), sum, default = 0))
  } else {
    p_mat <- with(transition_probabilities,
                  tapply(ProbabilityTx, list(From, To), sum, default = 0))
  }
  
  p_mat[is.na(p_mat)] <- 0
  
  # Ensure proper order
  desired_order <- c("K1", "K2", "K3", "K4a", "K4b", "D")
  p_mat <- p_mat[desired_order, desired_order]
  
  p_mat <- round(p_mat, 4)
  # --- FIX: Recalculate "stay" probabilities ---
  for (i in rownames(p_mat)) {
    other_sum <- sum(p_mat[i, setdiff(colnames(p_mat), i)], na.rm = TRUE)
    p_mat[i, i] <- max(0, 1 - other_sum)  # ensure row sums to 1
  }
  p_mat <- round(p_mat, 4)
  return(p_mat)
}



run_markov <- function(markov_matrix, life_table, initial_input_distribution, 
                       min_age, max_age, time_frame_units = "Y", cycle_length_units = "M", 
                       proportion_female = 0.5, adj_life_table = "N", discount_rate = 0.03) { # Added discount_rate here
  
  # ---- Convert time units to fraction of a year ----
  # (Note: unit_to_years is defined but seemingly unused in your logic, 
  # relying on cycle_unit_to_years instead. Leaving as is.)
  unit_to_years <- switch(time_frame_units,
                          "Y"   = 1,
                          "M"   = 1/12,
                          "W"   = 1/52,
                          "D"   = 1/365,
                          "Q2W" = 2/52,
                          "Q3M" = 3/12,
                          "Q6M" = 6/12,
                          stop("Invalid time_frame_units"))
  
  cycle_unit_to_years <- switch(cycle_length_units,
                                "Y"   = 1,
                                "M"   = 1/12,
                                "W"   = 1/52,
                                "D"   = 1/365,
                                "Q2W" = 2/52,
                                "Q3M" = 3/12,
                                "Q6M" = 6/12,
                                stop("Invalid cycle_length_units"))
  
  # ---- Setup parameters ----
  n_t <- ceiling((max_age - min_age) / cycle_unit_to_years)
  n_s <- length(initial_input_distribution)
  v_n <- colnames(markov_matrix)
  
  # ---- Initialize Markov trace (FIXED) ----
  m_M <- matrix(0, 
                nrow = n_t + 1, 
                ncol = n_s + 2, # Changed from n_s + 1 to n_s + 2 (Age + Discount + States)
                dimnames = list(paste0("cycle_", 0:n_t), c("Age", "Discount", v_n))) # Added "Discount"
  
  m_M[, "Age"] <- min_age + (0:n_t) * cycle_unit_to_years
  
  # Calculate Discount based on the passed rate and cycle time
  m_M[, "Discount"] <- 1 / ((1 + discount_rate)^((0:n_t) * cycle_unit_to_years)) 
  
  m_M[1, v_n] <- initial_input_distribution
  
  
  life_table$Prob_Death <- switch(cycle_length_units,
                                  "Y"   = life_table$Y,    
                                  "M"   = life_table$M,    
                                  "W"   = life_table$W,    
                                  "D"   = life_table$D,    
                                  "Q2W" = life_table$Q2W,  
                                  "Q3M" = life_table$Q3M,  
                                  "Q6M" = life_table$Q6M,  
                                  stop("No matching mortality probability column")
  )
  
  # ---- Run Markov simulation ----
  for (t in 1:n_t) {
    current_age <- m_M[t, "Age"]
    
    # Match to life table mortality probability
    age_row <- life_table[which.min(abs(life_table$Age - current_age)), ]
    life_mort_prob <- age_row$Prob_Death
    
    # Optional: Comment these out to speed up code once debugging is done
    # print(age_row)
    # print(life_mort_prob)
    
    cycle_matrix <- markov_matrix
    
    # Identify "Death" column if present and adj_life_table is "Y"
    if ("D" %in% colnames(cycle_matrix) && adj_life_table == "Y") {
      for (state in rownames(cycle_matrix)) {
        markov_p_death <- cycle_matrix[state, "D"]
        
        # If life table mortality > current transition probability, adjust
        if (life_mort_prob > markov_p_death) {
          remaining_prob <- 1 - markov_p_death
          new_death_prob <- life_mort_prob
          
          # Prevent division by zero if remaining_prob is 0
          if(remaining_prob > 0) {
            scale_factor <- (1 - new_death_prob) / (remaining_prob)
            
            # Scale down other transition probabilities
            for (to_state in setdiff(colnames(cycle_matrix), "D")) {
              cycle_matrix[state, to_state] <- cycle_matrix[state, to_state] * scale_factor
            }
            cycle_matrix[state, "D"] <- new_death_prob
          }
        }
      }
    }
    
    # Perform state transition
    m_M[t + 1, v_n] <- m_M[t, v_n] %*% cycle_matrix
  }
  
  return(m_M)
}

clean_utility <- function(utility_df, perspective) {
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

# -------------------------------------------------------------------------
# 1. Define the Helper Function
# -------------------------------------------------------------------------
clean_costs <- function(cost_df, perspective = "P"){
  
  cost_df$Live <- cost_df$Default.cost
  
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






