library(ggplot2)
#library(dampack)
library(dplyr)
library(scales)
#library(ellipse)
library(truncnorm)
library(reshape2)

life_table <- read.csv("ModelInputs/life_table.csv")
life_table <- life_table %>% 
  filter(Age <= 100)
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
                       min_age, max_age, time_frame_units = "Y", cycle_length_units = "M", proportion_female = 0.5, adj_life_table = "N") {
  
  # ---- Convert time units to fraction of a year ----
  unit_to_years <- switch(time_frame_units,
                          "Y"   = 1,
                          "M"   = 1/12,
                          "W"   = 1/52,
                          "D"   = 1/365,
                          "Q2W" = 2/52,
                          "Q3M" = 3/12,
                          "Q6M" = 6/12,
                          stop("Invalid time_frame_units: use 'Y', 'M', 'W', 'D', 'Q2W', 'Q3M', or 'Q6M'"))
  
  cycle_unit_to_years <- switch(cycle_length_units,
                          "Y"   = 1,
                          "M"   = 1/12,
                          "W"   = 1/52,
                          "D"   = 1/365,
                          "Q2W" = 2/52,
                          "Q3M" = 3/12,
                          "Q6M" = 6/12,
                          stop("Invalid time_frame_units: use 'Y', 'M', 'W', 'D', 'Q2W', 'Q3M', or 'Q6M'"))
  
  # ---- Setup parameters ----
  n_t <- ceiling((max_age - min_age) / cycle_unit_to_years)
  n_s <- length(initial_input_distribution)
  v_n <- colnames(markov_matrix)
  
  # ---- Initialize Markov trace ----
  m_M <- matrix(0, 
                nrow = n_t + 1, 
                ncol = n_s + 1,
                dimnames = list(paste0("cycle_", 0:n_t), c("Age", v_n)))
  
  m_M[, "Age"] <- min_age + (0:n_t) * cycle_unit_to_years
  m_M[1, v_n] <- initial_input_distribution
  
  
  life_table$Prob_Death <- switch(cycle_length_units,
                                  "Y"   = life_table$Y,    # annual probability of death
                                  "M"   = life_table$M,    # monthly probability
                                  "W"   = life_table$W,    # weekly probability
                                  "D"   = life_table$D,    # daily probability
                                  "Q2W" = life_table$Q2W,  # every 2 weeks
                                  "Q3M" = life_table$Q3M,  # every 3 months
                                  "Q6M" = life_table$Q6M,  # every 6 months
                                  stop("No matching mortality probability column for selected time_frame_units")
  )
  
  # ---- Run Markov simulation ----
  for (t in 1:n_t) {
    current_age <- m_M[t, "Age"]
    
    # Match to life table mortality probability
    # life_table must contain columns: Age and Prob_Death
    age_row <- life_table[which.min(abs(life_table$Age - current_age)), ]
    life_mort_prob <- age_row$Prob_Death
    print(age_row)
    print(life_mort_prob)
    # Copy transition matrix for this cycle (modifiable)
    cycle_matrix <- markov_matrix
    
    # Identify "Death" column if present
    if ("D" %in% colnames(cycle_matrix)) {
      for (state in rownames(cycle_matrix)) {
        markov_p_death <- cycle_matrix[state, "D"]
        
        # If life table mortality > current transition probability, adjust
        if ((life_mort_prob > markov_p_death) & (adj_life_table== "Y")) {
          remaining_prob <- 1 - markov_p_death
          new_death_prob <- life_mort_prob
          scale_factor <- (1 - new_death_prob) / (remaining_prob)
          
          # Scale down other transition probabilities from this state
          for (to_state in setdiff(colnames(cycle_matrix), "D")) {
            cycle_matrix[state, to_state] <- cycle_matrix[state, to_state] * scale_factor
          }
          cycle_matrix[state, "D"] <- new_death_prob
        }
      }
    }
    
    # Perform state transition for this cycle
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

clean_costs <- function(cost_df, perspective = "P"){
  # Extract costs from cost_df (including societal perspective)
  c_hrmstg1 <- cost_df[cost_df$name == 'c_hrmstg1', 'Live']
  c_hrmstg2 <- cost_df[cost_df$name == 'c_hrmstg2', 'Live']
  c_hrmstg3 <- cost_df[cost_df$name == 'c_hrmstg3', 'Live']
  c_hrmstg4a <- cost_df[cost_df$name == 'c_hrmstg4a', 'Live']
  c_hrmstg4b <- cost_df[cost_df$name == 'c_hrmstg4b', 'Live']
  
  c_htstg1 <- cost_df[cost_df$name == 'c_htstg1', 'Live']
  c_htstg2 <- cost_df[cost_df$name == 'c_htstg2', 'Live']
  c_htstg3 <- cost_df[cost_df$name == 'c_htstg3', 'Live']
  c_htstg4a <- cost_df[cost_df$name == 'c_htstg4a', 'Live']
  c_htstg4b <- cost_df[cost_df$name == 'c_htstg4b', 'Live']
  # Returns a cost list with recurring and transitional vectors
  if (perspective == "P"){
    return(list(
      recurring = c(
        K1 = c_hrmstg1,
        K2 = c_hrmstg2,
        K3 = c_hrmstg3,
        K4a = c_hrmstg4a,
        K4b = c_hrmstg4b
      ),
      transitional = c(
        K1 = 0,
        K2 = c_htstg2,
        K3 = c_htstg3,
        K4a = c_htstg4a,
        K4b = c_htstg4b
      )
    ))
  }
  else{
    c_srmstg1 <- cost_df[cost_df$name == 'c_srmstg1', 'Live']
    c_srmstg2 <- cost_df[cost_df$name == 'c_srmstg2', 'Live']
    c_srmstg3 <- cost_df[cost_df$name == 'c_srmstg3', 'Live']
    c_srmstg4a <- cost_df[cost_df$name == 'c_srmstg4a', 'Live']
    c_srmstg4b <- cost_df[cost_df$name == 'c_srmstg4b', 'Live']
  
    return(list(
      recurring = c(
        K1 = c_hrmstg1 + c_srmstg1,
        K2 = c_hrmstg2 + c_srmstg2,
        K3 = c_hrmstg3 + c_srmstg3,
        K4a = c_hrmstg4a + c_srmstg4a,
        K4b = c_hrmstg4b + c_srmstg4b
      ),
      transitional = c(
        K1 = c_htstg1,
        K2 = c_htstg2,
        K3 = c_htstg3,
        K4a = c_htstg4a,
        K4b = c_htstg4b
      )
    ))
  }
}
#################
source("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/R/Modeling/model_inputs.R")
matrx <- transition_matrix_creator(
  transition_probabilities, 
  hr =1,  # <-- uses slider value
  tx_benefit = 1, 
  tx_group = "Treatment"
)
initial_input_distribution <- c(1,0,0,0,0,0)
life_table <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/life_table.csv")
resultrun <-run_markov(markov_matrix=matrx, life_table=life_table, initial_input_distribution=initial_input_distribution, 
           min_age=20, max_age=99, time_frame_units = "Y", cycle_length_units = "M", proportion_female = 0.5, adj_life_table = "Y")
utility_input_data <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/utility_inputs.csv" ,header = TRUE)

cost_data <- read.csv("/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/cost_inputs.csv" ,header = TRUE)
write.csv(cost_data,"/Users/caiden/Desktop/Pitt_Materials/Kangho_projects/Neurodegenerative_disease/my_shiny_app/ModelInputs/cost_inputs.csv")


utilities <- clean_utility(utility_df = utility_input_data, perspective = "P")
resultrun# Multiply each column by its corresponding utility value
result <- resultrun[, c("K1", "K2", "K3", "K4a", "K4b")]
result_weighted <- sweep(resultrun[, c("K1", "K2", "K3", "K4a", "K4b")], 2, utilities, "*")
result_weighted

cost_data[cost_data$name == "rilu_monthly", "Live"]

##Must cost drug per month
cost_data
#Must cost background costs seperatelly
