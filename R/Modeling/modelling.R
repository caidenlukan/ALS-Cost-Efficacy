library(ggplot2)
library(dampack)
library(dplyr)
library(scales)
library(ellipse)
library(truncnorm)
library(reshape2)

### Strategy names
v_names_str <- c("SOC1", "Treatment")  
### Number of strategies
n_str   <- length(v_names_str)
### Markov model parameters
age     <- 25                       # age at baseline
max_age <- 55                       # maximum age of follow up
n_t     <- (max_age - age)*12            # time horizon, number of cycles
v_n     <- c("K1", "K2", "K3", "K4a", "K4b" ,"D")  # the 4 states of the model: Healthy (H), Sick (S1), Sicker (S2), Dead (D)
n_s     <- length(v_n)              # number of health states 

hr <- 0.25
p_tx_benefit<- 1
owsa_var <- 0.1
owsa_switch <- 0
psa_swtch <- 1

#Model Inputs
##K1
d_tp1_2 <- 0.1151
d_tp1_3 <- 0.0324
d_tp1_4a <- 0.0084
d_tp1_4b <- 0.0108
d_tp1_death <- 0.0017
d_tp1_1 <- 1 - (d_tp1_2 + d_tp1_2 + d_tp1_3 + d_tp1_4a + d_tp1_4b + d_tp1_death)

##K2
d_tp2_3 <- 0.1129
d_tp2_4a <- 0.0091
d_tp2_4b <- 0.0229
d_tp2_death <- 0.006
d_tp2_2 <- 1 - (d_tp2_3 + d_tp2_4a + d_tp2_4b + d_tp2_death)

##K3
d_tp3_4a <- 0.0183
d_tp3_4b <- 0.0421
d_tp3_death <- 0.0176
d_tp3_3 <- 1 - (d_tp3_4a + d_tp3_4b + d_tp3_death)

##K4a
d_tp4a_4b <- 0.0421
d_tp4a_death <- 0.0139
d_tp4a_4a <- 1 - (d_tp4a_4b + d_tp4a_death)

##K4b
d_tp4b_death <- 0.0487
d_tp4b_4b <- 1 - d_tp4b_death




# ---- Transition Probabilities ----
transition_df <- data.frame(
  From = c(
    rep("K1", 6),
    rep("K2", 5),
    rep("K3", 4),
    rep("K4a", 3),
    rep("K4b", 2),
    rep("D",1)
  ),
  To = c(
    "K1", "K2", "K3", "K4a", "K4b", "D",
    "K2", "K3", "K4a", "K4b", "D",
    "K3", "K4a", "K4b", "D",
    "K4a", "K4b", "D",
    "K4b", "D",
    "D"
  ),
  Deterministic = c(
    # K 1
    1 - (0.1151 + 0.0324 + 0.0084 + 0.0108 + 0.0017),  # d_tp1_1
    0.1151,  # d_tp1_2
    0.0324,  # d_tp1_3
    0.0084,  # d_tp1_4a
    0.0108,  # d_tp1_4b
    0.0017,  # d_tp1_death
    
    # K 2
    1 - (0.1129 + 0.0091 + 0.0229 + 0.006),  # d_tp2_2
    0.1129,  # d_tp2_3
    0.0091,  # d_tp2_4a
    0.0229,  # d_tp2_4b
    0.006,   # d_tp2_death
    
    # K 3
    1 - (0.0183 + 0.0421 + 0.0176),  # d_tp3_3
    0.0183,  # d_tp3_4a
    0.0421,  # d_tp3_4b
    0.0176,  # d_tp3_death
    
    # K 4a
    1 - (0.0421 + 0.0139),  # d_tp4a_4a
    0.0421,  # d_tp4a_4b
    0.0139,  # d_tp4a_death
    
    # K 4b
    1 - 0.0487,  # d_tp4b_4b
    0.0487,       # d_tp4b_death
    1
  )
)

### NOTE: Boolean statement if Probablistic sensitivity analysis is true. 
transition_df$DeterministicRate <- -log(1-transition_df$Deterministic)
transition_df$Alpha <- 10000*transition_df$Deterministic
transition_df$Beta <- 10000 - transition_df$Alpha

### NOTE: Will have to interate through this every time
transition_df$RandomDraw <- mapply(function(a) {
  if (a < 1000) {
    rgamma(1, shape = a, scale = 1)
  } else {
    rnorm(1, mean = a, sd = sqrt(a))
  }
}, transition_df$Alpha)

transition_df$Probablistic <- NA


### Calculating the transition probability
for (state in v_n) {
  # Subset for current state
  from_rows <- transition_df$From == state
  non_self <- from_rows & (transition_df$To != state)
  
  # Calculate probabilities for transitions *away* from this state
  total_random <- sum(transition_df[from_rows, "RandomDraw"])
  
  transition_df[non_self, "Probablistic"] <-
    transition_df[non_self, "RandomDraw"] / total_random
  
  # Self-transition = 1 - sum of others
  transition_df[from_rows & (transition_df$To == state), "Probablistic"] <-
    1 - sum(transition_df[non_self, "Probablistic"], na.rm = TRUE)
}

### Converting Transition Probabilities to Rates: 
transition_df$ProbablisticRate <- -log(1-transition_df$Probablistic)
transition_df$ProbablisticRateCase <- hr*transition_df$ProbablisticRate

### Converting Rates Back to Transition Probabilities:
transition_df$Probablistic <- 1 - exp(-transition_df$ProbablisticRate)
transition_df$ProbablisticCase <- 1 - exp(-(p_tx_benefit*transition_df$ProbablisticRateCase + transition_df$ProbablisticRate*(1-p_tx_benefit)))
transition_df[is.na(transition_df)] <- 1 #Only need this to convert back for the Dead to Dead

### Transition matrix Control:
transition_matrix <- with(transition_df, 
                          tapply(Probablistic, list(From, To), sum, default = 0)
)

transition_matrix[is.na(transition_matrix)] <- 0
desired_orderFrom <- c("K1", "K2", "K3", "K4a", "K4b","D")
desired_orderTo <- c("K1", "K2", "K3", "K4a", "K4b", "D")
m_P_SOC <- m_P_trt <- transition_matrix[desired_orderFrom, desired_orderTo]
m_P_SOC

### Transition matrix Case: 
transition_matrix <- with(transition_df, 
                          tapply(ProbablisticCase, list(From, To), sum, default = 0)
)
transition_matrix[is.na(transition_matrix)] <- 0
desired_orderFrom <- c("K1", "K2", "K3", "K4a", "K4b","D")
desired_orderTo <- c("K1", "K2", "K3", "K4a", "K4b", "D")
m_P_trt <- transition_matrix[desired_orderFrom, desired_orderTo]

### Modeling:

#1. Create Markov matrix: 
m_M_SOC <- m_M_trt <- matrix(NA, 
                                nrow = n_t +1, ncol = n_s, 
                                dimnames = list(paste("cycle", 0:n_t, sep = " "), v_n))

#2. Use distribution of epidemiological inputs here!
m_M_SOC[1, ] <- m_M_trt[1, ] <- c(1, 0, 0, 0, 0, 0) 

#3. Run Simulation
for (t in 1:n_t){                                          # loop through the number of cycles
  m_M_SOC[t + 1, ] <- t(m_M_SOC[t, ]) %*% m_P_SOC  # estimate the Markov trace for cycle the next cycle (t + 1)
  m_M_trt[t + 1, ]    <- t(m_M_trt[t, ])    %*% m_P_trt    # estimate the Markov trace for cycle the next cycle (t + 1)
}

#4. Generate half cycle estimates

#5. Apply costs

#6. Apply utilities

#7. Calculated NMB

m_M_SOC





runMarkov <- function(){
  
}


head(m_M_no_trt) 


#3. Create transition probabilities for SOC1
m_P_SOC1 <- matrix(0,
                   nrow = n_s,
                   ncol = n_s,
                   dimnames = list(v_n, v_n))

m_P_SOC1["K1","K1"] <- 

runPSA()

runOWSA()