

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

owsa_var <- 0.1
owsa_switch <- 0
psa_swtch <- 1

