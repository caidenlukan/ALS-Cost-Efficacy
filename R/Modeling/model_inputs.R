#Model Inputs
##K1
d_tp1_2 <- 0.1151
d_tp1_3 <- 0.0324
d_tp1_4a <- 0.0084
d_tp1_4b <- 0.0108
d_tp1_death <- 0.0017
d_tp1_1 <- 1 - (d_tp1_2 + d_tp1_3 + d_tp1_4a + d_tp1_4b + d_tp1_death)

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
transition_probabilities <- data.frame(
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
  Probability = c(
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

