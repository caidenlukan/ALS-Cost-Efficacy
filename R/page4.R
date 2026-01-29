# --- page4.R ---

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(scales)
library(reshape2)
library(plotly)

# --- UI Module ---
page4_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page4",
    fluidRow(
      box(
        title = "Run Probabilistic Sensitivity Analysis (PSA)",
        width = 12,
        solidHeader = TRUE,
        status = "info",
        fluidRow(
          column(3,
                 numericInput(ns("n_simulations"),
                              "Number of Simulations:",
                              value = 100,
                              min = 10,
                              max = 10000,
                              step = 10)
          ),
          column(3,
                 br(),
                 actionButton(ns("show_box"), "Run PSA", icon = icon("dice-d6"), class = "btn-primary btn-lg")
          ),
          column(3,
                 br(),
                 downloadButton(ns("download_psa"), "Download PSA Results (CSV)", icon = icon("download"))
          )
        ),
        p("Runs simulations using distributions for costs and utilities to assess uncertainty. Adjust the number of simulations above (recommended: 100-1000).")
      )
    ),
    fluidRow(
      tabBox(
        width = 12,
        title = "PSA Results",
        id = ns("psa_tabs"),
        tabPanel("Summary Statistics",
                 h4("95% Confidence Intervals for Key Outcomes"),
                 DTOutput(ns("psa_summary_table"))),
        tabPanel("Detailed CIs by State",
                 h4("95% Confidence Intervals: K1-4a LY, QALY, and Costs"),
                 downloadButton(ns("download_detailed_ci"), "Download Detailed CIs (CSV)", class = "btn-primary"),
                 br(), br(),
                 DTOutput(ns("detailed_ci_table"))),
        tabPanel("Cost-Effectiveness Plane", plotOutput(ns("psa_plane"), height = "500px")),
        tabPanel("CEAC", plotlyOutput(ns("ceac_plot"), height = "500px")),
        tabPanel("EVPI", plotlyOutput(ns("evpi_plot"), height = "500px"))
      )
    )
  )
}

# --- Server Module ---
page4_server <- function(id, page1, page2, base_case_R) {
  moduleServer(id, function(input, output, session) {
    
    source("R/Modeling/economic_engine.R") 
    
    # --- Reactive: Run PSA, CEAC, and EVPI ---
    psa_data_R <- eventReactive(input$show_box, {
      req(base_case_R(), page2$cost_data(), page2$utility_data(), input$n_simulations)

      withProgress(message = 'Running PSA Simulations...', value = 0, {

        # 1. Setup PSA Parameters
        n_sim <- input$n_simulations  # Use user-specified number of simulations
        set.seed(12345)
        wtp_threshold <- page1$qaly_threshold()
        base_group <- page1$control_treatment_group()
        use_hcc <- page1$half_cycle_correction() 
        
        # Pull Data from Base Case Object
        base_case_obj <- base_case_R()
        my_static_data <- base_case_obj$static_data_populated
        
        # Get Parameter Templates (Correctly retrieved from updated App.R)
        p_base_template  <- base_case_obj$params_control
        p_treat_template <- base_case_obj$params_treatment
        
        cost_df <- page2$cost_data()
        util_df <- page2$utility_data()
        
        # --- A. Generate Probabilistic Inputs ---

        # Ensure Live column exists (contains user input or default)
        cost_df$Live <- ifelse(
          is.na(cost_df$User.Input) | cost_df$User.Input == "",
          cost_df$Default.cost,
          cost_df$User.Input
        )

        util_df$Live <- ifelse(
          is.na(util_df$User.Input) | util_df$User.Input == "",
          util_df$Default.utility,
          util_df$User.Input
        )

        # Check/Impute SE for Costs (use Live values for SE calculation)
        if(!"se" %in% colnames(cost_df)) {
          cost_df$se <- cost_df$Live * 0.2
        }
        cost_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(cost_df))
        colnames(cost_psa_matrix) <- cost_df$name

        for (i in 1:nrow(cost_df)) {
          mu <- cost_df$Live[i]  # Use Live value (user input or default)
          sigma <- cost_df$se[i]
          if (mu > 0 && sigma > 0) {
            params <- get_gamma_params(mu, sigma)
            cost_psa_matrix[, i] <- rgamma(n_sim, shape = params$shape, scale = params$scale)
          } else {
            cost_psa_matrix[, i] <- mu
          }
        }

        # Check/Impute SE for Utilities (use Live values for SE calculation)
        if(!"se" %in% colnames(util_df)) {
          util_df$se <- util_df$Live * 0.1
        }
        util_psa_matrix <- matrix(NA, nrow = n_sim, ncol = nrow(util_df))
        colnames(util_psa_matrix) <- util_df$name

        for (i in 1:nrow(util_df)) {
          mu <- util_df$Live[i]  # Use Live value (user input or default)
          sigma <- util_df$se[i]
          if (mu > 0 && mu < 1 && sigma > 0) {
            if (sigma^2 < mu * (1 - mu)) {
              params <- get_beta_params(mu, sigma)
              util_psa_matrix[, i] <- rbeta(n_sim, shape1 = params$alpha, shape2 = params$beta)
            } else { util_psa_matrix[, i] <- mu }
          } else { util_psa_matrix[, i] <- mu }
        }

        # --- Generate PSA Samples for Clinical Parameters (HR, RR, Treatment Benefit, Discontinuation) ---
        # For each parameter, we assume SE = 20% of the mean for demonstration
        # Users can customize this based on their evidence
        # If parameter is excluded (checkbox unchecked), use base case value without variation

        # Hypothetical Treatment Parameters
        if(page1$include_hr_tx_progression()) {
          hr_tx_prog_samples <- rnorm(n_sim, mean = page1$hr_tx_progression(), sd = page1$hr_tx_progression() * 0.2)
          hr_tx_prog_samples <- pmax(0.01, pmin(hr_tx_prog_samples, 1))
        } else {
          hr_tx_prog_samples <- rep(page1$hr_tx_progression(), n_sim)
        }

        if(page1$include_hr_tx_4a_4b()) {
          hr_tx_4a_4b_samples <- rnorm(n_sim, mean = page1$hr_tx_4a_4b(), sd = page1$hr_tx_4a_4b() * 0.2)
          hr_tx_4a_4b_samples <- pmax(0.01, pmin(hr_tx_4a_4b_samples, 1))
        } else {
          hr_tx_4a_4b_samples <- rep(page1$hr_tx_4a_4b(), n_sim)
        }

        if(page1$include_hr_tx_death()) {
          hr_tx_death_samples <- rnorm(n_sim, mean = page1$hr_tx_death(), sd = page1$hr_tx_death() * 0.2)
          hr_tx_death_samples <- pmax(0.01, pmin(hr_tx_death_samples, 1))
        } else {
          hr_tx_death_samples <- rep(page1$hr_tx_death(), n_sim)
        }

        if(page1$include_rr_tx_progression()) {
          rr_tx_prog_samples <- rnorm(n_sim, mean = page1$rr_tx_progression(), sd = page1$rr_tx_progression() * 0.2)
          rr_tx_prog_samples <- pmax(0.01, pmin(rr_tx_prog_samples, 1))
        } else {
          rr_tx_prog_samples <- rep(page1$rr_tx_progression(), n_sim)
        }

        if(page1$include_tx_benefit_tx()) {
          tx_benefit_tx_samples <- rnorm(n_sim, mean = page1$tx_benefit_tx(), sd = page1$tx_benefit_tx() * 0.2)
          tx_benefit_tx_samples <- pmax(0.01, pmin(tx_benefit_tx_samples, 1))
        } else {
          tx_benefit_tx_samples <- rep(page1$tx_benefit_tx(), n_sim)
        }

        if(page1$include_p_disc_tx()) {
          p_disc_tx_samples <- rnorm(n_sim, mean = page1$tx_disc_probability(), sd = page1$tx_disc_probability() * 0.2)
          p_disc_tx_samples <- pmax(0, pmin(p_disc_tx_samples, 1))
        } else {
          p_disc_tx_samples <- rep(page1$tx_disc_probability(), n_sim)
        }

        # Placeholder Parameters
        if(page1$include_hr_placeholder_progression()) {
          hr_placeholder_progression_samples <- rnorm(n_sim, mean = page1$hr_placeholder_progression(), sd = page1$hr_placeholder_progression() * 0.2)
          hr_placeholder_progression_samples <- pmax(0.01, pmin(hr_placeholder_progression_samples, 1))
        } else {
          hr_placeholder_progression_samples <- rep(page1$hr_placeholder_progression(), n_sim)
        }

        if(page1$include_hr_placeholder_4a_4b()) {
          hr_placeholder_4a_4b_samples <- rnorm(n_sim, mean = page1$hr_placeholder_4a_4b(), sd = page1$hr_placeholder_4a_4b() * 0.2)
          hr_placeholder_4a_4b_samples <- pmax(0.01, pmin(hr_placeholder_4a_4b_samples, 1))
        } else {
          hr_placeholder_4a_4b_samples <- rep(page1$hr_placeholder_4a_4b(), n_sim)
        }

        if(page1$include_hr_placeholder_death()) {
          hr_placeholder_death_samples <- rnorm(n_sim, mean = page1$hr_placeholder_death(), sd = page1$hr_placeholder_death() * 0.2)
          hr_placeholder_death_samples <- pmax(0.01, pmin(hr_placeholder_death_samples, 1))
        } else {
          hr_placeholder_death_samples <- rep(page1$hr_placeholder_death(), n_sim)
        }

        if(page1$include_rr_placeholder_progression()) {
          rr_placeholder_prog_samples <- rnorm(n_sim, mean = page1$rr_placeholder_progression(), sd = page1$rr_placeholder_progression() * 0.2)
          rr_placeholder_prog_samples <- pmax(0.01, pmin(rr_placeholder_prog_samples, 1))
        } else {
          rr_placeholder_prog_samples <- rep(page1$rr_placeholder_progression(), n_sim)
        }

        if(page1$include_tx_benefit_placeholder()) {
          tx_benefit_placeholder_samples <- rnorm(n_sim, mean = page1$tx_benefit_placeholder(), sd = page1$tx_benefit_placeholder() * 0.2)
          tx_benefit_placeholder_samples <- pmax(0.01, pmin(tx_benefit_placeholder_samples, 1))
        } else {
          tx_benefit_placeholder_samples <- rep(page1$tx_benefit_placeholder(), n_sim)
        }

        if(page1$include_p_disc_placeholder()) {
          p_disc_placeholder_samples <- rnorm(n_sim, mean = page1$placeholder_disc_probability(), sd = page1$placeholder_disc_probability() * 0.2)
          p_disc_placeholder_samples <- pmax(0, pmin(p_disc_placeholder_samples, 1))
        } else {
          p_disc_placeholder_samples <- rep(page1$placeholder_disc_probability(), n_sim)
        }

        # Edarvone Parameters
        if(page1$include_hr_edarv_progression()) {
          hr_edarv_prog_samples <- rnorm(n_sim, mean = page1$hr_edarv_progression(), sd = page1$hr_edarv_progression() * 0.2)
          hr_edarv_prog_samples <- pmax(0.01, pmin(hr_edarv_prog_samples, 1))
        } else {
          hr_edarv_prog_samples <- rep(page1$hr_edarv_progression(), n_sim)
        }

        if(page1$include_hr_edarv_4a_4b()) {
          hr_edarv_4a_4b_samples <- rnorm(n_sim, mean = page1$hr_edarv_4a_4b(), sd = page1$hr_edarv_4a_4b() * 0.2)
          hr_edarv_4a_4b_samples <- pmax(0.01, pmin(hr_edarv_4a_4b_samples, 1))
        } else {
          hr_edarv_4a_4b_samples <- rep(page1$hr_edarv_4a_4b(), n_sim)
        }

        if(page1$include_hr_edarv_death()) {
          hr_edarv_death_samples <- rnorm(n_sim, mean = page1$hr_edarv_death(), sd = page1$hr_edarv_death() * 0.2)
          hr_edarv_death_samples <- pmax(0.01, pmin(hr_edarv_death_samples, 1))
        } else {
          hr_edarv_death_samples <- rep(page1$hr_edarv_death(), n_sim)
        }

        if(page1$include_tx_benefit_edarv()) {
          tx_benefit_edarv_samples <- rnorm(n_sim, mean = page1$tx_benefit_edarv(), sd = page1$tx_benefit_edarv() * 0.2)
          tx_benefit_edarv_samples <- pmax(0.01, pmin(tx_benefit_edarv_samples, 1))
        } else {
          tx_benefit_edarv_samples <- rep(page1$tx_benefit_edarv(), n_sim)
        }

        if(page1$include_p_disc_edarv()) {
          p_disc_edarv_samples <- rnorm(n_sim, mean = page1$Edarvone_disc_probability(), sd = page1$Edarvone_disc_probability() * 0.2)
          p_disc_edarv_samples <- pmax(0, pmin(p_disc_edarv_samples, 1))
        } else {
          p_disc_edarv_samples <- rep(page1$Edarvone_disc_probability(), n_sim)
        }

        # Control Parameters
        if(page1$include_hr_control_progression()) {
          hr_control_prog_samples <- rnorm(n_sim, mean = page1$hr_control_progression(), sd = page1$hr_control_progression() * 0.2)
          hr_control_prog_samples <- pmax(0.01, pmin(hr_control_prog_samples, 1))
        } else {
          hr_control_prog_samples <- rep(page1$hr_control_progression(), n_sim)
        }

        if(page1$include_hr_control_4a_4b()) {
          hr_control_4a_4b_samples <- rnorm(n_sim, mean = page1$hr_control_4a_4b(), sd = page1$hr_control_4a_4b() * 0.2)
          hr_control_4a_4b_samples <- pmax(0.01, pmin(hr_control_4a_4b_samples, 1))
        } else {
          hr_control_4a_4b_samples <- rep(page1$hr_control_4a_4b(), n_sim)
        }

        if(page1$include_hr_control_death()) {
          hr_control_death_samples <- rnorm(n_sim, mean = page1$hr_control_death(), sd = page1$hr_control_death() * 0.2)
          hr_control_death_samples <- pmax(0.01, pmin(hr_control_death_samples, 1))
        } else {
          hr_control_death_samples <- rep(page1$hr_control_death(), n_sim)
        }

        if(page1$include_rr_control_progression()) {
          rr_control_prog_samples <- rnorm(n_sim, mean = page1$rr_control_progression(), sd = page1$rr_control_progression() * 0.2)
          rr_control_prog_samples <- pmax(0.01, pmin(rr_control_prog_samples, 1))
        } else {
          rr_control_prog_samples <- rep(page1$rr_control_progression(), n_sim)
        }

        if(page1$include_tx_benefit_control()) {
          tx_benefit_control_samples <- rnorm(n_sim, mean = page1$tx_benefit_control(), sd = page1$tx_benefit_control() * 0.2)
          tx_benefit_control_samples <- pmax(0.01, pmin(tx_benefit_control_samples, 1))
        } else {
          tx_benefit_control_samples <- rep(page1$tx_benefit_control(), n_sim)
        }

        if(page1$include_p_disc_control()) {
          p_disc_control_samples <- rnorm(n_sim, mean = page1$control_disc_probability(), sd = page1$control_disc_probability() * 0.2)
          p_disc_control_samples <- pmax(0, pmin(p_disc_control_samples, 1))
        } else {
          p_disc_control_samples <- rep(page1$control_disc_probability(), n_sim)
        }
        
        # --- Generate PSA Samples for Transition Probabilities (Dirichlet) ---
        # Sample transition probabilities for each iteration using Dirichlet distribution
        # This ensures each row sums to 1 while incorporating uncertainty
        # Only sample for states that have ANY enabled transitions
        library(gtools) # For rdirichlet function

        tp_psa_samples <- vector("list", n_sim)

        # Determine which states to vary based on individual transition checkboxes
        # A state is varied if ANY of its transitions are enabled
        states_to_vary <- c()

        # Check K1 transitions
        if(page1$include_tp_K1_K1() || page1$include_tp_K1_K2() || page1$include_tp_K1_K3() ||
           page1$include_tp_K1_K4a() || page1$include_tp_K1_K4b() || page1$include_tp_K1_D()) {
          states_to_vary <- c(states_to_vary, "K1")
        }

        # Check K2 transitions
        if(page1$include_tp_K2_K2() || page1$include_tp_K2_K3() || page1$include_tp_K2_K4a() ||
           page1$include_tp_K2_K4b() || page1$include_tp_K2_D()) {
          states_to_vary <- c(states_to_vary, "K2")
        }

        # Check K3 transitions
        if(page1$include_tp_K3_K3() || page1$include_tp_K3_K4a() || page1$include_tp_K3_K4b() ||
           page1$include_tp_K3_D()) {
          states_to_vary <- c(states_to_vary, "K3")
        }

        # Check K4a transitions
        if(page1$include_tp_K4a_K4a() || page1$include_tp_K4a_K4b() || page1$include_tp_K4a_D()) {
          states_to_vary <- c(states_to_vary, "K4a")
        }

        # Check K4b transitions
        if(page1$include_tp_K4b_K4b() || page1$include_tp_K4b_D()) {
          states_to_vary <- c(states_to_vary, "K4b")
        }

        # Sample transition probabilities for each iteration
        for (i in 1:n_sim) {
          # Start with base transition probabilities
          tp_sampled <- my_static_data$trans_probs

          # Only sample states that are enabled
          if(length(states_to_vary) > 0) {
            # Sample each enabled state independently using Dirichlet
            for(state in states_to_vary) {
              state_rows <- which(tp_sampled$From == state)
              if(length(state_rows) > 0) {
                current_probs <- tp_sampled$Probability[state_rows]
                current_probs <- current_probs / sum(current_probs)
                alphas <- get_dirichlet_alphas(current_probs, variability = 0.10)
                new_probs <- as.numeric(rdirichlet(1, alphas))
                tp_sampled$Probability[state_rows] <- new_probs
              }
            }
          }

          tp_psa_samples[[i]] <- tp_sampled
        }

        # --- B. The PSA Simulation Loop ---
        psa_results <- data.frame(
          Iteration = 1:n_sim,
          Cost_Base = numeric(n_sim),
          QALY_Base = numeric(n_sim),
          Cost_Tx   = numeric(n_sim),
          QALY_Tx   = numeric(n_sim),
          evLY_Base = numeric(n_sim),
          evLY_Tx   = numeric(n_sim),
          # Cost breakdowns - Base
          Recurring_Cost_Base = numeric(n_sim),
          Trans_Cost_Base = numeric(n_sim),
          Drug_Cost_Base = numeric(n_sim),
          # Cost breakdowns - Treatment
          Recurring_Cost_Tx = numeric(n_sim),
          Trans_Cost_Tx = numeric(n_sim),
          Drug_Cost_Tx = numeric(n_sim),
          # QALY by state - Base
          QALY_K1_Base = numeric(n_sim),
          QALY_K2_Base = numeric(n_sim),
          QALY_K3_Base = numeric(n_sim),
          QALY_K4a_Base = numeric(n_sim),
          QALY_K4b_Base = numeric(n_sim),
          # QALY by state - Treatment
          QALY_K1_Tx = numeric(n_sim),
          QALY_K2_Tx = numeric(n_sim),
          QALY_K3_Tx = numeric(n_sim),
          QALY_K4a_Tx = numeric(n_sim),
          QALY_K4b_Tx = numeric(n_sim),
          # LY by state - Base
          LY_K1_Base = numeric(n_sim),
          LY_K2_Base = numeric(n_sim),
          LY_K3_Base = numeric(n_sim),
          LY_K4a_Base = numeric(n_sim),
          LY_K4b_Base = numeric(n_sim),
          # LY by state - Treatment
          LY_K1_Tx = numeric(n_sim),
          LY_K2_Tx = numeric(n_sim),
          LY_K3_Tx = numeric(n_sim),
          LY_K4a_Tx = numeric(n_sim),
          LY_K4b_Tx = numeric(n_sim)
        )
        
        temp_cost_df <- cost_df
        temp_util_df <- util_df
        
        for (i in 1:n_sim) {
          incProgress(1/n_sim, detail = paste("Sim", i))
          
          # 1. Inject Sampled Values
          temp_cost_df$Live <- cost_psa_matrix[i, ]
          temp_util_df$Live <- util_psa_matrix[i, ]

          # 2. Clean Vectors
          current_cost_vecs <- clean_costs(temp_cost_df, perspective = "P")
          current_util_vecs <- clean_utility(temp_util_df, perspective = "P")

          # 3. Clone Templates and Update Vectors
          p_base_psa  <- p_base_template
          p_treat_psa <- p_treat_template

          # Assign sampled cost/utils to BOTH arms
          p_base_psa$cost_vectors  <- current_cost_vecs
          p_base_psa$util_vectors  <- current_util_vecs
          p_treat_psa$cost_vectors <- current_cost_vecs
          p_treat_psa$util_vectors <- current_util_vecs

          # Update static data with sampled transition probabilities
          my_static_data_psa <- my_static_data
          my_static_data_psa$trans_probs <- tp_psa_samples[[i]]

          # 4. Inject Sampled Clinical Parameters
          # Hypothetical Treatment Parameters
          p_base_psa$hr_tx_progression <- hr_tx_prog_samples[i]
          p_treat_psa$hr_tx_progression <- hr_tx_prog_samples[i]
          p_base_psa$hr_tx_4a_4b <- hr_tx_4a_4b_samples[i]
          p_treat_psa$hr_tx_4a_4b <- hr_tx_4a_4b_samples[i]
          p_base_psa$hr_tx_death <- hr_tx_death_samples[i]
          p_treat_psa$hr_tx_death <- hr_tx_death_samples[i]
          p_base_psa$rr_tx_progression <- rr_tx_prog_samples[i]
          p_treat_psa$rr_tx_progression <- rr_tx_prog_samples[i]
          p_base_psa$tx_benefit_tx <- tx_benefit_tx_samples[i]
          p_treat_psa$tx_benefit_tx <- tx_benefit_tx_samples[i]
          p_base_psa$p_disc_tx <- p_disc_tx_samples[i]
          p_treat_psa$p_disc_tx <- p_disc_tx_samples[i]

          # Placeholder Parameters
          p_base_psa$hr_placeholder_progression <- hr_placeholder_progression_samples[i]
          p_treat_psa$hr_placeholder_progression <- hr_placeholder_progression_samples[i]
          p_base_psa$hr_placeholder_4a_4b <- hr_placeholder_4a_4b_samples[i]
          p_treat_psa$hr_placeholder_4a_4b <- hr_placeholder_4a_4b_samples[i]
          p_base_psa$hr_placeholder_death <- hr_placeholder_death_samples[i]
          p_treat_psa$hr_placeholder_death <- hr_placeholder_death_samples[i]
          p_base_psa$rr_placeholder_progression <- rr_placeholder_prog_samples[i]
          p_treat_psa$rr_placeholder_progression <- rr_placeholder_prog_samples[i]
          p_base_psa$tx_benefit_placeholder <- tx_benefit_placeholder_samples[i]
          p_treat_psa$tx_benefit_placeholder <- tx_benefit_placeholder_samples[i]
          p_base_psa$p_disc_placeholder <- p_disc_placeholder_samples[i]
          p_treat_psa$p_disc_placeholder <- p_disc_placeholder_samples[i]

          # Edarvone Parameters
          p_base_psa$hr_edarv_progression <- hr_edarv_prog_samples[i]
          p_treat_psa$hr_edarv_progression <- hr_edarv_prog_samples[i]
          p_base_psa$hr_edarv_4a_4b <- hr_edarv_4a_4b_samples[i]
          p_treat_psa$hr_edarv_4a_4b <- hr_edarv_4a_4b_samples[i]
          p_base_psa$hr_edarv_death <- hr_edarv_death_samples[i]
          p_treat_psa$hr_edarv_death <- hr_edarv_death_samples[i]
          p_base_psa$tx_benefit_edarv <- tx_benefit_edarv_samples[i]
          p_treat_psa$tx_benefit_edarv <- tx_benefit_edarv_samples[i]
          p_base_psa$p_disc_edarv <- p_disc_edarv_samples[i]
          p_treat_psa$p_disc_edarv <- p_disc_edarv_samples[i]

          # Control Parameters
          p_base_psa$hr_control_progression <- hr_control_prog_samples[i]
          p_treat_psa$hr_control_progression <- hr_control_prog_samples[i]
          p_base_psa$hr_control_4a_4b <- hr_control_4a_4b_samples[i]
          p_treat_psa$hr_control_4a_4b <- hr_control_4a_4b_samples[i]
          p_base_psa$hr_control_death <- hr_control_death_samples[i]
          p_treat_psa$hr_control_death <- hr_control_death_samples[i]
          p_base_psa$rr_control_progression <- rr_control_prog_samples[i]
          p_treat_psa$rr_control_progression <- rr_control_prog_samples[i]
          p_base_psa$tx_benefit_control <- tx_benefit_control_samples[i]
          p_treat_psa$tx_benefit_control <- tx_benefit_control_samples[i]
          p_base_psa$p_disc_control <- p_disc_control_samples[i]
          p_treat_psa$p_disc_control <- p_disc_control_samples[i]
          
          # 4. Run Model with Sampled Transition Probabilities
          res_b <- run_model_wrapper(p_base_psa, my_static_data_psa, use_hcc, group_option = "group1")
          res_t <- run_model_wrapper(p_treat_psa, my_static_data_psa, use_hcc, group_option = "group2")

          # Calculate evLY if needed
          if(page1$use_evly()) {
            # Get u_ext from the sampled utility data
            u_ext_row <- temp_util_df[temp_util_df$name == "u_ext", ]
            u_ext_annual <- if(nrow(u_ext_row) > 0) {
              if(!is.na(u_ext_row$Live) && u_ext_row$Live != "") {
                as.numeric(u_ext_row$Live)
              } else {
                0.851
              }
            } else {
              0.851
            }
            u_ext <- u_ext_annual

            # Calculate evLY for both arms
            res_b$trace$evLY <- res_b$trace$cycle_QALYs
            ly_diff <- res_t$trace$cycle_LYs - res_b$trace$cycle_LYs
            res_t$trace$evLY <- ifelse(ly_diff > 0,
                                       res_t$trace$cycle_QALYs + (ly_diff * u_ext * res_t$trace$Discount),
                                       res_t$trace$cycle_QALYs)

            res_b$evLY <- sum(res_b$trace$evLY, na.rm = TRUE)
            res_t$evLY <- sum(res_t$trace$evLY, na.rm = TRUE)
          }

          # 5. Store Results (Using double brackets to avoid non-numeric error)
          psa_results$Cost_Base[i] <- res_b[["Cost"]]
          psa_results$QALY_Base[i] <- res_b[["QALY"]]
          psa_results$Cost_Tx[i]   <- res_t[["Cost"]]
          psa_results$QALY_Tx[i]   <- res_t[["QALY"]]

          # Store evLY if using it
          if(page1$use_evly()) {
            psa_results$evLY_Base[i] <- res_b[["evLY"]]/12
            psa_results$evLY_Tx[i] <- res_t[["evLY"]]/12
          }

          # Store cost breakdowns - Base
          psa_results$Recurring_Cost_Base[i] <- res_b[["Recurring_Cost"]]
          psa_results$Trans_Cost_Base[i] <- res_b[["Trans_Cost"]]
          psa_results$Drug_Cost_Base[i] <- res_b[["Drug_Cost"]]

          # Store cost breakdowns - Treatment
          psa_results$Recurring_Cost_Tx[i] <- res_t[["Recurring_Cost"]]
          psa_results$Trans_Cost_Tx[i] <- res_t[["Trans_Cost"]]
          psa_results$Drug_Cost_Tx[i] <- res_t[["Drug_Cost"]]

          # Store QALY by state - Base
          psa_results$QALY_K1_Base[i] <- res_b[["QALY_K1"]]
          psa_results$QALY_K2_Base[i] <- res_b[["QALY_K2"]]
          psa_results$QALY_K3_Base[i] <- res_b[["QALY_K3"]]
          psa_results$QALY_K4a_Base[i] <- res_b[["QALY_K4a"]]
          psa_results$QALY_K4b_Base[i] <- res_b[["QALY_K4b"]]

          # Store QALY by state - Treatment
          psa_results$QALY_K1_Tx[i] <- res_t[["QALY_K1"]]
          psa_results$QALY_K2_Tx[i] <- res_t[["QALY_K2"]]
          psa_results$QALY_K3_Tx[i] <- res_t[["QALY_K3"]]
          psa_results$QALY_K4a_Tx[i] <- res_t[["QALY_K4a"]]
          psa_results$QALY_K4b_Tx[i] <- res_t[["QALY_K4b"]]

          # Store LY by state - Base
          psa_results$LY_K1_Base[i] <- res_b[["LY_K1"]]
          psa_results$LY_K2_Base[i] <- res_b[["LY_K2"]]
          psa_results$LY_K3_Base[i] <- res_b[["LY_K3"]]
          psa_results$LY_K4a_Base[i] <- res_b[["LY_K4a"]]
          psa_results$LY_K4b_Base[i] <- res_b[["LY_K4b"]]

          # Store LY by state - Treatment
          psa_results$LY_K1_Tx[i] <- res_t[["LY_K1"]]
          psa_results$LY_K2_Tx[i] <- res_t[["LY_K2"]]
          psa_results$LY_K3_Tx[i] <- res_t[["LY_K3"]]
          psa_results$LY_K4a_Tx[i] <- res_t[["LY_K4a"]]
          psa_results$LY_K4b_Tx[i] <- res_t[["LY_K4b"]]
        }
        
        # --- C. Calculate Outcomes ---
        if(page1$use_evly()) {
          psa_results <- psa_results %>%
            mutate(
              Delta_Cost = Cost_Tx - Cost_Base,
              Delta_QALY = evLY_Tx - evLY_Base,  # Using evLY instead
              ICER = Delta_Cost / Delta_QALY,
              NMB = (Delta_QALY * wtp_threshold) - Delta_Cost
            )
        } else {
          psa_results <- psa_results %>%
            mutate(
              Delta_Cost = Cost_Tx - Cost_Base,
              Delta_QALY = QALY_Tx - QALY_Base,
              ICER = Delta_Cost / Delta_QALY,
              NMB = (Delta_QALY * wtp_threshold) - Delta_Cost
            )
        }
        
        # --- D. Calculate WTP Range Based on 95% CI of ICER ---
        # Filter out extreme ICER values (when Delta_QALY is near zero)
        icer_filtered <- psa_results$ICER[abs(psa_results$Delta_QALY) > 0.001]

        if(length(icer_filtered) > 0) {
          icer_lower <- quantile(icer_filtered, 0.025, na.rm = TRUE)
          icer_upper <- quantile(icer_filtered, 0.975, na.rm = TRUE)

          # Set reasonable bounds (ensure lower is at least 0, add padding)
          wtp_min <- max(0, icer_lower * 0.8)
          wtp_max <- icer_upper * 1.2

          # Ensure minimum range
          if(wtp_max - wtp_min < 50000) {
            wtp_max <- wtp_min + 50000
          }

          wtp_range <- seq(wtp_min, wtp_max, length.out = 100)
        } else {
          # Fallback to default range if ICER calculation fails
          wtp_range <- seq(0, 200000, by = 5000)
        }

        # --- E. CEAC Calculations ---
        ceac_data <- data.frame(WTP = numeric(), Strategy = character(), Probability = numeric())

        # Use evLY or QALY based on selection
        qaly_base_col <- if(page1$use_evly()) psa_results$evLY_Base else psa_results$QALY_Base
        qaly_tx_col <- if(page1$use_evly()) psa_results$evLY_Tx else psa_results$QALY_Tx

        for(w in wtp_range) {
          nmb_base <- (qaly_base_col * w) - psa_results$Cost_Base
          nmb_tx   <- (qaly_tx_col * w)   - psa_results$Cost_Tx

          tx_wins <- nmb_tx > nmb_base
          prob_tx <- mean(tx_wins)
          prob_base <- 1 - prob_tx

          ceac_data <- rbind(ceac_data,
                             data.frame(WTP = w, Strategy = base_group, Probability = prob_base),
                             data.frame(WTP = w, Strategy = "Hypothetical", Probability = prob_tx))
        }

        # --- F. EVPI Calculations ---
        evpi_results <- data.frame(WTP = numeric(), EVPI = numeric())
        for (w in wtp_range) {
          nmb_base_vec <- (qaly_base_col * w) - psa_results$Cost_Base
          nmb_tx_vec   <- (qaly_tx_col * w)   - psa_results$Cost_Tx
          
          # Perfect Info
          best_nmb_per_iter <- pmax(nmb_base_vec, nmb_tx_vec)
          expected_value_perfect_info <- mean(best_nmb_per_iter)
          
          # Current Info
          mean_nmb_base <- mean(nmb_base_vec)
          mean_nmb_tx   <- mean(nmb_tx_vec)
          max_expected_value_current <- max(mean_nmb_base, mean_nmb_tx)
          
          # EVPI
          val_evpi <- expected_value_perfect_info - max_expected_value_current
          evpi_results <- rbind(evpi_results, data.frame(WTP = w, EVPI = val_evpi))
        }
        
        return(list(psa = psa_results, ceac = ceac_data, evpi = evpi_results, base_group = base_group, n_sim = n_sim, wtp = wtp_threshold, use_evly = page1$use_evly()))
      })
    })

    # 0. Summary Statistics Table
    output$psa_summary_table <- renderDT({
      req(psa_data_R())
      res <- psa_data_R()

      # Calculate mean and 95% CI for each metric
      calc_ci <- function(x) {
        mean_val <- mean(x, na.rm = TRUE)
        lower_ci <- quantile(x, 0.025, na.rm = TRUE)
        upper_ci <- quantile(x, 0.975, na.rm = TRUE)
        return(c(mean_val, lower_ci, upper_ci))
      }

      # Calculate total Life Years (sum across all states)
      ly_base <- rowSums(res$psa[, c("LY_K1_Base", "LY_K2_Base", "LY_K3_Base", "LY_K4a_Base", "LY_K4b_Base")], na.rm = TRUE)
      ly_tx <- rowSums(res$psa[, c("LY_K1_Tx", "LY_K2_Tx", "LY_K3_Tx", "LY_K4a_Tx", "LY_K4b_Tx")], na.rm = TRUE)

      # Determine label based on use_evly
      outcome_label <- if(res$use_evly) "evLY" else "QALY"

      # Build summary table
      summary_df <- data.frame(
        Metric = c(
          paste0("Total Cost - ", res$base_group),
          "Total Cost - Treatment",
          paste0("Total ", outcome_label, "s - ", res$base_group),
          paste0("Total ", outcome_label, "s - Treatment"),
          paste0("Total Life Years - ", res$base_group),
          "Total Life Years - Treatment",
          "Incremental Cost",
          paste0("Incremental ", outcome_label, "s"),
          paste0("ICER ($/", outcome_label, ")"),
          "Net Monetary Benefit ($)"
        ),
        Mean = numeric(10),
        Lower_95CI = numeric(10),
        Upper_95CI = numeric(10)
      )

      # Fill in the values
      summary_df[1, 2:4] <- calc_ci(res$psa$Cost_Base)
      summary_df[2, 2:4] <- calc_ci(res$psa$Cost_Tx)
      summary_df[3, 2:4] <- calc_ci(res$psa$QALY_Base)
      summary_df[4, 2:4] <- calc_ci(res$psa$QALY_Tx)
      summary_df[5, 2:4] <- calc_ci(ly_base)
      summary_df[6, 2:4] <- calc_ci(ly_tx)
      summary_df[7, 2:4] <- calc_ci(res$psa$Delta_Cost)
      summary_df[8, 2:4] <- calc_ci(res$psa$Delta_QALY)

      # For ICER, filter out extreme values (when Delta_QALY is near zero)
      icer_filtered <- res$psa$ICER[abs(res$psa$Delta_QALY) > 0.001]
      if(length(icer_filtered) > 0) {
        summary_df[9, 2:4] <- calc_ci(icer_filtered)
      } else {
        summary_df[9, 2:4] <- c(NA, NA, NA)
      }

      summary_df[10, 2:4] <- calc_ci(res$psa$NMB)

      # Format the table
      datatable(
        summary_df,
        options = list(
          pageLength = 10,
          dom = 't',
          ordering = FALSE
        ),
        rownames = FALSE,
        colnames = c("Metric", "Mean", "Lower 95% CI", "Upper 95% CI")
      ) %>%
        formatCurrency(c("Mean", "Lower_95CI", "Upper_95CI"),
                      rows = c(1, 2, 7, 9, 10),
                      digits = 0) %>%
        formatRound(c("Mean", "Lower_95CI", "Upper_95CI"),
                   rows = c(3, 4, 5, 6, 8),
                   digits = 2)
    })

    # 0b. Detailed CI Table (by Health State)
    output$detailed_ci_table <- renderDT({
      req(psa_data_R())
      res <- psa_data_R()
      psa_data <- res$psa

      # Helper function to calculate mean and 95% CI
      calc_ci <- function(x) {
        mean_val <- mean(x, na.rm = TRUE)
        lower_ci <- quantile(x, 0.025, na.rm = TRUE)
        upper_ci <- quantile(x, 0.975, na.rm = TRUE)
        return(c(mean_val, lower_ci, upper_ci))
      }

      # Build confidence intervals table for requested metrics
      ci_df <- data.frame(
        Metric = character(),
        Health_State = character(),
        Mean = numeric(),
        Lower_95CI = numeric(),
        Upper_95CI = numeric(),
        stringsAsFactors = FALSE
      )

      # Life Years by State (K1-4a only as requested)
      ly_states <- c("K1", "K2", "K3", "K4a")
      for(state in ly_states) {
        ly_base_col <- paste0("LY_", state, "_Base")
        ly_tx_col <- paste0("LY_", state, "_Tx")

        if(ly_base_col %in% colnames(psa_data) && ly_tx_col %in% colnames(psa_data)) {
          # Base arm
          ci_vals <- calc_ci(psa_data[[ly_base_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = paste0("Life Years (", res$base_group, ")"),
            Health_State = state,
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))

          # Treatment arm
          ci_vals <- calc_ci(psa_data[[ly_tx_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = "Life Years (Treatment)",
            Health_State = state,
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }
      }

      # QALYs by State (K1-4a only as requested)
      for(state in ly_states) {
        qaly_base_col <- paste0("QALY_", state, "_Base")
        qaly_tx_col <- paste0("QALY_", state, "_Tx")

        if(qaly_base_col %in% colnames(psa_data) && qaly_tx_col %in% colnames(psa_data)) {
          # Base arm
          ci_vals <- calc_ci(psa_data[[qaly_base_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = paste0("QALYs (", res$base_group, ")"),
            Health_State = state,
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))

          # Treatment arm
          ci_vals <- calc_ci(psa_data[[qaly_tx_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = "QALYs (Treatment)",
            Health_State = state,
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }
      }

      # Recurring Costs
      if("Recurring_Cost_Base" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Recurring_Cost_Base)
        ci_df <- rbind(ci_df, data.frame(
          Metric = paste0("Recurring Costs (", res$base_group, ")"),
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }
      if("Recurring_Cost_Tx" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Recurring_Cost_Tx)
        ci_df <- rbind(ci_df, data.frame(
          Metric = "Recurring Costs (Treatment)",
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }

      # Transition Costs
      if("Trans_Cost_Base" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Trans_Cost_Base)
        ci_df <- rbind(ci_df, data.frame(
          Metric = paste0("Transition Costs (", res$base_group, ")"),
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }
      if("Trans_Cost_Tx" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Trans_Cost_Tx)
        ci_df <- rbind(ci_df, data.frame(
          Metric = "Transition Costs (Treatment)",
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }

      # Drug Costs
      if("Drug_Cost_Base" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Drug_Cost_Base)
        ci_df <- rbind(ci_df, data.frame(
          Metric = paste0("Drug Costs (", res$base_group, ")"),
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }
      if("Drug_Cost_Tx" %in% colnames(psa_data)) {
        ci_vals <- calc_ci(psa_data$Drug_Cost_Tx)
        ci_df <- rbind(ci_df, data.frame(
          Metric = "Drug Costs (Treatment)",
          Health_State = "Total",
          Mean = ci_vals[1],
          Lower_95CI = ci_vals[2],
          Upper_95CI = ci_vals[3]
        ))
      }

      # Format and display table
      datatable(
        ci_df,
        options = list(
          pageLength = 20,
          scrollX = TRUE,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel'),
          ordering = TRUE
        ),
        extensions = 'Buttons',
        rownames = FALSE,
        colnames = c("Metric", "Health State", "Mean", "Lower 95% CI", "Upper 95% CI")
      ) %>%
        formatRound(columns = c("Mean", "Lower_95CI", "Upper_95CI"), digits = 3)
    })

    # Download handler for detailed CI table
    output$download_detailed_ci <- downloadHandler(
      filename = function() {
        paste0("detailed_confidence_intervals_", Sys.Date(), ".csv")
      },
      content = function(file) {
        req(psa_data_R())
        res <- psa_data_R()
        psa_data <- res$psa

        # Helper function to calculate mean and 95% CI
        calc_ci <- function(x) {
          mean_val <- mean(x, na.rm = TRUE)
          lower_ci <- quantile(x, 0.025, na.rm = TRUE)
          upper_ci <- quantile(x, 0.975, na.rm = TRUE)
          return(c(mean_val, lower_ci, upper_ci))
        }

        # Build confidence intervals table
        ci_df <- data.frame(
          Metric = character(),
          Health_State = character(),
          Mean = numeric(),
          Lower_95CI = numeric(),
          Upper_95CI = numeric(),
          stringsAsFactors = FALSE
        )

        # Life Years by State (K1-4a only as requested)
        ly_states <- c("K1", "K2", "K3", "K4a")
        for(state in ly_states) {
          ly_base_col <- paste0("LY_", state, "_Base")
          ly_tx_col <- paste0("LY_", state, "_Tx")

          if(ly_base_col %in% colnames(psa_data) && ly_tx_col %in% colnames(psa_data)) {
            ci_vals <- calc_ci(psa_data[[ly_base_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = paste0("Life Years (", res$base_group, ")"),
              Health_State = state,
              Mean = ci_vals[1],
              Lower_95CI = ci_vals[2],
              Upper_95CI = ci_vals[3]
            ))

            ci_vals <- calc_ci(psa_data[[ly_tx_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = "Life Years (Treatment)",
              Health_State = state,
              Mean = ci_vals[1],
              Lower_95CI = ci_vals[2],
              Upper_95CI = ci_vals[3]
            ))
          }
        }

        # QALYs by State (K1-4a only as requested)
        for(state in ly_states) {
          qaly_base_col <- paste0("QALY_", state, "_Base")
          qaly_tx_col <- paste0("QALY_", state, "_Tx")

          if(qaly_base_col %in% colnames(psa_data) && qaly_tx_col %in% colnames(psa_data)) {
            ci_vals <- calc_ci(psa_data[[qaly_base_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = paste0("QALYs (", res$base_group, ")"),
              Health_State = state,
              Mean = ci_vals[1],
              Lower_95CI = ci_vals[2],
              Upper_95CI = ci_vals[3]
            ))

            ci_vals <- calc_ci(psa_data[[qaly_tx_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = "QALYs (Treatment)",
              Health_State = state,
              Mean = ci_vals[1],
              Lower_95CI = ci_vals[2],
              Upper_95CI = ci_vals[3]
            ))
          }
        }

        # Recurring Costs
        if("Recurring_Cost_Base" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Recurring_Cost_Base)
          ci_df <- rbind(ci_df, data.frame(
            Metric = paste0("Recurring Costs (", res$base_group, ")"),
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }
        if("Recurring_Cost_Tx" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Recurring_Cost_Tx)
          ci_df <- rbind(ci_df, data.frame(
            Metric = "Recurring Costs (Treatment)",
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }

        # Transition Costs
        if("Trans_Cost_Base" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Trans_Cost_Base)
          ci_df <- rbind(ci_df, data.frame(
            Metric = paste0("Transition Costs (", res$base_group, ")"),
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }
        if("Trans_Cost_Tx" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Trans_Cost_Tx)
          ci_df <- rbind(ci_df, data.frame(
            Metric = "Transition Costs (Treatment)",
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }

        # Drug Costs
        if("Drug_Cost_Base" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Drug_Cost_Base)
          ci_df <- rbind(ci_df, data.frame(
            Metric = paste0("Drug Costs (", res$base_group, ")"),
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }
        if("Drug_Cost_Tx" %in% colnames(psa_data)) {
          ci_vals <- calc_ci(psa_data$Drug_Cost_Tx)
          ci_df <- rbind(ci_df, data.frame(
            Metric = "Drug Costs (Treatment)",
            Health_State = "Total",
            Mean = ci_vals[1],
            Lower_95CI = ci_vals[2],
            Upper_95CI = ci_vals[3]
          ))
        }

        write.csv(ci_df, file, row.names = FALSE)
      }
    )

    # 1. CE Plane Plot
    output$psa_plane <- renderPlot({
      req(psa_data_R())
      res <- psa_data_R()

      # Determine label based on use_evly
      outcome_label <- if(res$use_evly) "evLY" else "QALY"

      # Calculate axis limits with padding
      x_range <- range(res$psa$Delta_QALY, na.rm = TRUE)
      y_range <- range(res$psa$Delta_Cost, na.rm = TRUE)
      x_padding <- diff(x_range) * 0.1
      y_padding <- diff(y_range) * 0.1

      ggplot(res$psa, aes(x = Delta_QALY, y = Delta_Cost)) +
        geom_point(alpha = 0.4, color = "steelblue") +
        geom_vline(xintercept = 0, linetype = "dashed") +
        geom_hline(yintercept = 0, linetype = "dashed") +
        geom_abline(slope = res$wtp, intercept = 0, linetype = "dashed", color = "red") +
        labs(title = paste0("PSA (Comparator: ", res$base_group, ")"),
             subtitle = paste0(res$n_sim, " Iterations"),
             x = paste0("Incremental ", outcome_label, "s"), y = "Incremental Cost ($)") +
        scale_x_continuous(limits = c(x_range[1] - x_padding, x_range[2] + x_padding)) +
        scale_y_continuous(labels = dollar_format(),
                          limits = c(y_range[1] - y_padding, y_range[2] + y_padding)) +
        theme_minimal() +
        theme(plot.margin = margin(10, 20, 10, 10))
    })
    
    # 2. CEAC Plot
    output$ceac_plot <- renderPlotly({
      req(psa_data_R())
      res <- psa_data_R()

      # Determine outcome label
      outcome_label <- if(res$use_evly) "evLY" else "QALY"

      # Create ggplot
      p <- ggplot(res$ceac, aes(x = WTP, y = Probability, color = Strategy, group = Strategy)) +
        geom_line(size = 1.2) +
        scale_x_continuous(labels = dollar_format()) +
        scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
        labs(title = "Cost-Effectiveness Acceptability Curve (CEAC)",
             subtitle = paste("Comparator:", res$base_group, "| Range based on 95% CI of ICER"),
             x = paste0("Willingness-to-Pay Threshold ($/", outcome_label, ")"),
             y = "Probability Cost-Effective") +
        theme_minimal() +
        theme(legend.position = "bottom",
              legend.title = element_blank())

      # Convert to plotly with custom hover text
      ggplotly(p, tooltip = "all") %>%
        layout(hovermode = "x unified",
               legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2))
    })
    
    # 3. EVPI Plot
    output$evpi_plot <- renderPlotly({
      req(psa_data_R())
      res <- psa_data_R()

      # Determine outcome label
      outcome_label <- if(res$use_evly) "evLY" else "QALY"

      # Create ggplot
      p <- ggplot(res$evpi, aes(x = WTP, y = EVPI)) +
        geom_area(fill = "steelblue", alpha = 0.4) +
        geom_line(color = "steelblue", size = 1) +
        scale_x_continuous(labels = dollar_format()) +
        scale_y_continuous(labels = dollar_format(), limits = c(0, NA)) +
        labs(title = "Expected Value of Perfect Information (EVPI)",
             subtitle = paste("Comparator:", res$base_group, "| Range based on 95% CI of ICER"),
             x = paste0("Willingness-to-Pay Threshold ($/", outcome_label, ")"),
             y = "EVPI ($)") +
        theme_minimal()

      # Convert to plotly with custom hover text
      ggplotly(p, tooltip = "all") %>%
        layout(hovermode = "x unified")
    })

    # 4. Download Handler for PSA Results
    output$download_psa <- downloadHandler(
      filename = function() {
        paste0("PSA_Results_", Sys.Date(), ".csv")
      },
      content = function(file) {
        req(psa_data_R())
        write.csv(psa_data_R()$psa, file, row.names = FALSE)
      }
    )

    # Return PSA data for use by other modules
    return(list(
      psa_data = psa_data_R
    ))

  })
}