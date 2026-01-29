# --- page3.R ---

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(scales)
library(DT) 

page3_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page3",
    fluidRow(
      box(
        title = "Run One-Way Sensitivity Analysis (OWSA)",
        width = 12,
        solidHeader = TRUE,
        status = "primary",
        actionButton(ns("show_box"), "Run Tornado Analysis", icon = icon("gear")),
        p("Varying key inputs (costs, utilities, HR) based on the OWSA variability % set in Epidemiologic Inputs to assess impact on ICER.")
      )
    ),
    fluidRow(
      box(width = 12, title = "Tornado Diagram", status = "primary", solidHeader = TRUE,
          plotOutput(ns("tornado_plot"), height = "600px"),
          br(),
          downloadButton(ns("download_owsa"), "Download All OWSA Results", icon = icon("download"))
      )
    ),
    fluidRow(
      box(width = 12, title = "OWSA Results Table (All Parameters)", status = "info", solidHeader = TRUE,
          DT::dataTableOutput(ns("owsa_table"))
      )
    )
  )
}

page3_server <- function(id, page1, page2, base_case_R) {
  moduleServer(id, function(input, output, session) {
    
    source("R/Modeling/economic_engine.R")
    
    # --- Reactive: Run OWSA Analysis ---
    tornado_data_R <- eventReactive(input$show_box, {
      # Require the base_case_R to be ready
      req(base_case_R(), page2$cost_data(), page2$utility_data())
      
      # 1. Pull Base Case Data from App.R
      base_case_obj <- base_case_R()
      
      my_static_data <- base_case_obj$static_data_populated
      p_base_def     <- base_case_obj$params_control
      p_treat_def    <- base_case_obj$params_treatment
      use_hcc        <- page1$half_cycle_correction()
      base_group     <- page1$control_treatment_group()
      perspective    <- page1$perspective()
      
      # Calculate Base ICER 
      res_c <- base_case_obj$res_c
      res_t <- base_case_obj$res_t

      d_cost_base <- res_t[["Cost"]] - res_c[["Cost"]]

      # Use evLY or QALY based on user selection
      if(page1$use_evly()) {
        d_qaly_base <- (res_t[["evLY"]] - res_c[["evLY"]])/12
      } else {
        d_qaly_base <- res_t[["QALY"]] - res_c[["QALY"]]
      }

      base_icer   <- as.numeric(d_cost_base / d_qaly_base)
      
      # 2. Prepare Parameter Table
      cost_df <- page2$cost_data()
      util_df <- page2$utility_data()
      
      # Reset Live columns
      cost_df$Live <- cost_df$Default.cost
      util_df$Live <- util_df$Default.utility
      
      param_table <- bind_rows(
        cost_df %>% select(name, value = Live) %>% mutate(type = "cost"),
        util_df %>% select(name, value = Live) %>% mutate(type = "utility")
      )

      # Add Clinical Parameters - Hypothetical Treatment (conditionally)
      if(page1$include_hr_tx_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Progression (Hypothetical)", value = as.numeric(page1$hr_tx_progression()), type = "hr_tx_progression"))
      }
      if(page1$include_hr_tx_4a_4b()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR 4a-4b (Hypothetical)", value = as.numeric(page1$hr_tx_4a_4b()), type = "hr_tx_4a_4b"))
      }
      if(page1$include_hr_tx_death()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Death (Hypothetical)", value = as.numeric(page1$hr_tx_death()), type = "hr_tx_death"))
      }
      if(page1$include_rr_tx_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "RR Progression (Hypothetical)", value = as.numeric(page1$rr_tx_progression()), type = "rr_tx_progression"))
      }
      if(page1$include_tx_benefit_tx()) {
        param_table <- bind_rows(param_table, data.frame(name = "Treatment Benefit (Hypothetical)", value = as.numeric(page1$tx_benefit_tx()), type = "tx_benefit_tx"))
      }
      if(page1$include_p_disc_tx()) {
        param_table <- bind_rows(param_table, data.frame(name = "Discontinuation Probability (Hypothetical)", value = as.numeric(page1$tx_disc_probability()), type = "p_disc_tx"))
      }

      # Add Clinical Parameters - Placeholder (conditionally)
      if(page1$include_hr_placeholder_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Progression (Placeholder)", value = as.numeric(page1$hr_placeholder_progression()), type = "hr_placeholder_progression"))
      }
      if(page1$include_hr_placeholder_4a_4b()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR 4a-4b (Placeholder)", value = as.numeric(page1$hr_placeholder_4a_4b()), type = "hr_placeholder_4a_4b"))
      }
      if(page1$include_hr_placeholder_death()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Death (Placeholder)", value = as.numeric(page1$hr_placeholder_death()), type = "hr_placeholder_death"))
      }
      if(page1$include_rr_placeholder_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "RR Progression (Placeholder)", value = as.numeric(page1$rr_placeholder_progression()), type = "rr_placeholder_progression"))
      }
      if(page1$include_tx_benefit_placeholder()) {
        param_table <- bind_rows(param_table, data.frame(name = "Treatment Benefit (Placeholder)", value = as.numeric(page1$tx_benefit_placeholder()), type = "tx_benefit_placeholder"))
      }
      if(page1$include_p_disc_placeholder()) {
        param_table <- bind_rows(param_table, data.frame(name = "Discontinuation Probability (Placeholder)", value = as.numeric(page1$placeholder_disc_probability()), type = "p_disc_placeholder"))
      }

      # Add Clinical Parameters - Edarvone (conditionally)
      if(page1$include_hr_edarv_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Progression (Edarvone)", value = as.numeric(page1$hr_edarv_progression()), type = "hr_edarv_progression"))
      }
      if(page1$include_hr_edarv_4a_4b()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR 4a-4b (Edarvone)", value = as.numeric(page1$hr_edarv_4a_4b()), type = "hr_edarv_4a_4b"))
      }
      if(page1$include_hr_edarv_death()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Death (Edarvone)", value = as.numeric(page1$hr_edarv_death()), type = "hr_edarv_death"))
      }
      if(page1$include_tx_benefit_edarv()) {
        param_table <- bind_rows(param_table, data.frame(name = "Treatment Benefit (Edarvone)", value = as.numeric(page1$tx_benefit_edarv()), type = "tx_benefit_edarv"))
      }
      if(page1$include_p_disc_edarv()) {
        param_table <- bind_rows(param_table, data.frame(name = "Discontinuation Probability (Edarvone)", value = as.numeric(page1$Edarvone_disc_probability()), type = "p_disc_edarv"))
      }

      # Add Clinical Parameters - Control (conditionally)
      if(page1$include_hr_control_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Progression (Control)", value = as.numeric(page1$hr_control_progression()), type = "hr_control_progression"))
      }
      if(page1$include_hr_control_4a_4b()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR 4a-4b (Control)", value = as.numeric(page1$hr_control_4a_4b()), type = "hr_control_4a_4b"))
      }
      if(page1$include_hr_control_death()) {
        param_table <- bind_rows(param_table, data.frame(name = "HR Death (Control)", value = as.numeric(page1$hr_control_death()), type = "hr_control_death"))
      }
      if(page1$include_rr_control_progression()) {
        param_table <- bind_rows(param_table, data.frame(name = "RR Progression (Control)", value = as.numeric(page1$rr_control_progression()), type = "rr_control_progression"))
      }
      if(page1$include_tx_benefit_control()) {
        param_table <- bind_rows(param_table, data.frame(name = "Treatment Benefit (Control)", value = as.numeric(page1$tx_benefit_control()), type = "tx_benefit_control"))
      }
      if(page1$include_p_disc_control()) {
        param_table <- bind_rows(param_table, data.frame(name = "Discontinuation Probability (Control)", value = as.numeric(page1$control_disc_probability()), type = "p_disc_control"))
      }

      # Add Individual Transition Probability Parameters (conditionally)
      # Get base transition probabilities from static data
      base_tp <- my_static_data$trans_probs

      # K1 transitions
      if(page1$include_tp_K1_K1()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "K1"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→K1", value = tp_val, type = "tp_K1_K1"))
      }
      if(page1$include_tp_K1_K2()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "K2"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→K2", value = tp_val, type = "tp_K1_K2"))
      }
      if(page1$include_tp_K1_K3()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "K3"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→K3", value = tp_val, type = "tp_K1_K3"))
      }
      if(page1$include_tp_K1_K4a()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "K4a"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→K4a", value = tp_val, type = "tp_K1_K4a"))
      }
      if(page1$include_tp_K1_K4b()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "K4b"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→K4b", value = tp_val, type = "tp_K1_K4b"))
      }
      if(page1$include_tp_K1_D()) {
        tp_val <- base_tp$Probability[base_tp$From == "K1" & base_tp$To == "D"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K1→D", value = tp_val, type = "tp_K1_D"))
      }

      # K2 transitions
      if(page1$include_tp_K2_K2()) {
        tp_val <- base_tp$Probability[base_tp$From == "K2" & base_tp$To == "K2"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K2→K2", value = tp_val, type = "tp_K2_K2"))
      }
      if(page1$include_tp_K2_K3()) {
        tp_val <- base_tp$Probability[base_tp$From == "K2" & base_tp$To == "K3"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K2→K3", value = tp_val, type = "tp_K2_K3"))
      }
      if(page1$include_tp_K2_K4a()) {
        tp_val <- base_tp$Probability[base_tp$From == "K2" & base_tp$To == "K4a"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K2→K4a", value = tp_val, type = "tp_K2_K4a"))
      }
      if(page1$include_tp_K2_K4b()) {
        tp_val <- base_tp$Probability[base_tp$From == "K2" & base_tp$To == "K4b"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K2→K4b", value = tp_val, type = "tp_K2_K4b"))
      }
      if(page1$include_tp_K2_D()) {
        tp_val <- base_tp$Probability[base_tp$From == "K2" & base_tp$To == "D"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K2→D", value = tp_val, type = "tp_K2_D"))
      }

      # K3 transitions
      if(page1$include_tp_K3_K3()) {
        tp_val <- base_tp$Probability[base_tp$From == "K3" & base_tp$To == "K3"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K3→K3", value = tp_val, type = "tp_K3_K3"))
      }
      if(page1$include_tp_K3_K4a()) {
        tp_val <- base_tp$Probability[base_tp$From == "K3" & base_tp$To == "K4a"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K3→K4a", value = tp_val, type = "tp_K3_K4a"))
      }
      if(page1$include_tp_K3_K4b()) {
        tp_val <- base_tp$Probability[base_tp$From == "K3" & base_tp$To == "K4b"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K3→K4b", value = tp_val, type = "tp_K3_K4b"))
      }
      if(page1$include_tp_K3_D()) {
        tp_val <- base_tp$Probability[base_tp$From == "K3" & base_tp$To == "D"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K3→D", value = tp_val, type = "tp_K3_D"))
      }

      # K4a transitions
      if(page1$include_tp_K4a_K4a()) {
        tp_val <- base_tp$Probability[base_tp$From == "K4a" & base_tp$To == "K4a"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K4a→K4a", value = tp_val, type = "tp_K4a_K4a"))
      }
      if(page1$include_tp_K4a_K4b()) {
        tp_val <- base_tp$Probability[base_tp$From == "K4a" & base_tp$To == "K4b"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K4a→K4b", value = tp_val, type = "tp_K4a_K4b"))
      }
      if(page1$include_tp_K4a_D()) {
        tp_val <- base_tp$Probability[base_tp$From == "K4a" & base_tp$To == "D"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K4a→D", value = tp_val, type = "tp_K4a_D"))
      }

      # K4b transitions
      if(page1$include_tp_K4b_K4b()) {
        tp_val <- base_tp$Probability[base_tp$From == "K4b" & base_tp$To == "K4b"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K4b→K4b", value = tp_val, type = "tp_K4b_K4b"))
      }
      if(page1$include_tp_K4b_D()) {
        tp_val <- base_tp$Probability[base_tp$From == "K4b" & base_tp$To == "D"]
        param_table <- bind_rows(param_table, data.frame(name = "TP: K4b→D", value = tp_val, type = "tp_K4b_D"))
      }

      # Get OWSA variability from page1
      owsa_var <- page1$owsa_variability()

      # Calculate +/- ranges based on user input
      param_table <- param_table %>%
        mutate(
          low_input = value * (1 - owsa_var),
          high_input = value * (1 + owsa_var)
        ) %>%
        filter(value != 0)
      
      # Initialize Results
      icer_results <- data.frame(
        Parameter = character(),
        ICER_Low_Input = numeric(),
        ICER_High_Input = numeric(),
        Range_Width = numeric(),
        stringsAsFactors = FALSE
      )
      
      # 3. OWSA Loop
      withProgress(message = 'Running OWSA...', value = 0, {
        
        for(i in 1:nrow(param_table)) {
          incProgress(1/nrow(param_table), detail = paste("Parameter", i))
          
          row <- param_table[i, ]
          p_name <- row$name
          p_type <- row$type
          
          # Function to calculate ICER for a specific input value
          calc_scenario_icer <- function(input_val) {

            # Create temp copies
            t_costs <- cost_df
            t_utils <- util_df
            t_static_data <- my_static_data

            # Reset params to base
            p_base_loop <- p_base_def
            p_treat_loop <- p_treat_def

            # Update the specific parameter
            if (p_type == "cost") {
              t_costs[t_costs$name == p_name, "Live"] <- input_val
            } else if (p_type == "utility") {
              t_utils[t_utils$name == p_name, "Live"] <- input_val
            }
            # Individual Transition Probability Parameters
            else if (grepl("^tp_", p_type)) {
              # For individual transition probabilities, update the specific transition
              # and renormalize the row to sum to 1

              # Extract From and To states from p_type (e.g., "tp_K1_K2" -> From="K1", To="K2")
              parts <- strsplit(p_type, "_")[[1]]
              from_state <- parts[2]
              to_state <- paste(parts[3:length(parts)], collapse="_")

              # Find the row index for this transition
              tp_idx <- which(t_static_data$trans_probs$From == from_state &
                             t_static_data$trans_probs$To == to_state)

              if(length(tp_idx) > 0) {
                # Update the specific transition probability
                t_static_data$trans_probs$Probability[tp_idx] <- input_val

                # Renormalize the row to sum to 1
                from_state_idx <- which(t_static_data$trans_probs$From == from_state)
                row_sum <- sum(t_static_data$trans_probs$Probability[from_state_idx])
                t_static_data$trans_probs$Probability[from_state_idx] <-
                  t_static_data$trans_probs$Probability[from_state_idx] / row_sum
              }
            }
            # Hypothetical Treatment Parameters
            else if (p_type == "hr_tx_progression") {
              p_treat_loop$hr_tx_progression <- input_val
              p_base_loop$hr_tx_progression <- input_val
            } else if (p_type == "hr_tx_4a_4b") {
              p_treat_loop$hr_tx_4a_4b <- input_val
              p_base_loop$hr_tx_4a_4b <- input_val
            } else if (p_type == "hr_tx_death") {
              p_treat_loop$hr_tx_death <- input_val
              p_base_loop$hr_tx_death <- input_val
            } else if (p_type == "rr_tx_progression") {
              p_treat_loop$rr_tx_progression <- input_val
              p_base_loop$rr_tx_progression <- input_val
            } else if (p_type == "tx_benefit_tx") {
              p_treat_loop$tx_benefit_tx <- input_val
              p_base_loop$tx_benefit_tx <- input_val
            } else if (p_type == "p_disc_tx") {
              p_treat_loop$p_disc_tx <- input_val
              p_base_loop$p_disc_tx <- input_val
            }
            # Placeholder Parameters
            else if (p_type == "hr_placeholder_progression") {
              p_treat_loop$hr_placeholder_progression <- input_val
              p_base_loop$hr_placeholder_progression <- input_val
            } else if (p_type == "hr_placeholder_4a_4b") {
              p_treat_loop$hr_placeholder_4a_4b <- input_val
              p_base_loop$hr_placeholder_4a_4b <- input_val
            } else if (p_type == "hr_placeholder_death") {
              p_treat_loop$hr_placeholder_death <- input_val
              p_base_loop$hr_placeholder_death <- input_val
            } else if (p_type == "rr_placeholder_progression") {
              p_treat_loop$rr_placeholder_progression <- input_val
              p_base_loop$rr_placeholder_progression <- input_val
            } else if (p_type == "tx_benefit_placeholder") {
              p_treat_loop$tx_benefit_placeholder <- input_val
              p_base_loop$tx_benefit_placeholder <- input_val
            } else if (p_type == "p_disc_placeholder") {
              p_treat_loop$p_disc_placeholder <- input_val
              p_base_loop$p_disc_placeholder <- input_val
            }
            # Edarvone Parameters
            else if (p_type == "hr_edarv_progression") {
              p_treat_loop$hr_edarv_progression <- input_val
              p_base_loop$hr_edarv_progression <- input_val
            } else if (p_type == "hr_edarv_4a_4b") {
              p_treat_loop$hr_edarv_4a_4b <- input_val
              p_base_loop$hr_edarv_4a_4b <- input_val
            } else if (p_type == "hr_edarv_death") {
              p_treat_loop$hr_edarv_death <- input_val
              p_base_loop$hr_edarv_death <- input_val
            } else if (p_type == "tx_benefit_edarv") {
              p_treat_loop$tx_benefit_edarv <- input_val
              p_base_loop$tx_benefit_edarv <- input_val
            } else if (p_type == "p_disc_edarv") {
              p_treat_loop$p_disc_edarv <- input_val
              p_base_loop$p_disc_edarv <- input_val
            }
            # Control Parameters
            else if (p_type == "hr_control_progression") {
              p_treat_loop$hr_control_progression <- input_val
              p_base_loop$hr_control_progression <- input_val
            } else if (p_type == "hr_control_4a_4b") {
              p_treat_loop$hr_control_4a_4b <- input_val
              p_base_loop$hr_control_4a_4b <- input_val
            } else if (p_type == "hr_control_death") {
              p_treat_loop$hr_control_death <- input_val
              p_base_loop$hr_control_death <- input_val
            } else if (p_type == "rr_control_progression") {
              p_treat_loop$rr_control_progression <- input_val
              p_base_loop$rr_control_progression <- input_val
            } else if (p_type == "tx_benefit_control") {
              p_treat_loop$tx_benefit_control <- input_val
              p_base_loop$tx_benefit_control <- input_val
            } else if (p_type == "p_disc_control") {
              p_treat_loop$p_disc_control <- input_val
              p_base_loop$p_disc_control <- input_val
            }
            
            # Clean Vectors
            current_cost_vecs <- clean_costs(t_costs, perspective = perspective)
            current_util_vecs <- clean_utility(t_utils, perspective = perspective)
            
            # Inject vectors into BOTH arms
            p_base_loop$cost_vectors  <- current_cost_vecs
            p_base_loop$util_vectors  <- current_util_vecs
            p_base_loop$perspective   <- perspective
            p_treat_loop$cost_vectors <- current_cost_vecs
            p_treat_loop$util_vectors <- current_util_vecs
            p_treat_loop$perspective  <- perspective
            
            # Run Both Arms
            # Use t_static_data which may have updated transition probabilities
            run_b <- run_model_wrapper(p_base_loop, t_static_data, use_hcc, group_option = "group1")
            run_t <- run_model_wrapper(p_treat_loop, t_static_data, use_hcc, group_option = "group2")

            # Calculate evLY for both arms if needed
            if(page1$use_evly()) {
              # Get u_ext from utility data
              u_ext_row <- t_utils[t_utils$name == "u_ext", ]
              u_ext_annual <- if(nrow(u_ext_row) > 0) {
                if(!is.na(u_ext_row$Live) && u_ext_row$Live != "") {
                  as.numeric(u_ext_row$Live)
                } else if(!is.na(u_ext_row$User.Input) && u_ext_row$User.Input != "") {
                  as.numeric(u_ext_row$User.Input)
                } else {
                  as.numeric(u_ext_row$Default.utility)
                }
              } else {
                0.851
              }
              u_ext <- u_ext_annual

              # Calculate evLY for both arms
              run_b$trace$evLY <- run_b$trace$cycle_QALYs
              ly_diff <- run_t$trace$cycle_LYs - run_b$trace$cycle_LYs
              run_t$trace$evLY <- ifelse(ly_diff > 0,
                                         run_t$trace$cycle_QALYs + (ly_diff * u_ext * run_t$trace$Discount),
                                         run_t$trace$cycle_QALYs)

              run_b$evLY <- sum(run_b$trace$evLY, na.rm = TRUE)
              run_t$evLY <- sum(run_t$trace$evLY, na.rm = TRUE)
            }

            # Calc ICER
            d_cost <- run_t[["Cost"]] - run_b[["Cost"]]

            if(page1$use_evly()) {
              d_qaly <- (run_t[["evLY"]] - run_b[["evLY"]])/12
            } else {
              d_qaly <- run_t[["QALY"]] - run_b[["QALY"]]
            }

            return(d_cost / d_qaly)
          }
          
          # --- Calculate Low/High ---
          icer_low_input  <- calc_scenario_icer(row$low_input)
          icer_high_input <- calc_scenario_icer(row$high_input)
          
          # Store
          width <- abs(icer_high_input - icer_low_input)
          icer_results[i, ] <- c(p_name, icer_low_input, icer_high_input, width)
        }
      })
      
      # Numeric conversion
      icer_results$ICER_Low_Input <- as.numeric(icer_results$ICER_Low_Input)
      icer_results$ICER_High_Input <- as.numeric(icer_results$ICER_High_Input)
      icer_results$Range_Width <- as.numeric(icer_results$Range_Width)
      
      return(list(icer_results = icer_results, base_icer = base_icer, base_group = base_group, use_evly = page1$use_evly()))
    })
    
    # --- Render Tornado Plot ---
    output$tornado_plot <- renderPlot({
      req(tornado_data_R())

      data <- tornado_data_R()
      icer_results <- data$icer_results
      base_icer <- data$base_icer
      base_group <- data$base_group
      use_evly <- data$use_evly
      owsa_var <- page1$owsa_variability()

      # Determine label based on use_evly
      outcome_label <- if(use_evly) "evLY" else "QALY"

      # Top 10 Drivers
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
             subtitle = paste("Base Case ICER: $", format(round(base_icer,0), big.mark=","), "/", outcome_label, " | Variation: +/-", scales::percent(owsa_var), sep=""),
             y = paste0("ICER ($/", outcome_label, ")"), x = "Parameter") +
        scale_y_continuous(labels = scales::dollar_format())
    })

    # --- Render OWSA Results Table ---
    output$owsa_table <- DT::renderDataTable({
      req(tornado_data_R())

      data <- tornado_data_R()
      icer_results <- data$icer_results
      base_icer <- data$base_icer
      base_group <- data$base_group
      owsa_var <- page1$owsa_variability()

      # Sort by Range_Width descending to show most influential parameters first
      icer_results_sorted <- icer_results %>%
        arrange(desc(Range_Width)) %>%
        mutate(
          Base_Case_ICER = base_icer,
          Comparator = base_group,
          Variation = paste0("+/-", scales::percent(owsa_var))
        ) %>%
        select(Parameter, ICER_Low_Input, ICER_High_Input, Range_Width, Base_Case_ICER, Comparator, Variation)

      # Format for display
      DT::datatable(
        icer_results_sorted,
        options = list(
          pageLength = 25,
          scrollX = TRUE,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel')
        ),
        extensions = 'Buttons',
        rownames = FALSE,
        colnames = c(
          'Parameter',
          paste0('ICER at -', scales::percent(owsa_var)),
          paste0('ICER at +', scales::percent(owsa_var)),
          'Range Width',
          'Base Case ICER',
          'Comparator',
          'Variation'
        )
      ) %>%
        DT::formatCurrency(c('ICER_Low_Input', 'ICER_High_Input', 'Range_Width', 'Base_Case_ICER'),
                          currency = "$", digits = 0)
    })

    # --- Download Handler for All OWSA Results ---
    output$download_owsa <- downloadHandler(
      filename = function() {
        paste0("OWSA_Results_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        req(tornado_data_R())

        data <- tornado_data_R()
        icer_results <- data$icer_results
        base_icer <- data$base_icer
        base_group <- data$base_group
        owsa_var <- page1$owsa_variability()

        # Sort by Range_Width descending to show most influential parameters first
        icer_results_sorted <- icer_results %>%
          arrange(desc(Range_Width))

        # Add base case information as additional columns for context
        icer_results_sorted <- icer_results_sorted %>%
          mutate(
            Base_Case_ICER = base_icer,
            Comparator = base_group,
            Variation_Range = paste0("+/- ", scales::percent(owsa_var))
          ) %>%
          select(Parameter, ICER_Low_Input, ICER_High_Input, Range_Width,
                 Base_Case_ICER, Comparator, Variation_Range)

        write.csv(icer_results_sorted, file, row.names = FALSE)
      }
    )
  })
}