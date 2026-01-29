# ---- App.r ------
library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(readr)
library(gtools) # For Dirichlet distribution sampling

# Source page modules
source("R/home_page.R")
source("R/page1.R")
source("R/page2.R")
source("R/page3.R")
source("R/page4.R")
source("R/page5.R")
source("R/page6.R")

# Source model logic
source("R/Modeling/model_inputs.R")
source("R/Modeling/economic_engine.R")

# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "ALS Cost-Effectiveness"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("Epidemiologic Inputs", tabName = "page1", icon = icon("chart-line")),
      menuItem("Cost & Utility Inputs", tabName = "page2", icon = icon("dollar-sign")),
      menuItem("OWSA", tabName = "page3", icon = icon("chart-bar")),
      menuItem("PSA", tabName = "page4", icon = icon("dice")),
      menuItem("Deterministic Results", tabName = "page5", icon = icon("table")),
      menuItem("Price Solver", tabName = "page6", icon = icon("calculator"))
    )
  ),
  dashboardBody(
    tabItems(
      home_page_ui("home"),
      page1_ui("page1"),
      page2_ui("page2"),
      page3_ui("page3"),
      page4_ui("page4"),
      page5_ui("page5"),
      page6_ui("page6")
    )
  )
)

# Define server
server <- function(input, output, session) {
  
  # 1. Initialize and Load Static Data
  static_data_R <- reactiveVal(NULL)
  
  observeEvent(TRUE, {
    # Ensure these files exist in your "ModelInputs" folder
    life_table_data <- read.csv("ModelInputs/life_table.csv")
    static_data_R(list(
      life_table = life_table_data,
      trans_probs = transition_probabilities
    ))
    # print("Static Model Data Loaded.")
  }, once = TRUE) 
  
  # 2. Call Module Servers
  home_page_server("home")
  page1_results <- page1_server("page1")
  page2_results <- page2_server("page2")
  
  # 3. Reactive Base Case Calculation
  base_case_R <- reactive({
    # Validate inputs exist before running
    req(static_data_R(),
        page1_results$hr_control_progression(),
        page2_results$cost_data(),
        page2_results$utility_data(),
        page1_results$control_treatment_group(),
        page1_results$treatment_treatment_group(),
        page1_results$hr_tx_progression()
        )

    # print(page1_results$hr_tx_progression)
    static_data <- static_data_R()
    
    # A. Update Static Data with current inputs
    static_data$init_dist <- page1_results$input_distribution()
    static_data$cost_vectors <- clean_costs(page2_results$cost_data(), perspective = page1_results$perspective())
    static_data$util_vectors <- clean_utility(page2_results$utility_data(), perspective = page1_results$perspective())
    
    # B. Get Group Names
    control_group_name <- page1_results$control_treatment_group()
    treatment_group_name <- page1_results$treatment_treatment_group()
    
    # C. Create Common Parameter List (Shared inputs)
    params_common <- list(
      # Hypothetical Treatment HRs/RRs
      hr_tx_progression = page1_results$hr_tx_progression(),
      hr_tx_4a_4b = page1_results$hr_tx_4a_4b(),
      hr_tx_death = page1_results$hr_tx_death(),
      rr_tx_progression = page1_results$rr_tx_progression(),
      rr_tx_death = page1_results$rr_tx_death(),

      # Placeholder HRs/RRs
      hr_placeholder_progression = page1_results$hr_placeholder_progression(),
      hr_placeholder_4a_4b = page1_results$hr_placeholder_4a_4b(),
      hr_placeholder_death = page1_results$hr_placeholder_death(),
      rr_placeholder_progression = page1_results$rr_placeholder_progression(),
      rr_placeholder_death = page1_results$rr_placeholder_death(),

      # Edarvone HRs/RRs
      hr_edarv_progression = page1_results$hr_edarv_progression(),
      hr_edarv_4a_4b = page1_results$hr_edarv_4a_4b(),
      hr_edarv_death = page1_results$hr_edarv_death(),
      rr_edarv_death = page1_results$rr_edarv_death(),

      # Control HRs/RRs
      hr_control_progression = page1_results$hr_control_progression(),
      hr_control_4a_4b = page1_results$hr_control_4a_4b(),
      hr_control_death = page1_results$hr_control_death(),
      rr_control_progression = page1_results$rr_control_progression(),
      rr_control_death = page1_results$rr_control_death(),

      # Treatment Benefits
      tx_benefit_tx = page1_results$tx_benefit_tx(),
      tx_benefit_control = page1_results$tx_benefit_control(),
      tx_benefit_placeholder = page1_results$tx_benefit_placeholder(),
      tx_benefit_edarv = page1_results$tx_benefit_edarv(),

      # Discontinuation Probabilities
      p_disc_tx = page1_results$tx_disc_probability(),
      p_disc_control = page1_results$control_disc_probability(),
      p_disc_placeholder = page1_results$placeholder_disc_probability(),
      p_disc_edarv = page1_results$Edarvone_disc_probability(),

      # General Parameters
      iv_use = page1_results$iv_use(),
      drug_coverage = page1_results$drug_coverage(),
      discount_rate = page1_results$discount_rate(),
      min_age = page1_results$min_age(),
      max_age = page1_results$max_age(),
      lifetable_option = page1_results$lifetable_option(),
      perspective = page1_results$perspective(),
      life_table = static_data$life_table,
      life_table_option_caregivers = page1_results$lifetable_option_caregivers(),
      caregiver_99 = page1_results$caregiver_99(),
      hyp_tx_initiation_stages = page1_results$hyp_tx_initiation_stages(),
      hyp_tx_frequency = page1_results$hyp_tx_frequency(),
      hyp_include_riluzole = page1_results$hyp_include_riluzole(),
      placeholder_tx_initiation_stages = page1_results$placeholder_tx_initiation_stages(),
      placeholder_tx_frequency = page1_results$placeholder_tx_frequency(),
      placeholder_include_riluzole = page1_results$placeholder_include_riluzole(),
      placeholder_delay_hr_rr = page1_results$placeholder_delay_hr_rr(),

      # Pass group names for reference
      control_group_name = control_group_name,
      treatment_group_name = treatment_group_name
    )
    
    # D. create Specific Parameter Lists for Control vs Treatment Arms
    params_control <- params_common
    params_control$tx_group <- control_group_name
    params_control$control_group <- control_group_name 
    
    params_treatment <- params_common
    params_treatment$tx_group <- treatment_group_name
    params_treatment$control_group <- control_group_name
    
    # E. Run Model
    res_c <- run_model_wrapper(params_control, static_data, page1_results$half_cycle_correction(), group_option = "group1")
    res_t <- run_model_wrapper(params_treatment, static_data, page1_results$half_cycle_correction(), group_option = "group2")

    # F. Calculate evLY (extrapolated Life Years/QALYs) for both arms
    # Get u_ext from utility data
    utility_df <- page2_results$utility_data()
    u_ext_row <- utility_df[utility_df$name == "u_ext", ]
    u_ext_annual <- if(nrow(u_ext_row) > 0) {
      # Use Live value if available, otherwise use Default.utility
      if(!is.na(u_ext_row$Live) && u_ext_row$Live != "") {
        as.numeric(u_ext_row$Live)
      } else if(!is.na(u_ext_row$User.Input) && u_ext_row$User.Input != "") {
        as.numeric(u_ext_row$User.Input)
      } else {
        as.numeric(u_ext_row$Default.utility)
      }
    } else {
      0.851  # Default fallback value
    }

    # Convert annual utility to monthly (divide by 12 since model uses monthly cycles)
    u_ext <- u_ext_annual 

    # Add evLY column to control trace (for control, evLY = cycle_QALYs)
    res_c$trace$evLY <- res_c$trace$cycle_QALYs

    # Add evLY column to treatment trace
    # If LY_treatment > LY_control: evLY = cycle_QALYs + (LY_treatment - LY_control) * u_ext
    # Otherwise: evLY = cycle_QALYs
    ly_diff <- res_t$trace$cycle_LYs - res_c$trace$cycle_LYs
    res_t$trace$evLY <- ifelse(ly_diff > 0,
                               res_t$trace$cycle_QALYs + (ly_diff * u_ext*res_t$trace$Discount),
                               res_t$trace$cycle_QALYs)

    # Calculate total evLY for both arms
    res_c$evLY <- sum(res_c$trace$evLY, na.rm = TRUE)
    res_t$evLY <- sum(res_t$trace$evLY, na.rm = TRUE)

    # Return everything needed for analysis modules
    return(list(
      res_c = res_c,
      res_t = res_t,
      # Pass the specific params objects so PSA/OWSA can clone them easily
      params_control = params_control,
      params_treatment = params_treatment,
      static_data_populated = static_data
    ))
  })
  
  # 4. Call Analysis Modules
  page3_server("page3", page1_results, page2_results, base_case_R)
  page4_results <- page4_server("page4", page1_results, page2_results, base_case_R)
  page5_server("page5", page1_results, page2_results, base_case_R, page4_results)
  page6_server("page6", page1_results, page2_results, base_case_R)
}

# Run app
shinyApp(ui, server)