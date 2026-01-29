# ---- Page 5 Module ----
source("R/Modeling/model_inputs.R")
source("R/Modeling/modeling_module.R")
library("tidyr")
library("ggplot2")

page5_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page5",
    fluidRow(
      box(
        title = "Deterministic Results", width = 12, solidHeader = TRUE, status = "info",
        actionButton(ns("show_box"), "Run Deterministic Analysis", icon = icon("eye"))
      )
    ),
    fluidRow(
      uiOutput(ns("utility_box_output"))
    ), 
    fluidRow(
      uiOutput(ns("control_modeling_utility_output"))
    ), 
    fluidRow(
      uiOutput(ns("case_modeling_utility_output"))
    ), 
    fluidRow(
      uiOutput(ns("control_modeling_graph_output"))
    ), 
    fluidRow(
      uiOutput(ns("case_modeling_graph_output"))
    ), 
    fluidRow(
      uiOutput(ns("control_cost_output"))
    ), 
    fluidRow(
      uiOutput(ns("case_cost_output"))
    )
  )
}

page5_server <- function(id, page1, page2) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    life_table <- read.csv("ModelInputs/life_table.csv")
    #########################################################################################
    ######################                UTILITY        ###################################
    #########################################################################################
    observe({
      req(page2$utility_data())
      df <- page2$utility_data()
      print("Utility data changed:")
      print(head(df))
    })
    # Create the results box UI
    output$utility_box_output <- renderUI({
      req(input$show_box)  # only show once button is clicked
      box(
        title = "Results",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        DTOutput(ns("utility_table"))
      )
    })
    
    # Render results table and make it reactive to both button & data changes
    output$utility_table <- DT::renderDT({
      req(input$show_box)
      df <- page2$utility_data() # stays live if reactive changes
      df$Live <- ifelse(
        is.na(df$User.Input) | df$User.Input == ""|!is.numeric(df$User.Input),
        df$Default.utility,
        df$User.Input
      )
      DT::datatable(df, editable = FALSE, options = list(pageLength = 10))
    })
    #########################################################################################
    ######################                MARKOV          ###################################
    #########################################################################################
    
    
    
    
    
    
    
    #4. Output simplified table
    
    observe({
      req(page1$control_markov_matrix())
      control_markov_matrix_obj <- page1$control_markov_matrix()
      print("Markov matrix changed:")
      print(head(control_markov_matrix_obj))
    })
    
    
    observe({
      req(page1$treatment_markov_matrix())
      treatment_markov_matrix_obj <- page1$treatment_markov_matrix()
      print("Markov matrix changed:")
      print(head(treatment_markov_matrix_obj))
    })
    
    
    #3. Option to download, but not view
    ##Get markov utilities case
    ##Get markov utilities control
    
    #UI
    output$control_modeling_utility_output <- renderUI({
      req(input$show_box)  # only show once button is clicked
      box(
        title = "Control Utilities",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        DTOutput(ns("control_modeling_utility_results_table"))
      )
    })
    
    #Server
    output$control_modeling_utility_results_table <- DT::renderDT({
      #MARKOV MODEDLING HERE!!!
      req(input$show_box, page2$utility_data())
      
      matrix <- run_markov(markov_matrix =page1$control_markov_matrix(), life_table = life_table, initial_input_distribution = page1$input_distribution(), min_age = page1$min_age(), max_age = page1$max_age())
      utility_data <- page2$utility_data()
      #print(df)
      print(utility_data)
      
      utility_vector <- clean_utility(utility_df = page2$utility_data(), perspective = "P")
      print(utility_vector)
      result_weighted <- sweep(matrix[, c("K1", "K2", "K3", "K4a", "K4b")], 2, utility_vector, "*")
      print(result_weighted)
      #df <- page1$control_markov_matrix() # stays live if reactive changes
      DT::datatable(result_weighted, editable = FALSE, options = list(pageLength = 10))
    })
    
    #UI
    output$case_modeling_utility_output <- renderUI({
      req(input$show_box)  # only show once button is clicked
      box(
        title = "Case Utilities",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        DTOutput(ns("case_modeling_utility_results_table"))
      )
    })
    
    #Server
    output$case_modeling_utility_results_table <- DT::renderDT({
      #MARKOV MODEDLING HERE!!!
      req(input$show_box, page2$utility_data())
      
      matrix <- run_markov(markov_matrix =page1$treatment_markov_matrix(), life_table = life_table, initial_input_distribution = page1$input_distribution(), min_age = page1$min_age(), max_age = page1$max_age())
      utility_data <- page2$utility_data()
      #print(df)
      print(utility_data)
      
      utility_vector <- clean_utility(utility_df = page2$utility_data(), perspective = "P")
      print(utility_vector)
      result_weighted <- sweep(matrix[, c("K1", "K2", "K3", "K4a", "K4b")], 2, utility_vector, "*")
      print(result_weighted)
      #df <- page1$control_markov_matrix() # stays live if reactive changes
      DT::datatable(result_weighted, editable = FALSE, options = list(pageLength = 10))
    })
    
    
    
    
    
    
    
    
    #1. Option to view a line graph of the progression of each of the diseases by stage
    ##Get markov simulation case df
    # UI
    output$control_modeling_graph_output <- renderUI({
      req(input$show_box)
      
      box(
        title = "Control Markov Matrix",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        plotOutput(ns("control_modeling_results_graph"))
      )
    })
    
    # Server
    output$control_modeling_results_graph <- renderPlot({
      req(input$show_box)
      
      mat <- run_markov(
        markov_matrix = page1$control_markov_matrix(),
        life_table = life_table,
        initial_input_distribution = page1$input_distribution(),
        min_age = page1$min_age(),
        max_age = page1$max_age()
      )
      
      mat <- as.data.frame(mat)
      long_data <- tidyr::pivot_longer(
        mat,
        cols = c("K1", "K2", "K3", "K4a", "K4b"),
        names_to = "State",
        values_to = "Probability"
      )
      
      ggplot(long_data, aes(x = Age, y = Probability, color = State)) +
        geom_line(linewidth = 1) +
        theme_minimal() +
        labs(title = "Markov Trace Control", x = "Age", y = "Proportion of Cohort")
    })
    
    ##Get markov simulation control df
    # UI
    output$case_modeling_graph_output <- renderUI({
      req(input$show_box)
      
      box(
        title = "Treatment Markov Matrix",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        plotOutput(ns("case_modeling_results_graph"))
      )
    })
    
    # Server
    output$case_modeling_results_graph <- renderPlot({
      req(input$show_box)
      
      mat <- run_markov(
        markov_matrix = page1$treatment_markov_matrix(),
        life_table = life_table,
        initial_input_distribution = page1$input_distribution(),
        min_age = page1$min_age(),
        max_age = page1$max_age()
      )
      
      mat <- as.data.frame(mat)
      long_data <- tidyr::pivot_longer(
        mat,
        cols = c("K1", "K2", "K3", "K4a", "K4b"),
        names_to = "State",
        values_to = "Probability"
      )
      
      ggplot(long_data, aes(x = Age, y = Probability, color = State)) +
        geom_line(linewidth = 1) +
        theme_minimal() +
        labs(title = "Markov Trace Case", x = "Age", y = "Proportion of Cohort")
    })
    
    
    #2. Option to download, but not view
    ##Get markov costs case
    #UI
    output$case_cost_output <- renderUI({
      req(input$show_box)  # only show once button is clicked
      box(
        title = "Case costs",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        DTOutput(ns("case_cost_results_table"))
      )
    })
    
    #Server
    output$case_cost_results_table <- DT::renderDT({
      req(input$show_box, page2$cost_data())
      resultrun <- run_markov(markov_matrix =page1$treatment_markov_matrix(), life_table = life_table, initial_input_distribution = page1$input_distribution(), min_age = page1$min_age(), max_age = page1$max_age())
      
      current_costs <- clean_costs(page2$cost_data(), perspective = "P")
      rc <- current_costs$recurring    # Vector: K1, K2, K3, K4a, K4b
      tc <- current_costs$transitional # Vector: K1, K2, K3, K4a, K4b
      
      n_rows <- nrow(resultrun)
      cost_trans_total <- numeric(n_rows)
      resultrun_df <- as.data.frame(resultrun)
      n_rows <- nrow(resultrun_df) # Define n_rows for the loop
      
      discount <- resultrun_df$Discount 
      
      resultrun_df$c_K1 <- resultrun_df$K1  * rc["K1"]* discount
      resultrun_df$c_K2 <- resultrun_df$K2  * rc["K2"]* discount
      resultrun_df$c_K3 <- resultrun_df$K3  * rc["K3"]* discount
      resultrun_df$c_K4a <- resultrun_df$K4a  * rc["K4a"]* discount
      resultrun_df$c_K4b <- resultrun_df$K4b  * rc["K4b"]* discount
      
      resultrun_df$recurring_cost <- (
        (resultrun_df$K1  * rc["K1"]) +
          (resultrun_df$K2  * rc["K2"]) +
          (resultrun_df$K3  * rc["K3"]) +
          (resultrun_df$K4a * rc["K4a"]) +
          (resultrun_df$K4b * rc["K4b"])
      ) * discount
      
      cost_trans_total <- numeric(n_rows)
      
      for(i in 2:n_rows) {
        
        # Extract previous row. 
        # Note: When extracting a single row, use [ ] to access columns by name.
        p_prev <- resultrun_df[i-1, ] 
        
        # --- Cumulative Transition Logic ---
        # (Assuming 'markov_matrix' is your probability table and 'tc' is transition costs)
        
        # 1. Transitions TO K2
        cost_to_k2 <- p_prev["K1"] * tc["K2"] * matrix["K1","K2"]
        
        # 2. Transitions TO K3
        cost_to_k3 <- (p_prev["K1"] * (tc["K2"] + tc["K3"]) * matrix["K1", "K3"]) + 
          (p_prev["K2"] * (tc["K3"]) * matrix["K2", "K3"])
        
        # 3. Transitions TO K4a
        cost_to_k4a <- (p_prev["K1"] * (tc["K2"] + tc["K3"] + tc["K4a"]) * matrix["K1", "K4a"]) + 
          (p_prev["K2"] * (tc["K3"] + tc["K4a"]) * matrix["K2", "K4a"]) + 
          (p_prev["K3"] * (tc["K4a"]) * matrix["K3", "K4a"])
        
        # 4. Transitions TO K4b
        cost_to_k4b <- (p_prev["K1"] * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"]) * matrix["K1", "K4b"]) + 
          (p_prev["K2"] * (tc["K3"] + tc["K4a"] + tc["K4b"]) * matrix["K2", "K4b"]) + 
          (p_prev["K3"] * (tc["K4a"] + tc["K4b"]) * matrix["K3", "K4b"]) +
          (p_prev["K4a"] * (tc["K4b"]) * matrix["K4a", "K4b"])
        
        # Sum and Discount (using 'discount' vector defined earlier)
        cost_trans_total[i] <- (cost_to_k2 + cost_to_k3 + cost_to_k4a + cost_to_k4b) * discount[i]
      }
      resultrun_df$transition_cost <- cost_trans_total
      resultrun_df$total_cost <- as.numeric(resultrun_df$recurring_cost) + as.numeric(resultrun_df$transition_cost)
      
      ###Note, I did not seperate out the transitional cost of Kings disease states
      resultrun_df <- resultrun_df[c("c_K1", "c_K2", "c_K3", "c_K4a", "c_K4b", "recurring_cost", "transition_cost", "total_cost")]
      #df <- page1$control_markov_matrix() # stays live if reactive changes
      DT::datatable(resultrun_df, editable = FALSE, options = list(pageLength = 10))
    })
    
    
    
    ##Get markov costs control
    #UI
    output$control_cost_output <- renderUI({
      req(input$show_box)  # only show once button is clicked
      box(
        title = "Control costs",
        width = 12,
        solidHeader = TRUE,
        status = "success",
        DTOutput(ns("control_cost_results_table"))
      )
    })
    
    #Server
    output$control_cost_results_table <- DT::renderDT({
      req(input$show_box, page2$cost_data())
      resultrun <- run_markov(markov_matrix =page1$control_markov_matrix(), life_table = life_table, initial_input_distribution = page1$input_distribution(), min_age = page1$min_age(), max_age = page1$max_age())
      
      current_costs <- clean_costs(page2$cost_data(), perspective = "P")
      rc <- current_costs$recurring    # Vector: K1, K2, K3, K4a, K4b
      tc <- current_costs$transitional # Vector: K1, K2, K3, K4a, K4b
      
      n_rows <- nrow(resultrun)
      cost_trans_total <- numeric(n_rows)
      resultrun_df <- as.data.frame(resultrun)
      n_rows <- nrow(resultrun_df) # Define n_rows for the loop
      
      discount <- resultrun_df$Discount 
      
      resultrun_df$c_K1 <- resultrun_df$K1  * rc["K1"]* discount
      resultrun_df$c_K2 <- resultrun_df$K2  * rc["K2"]* discount
      resultrun_df$c_K3 <- resultrun_df$K3  * rc["K3"]* discount
      resultrun_df$c_K4a <- resultrun_df$K4a  * rc["K4a"]* discount
      resultrun_df$c_K4b <- resultrun_df$K4b  * rc["K4b"]* discount
      
      resultrun_df$recurring_cost <- (
        (resultrun_df$K1  * rc["K1"]) +
          (resultrun_df$K2  * rc["K2"]) +
          (resultrun_df$K3  * rc["K3"]) +
          (resultrun_df$K4a * rc["K4a"]) +
          (resultrun_df$K4b * rc["K4b"])
      ) * discount
      
      cost_trans_total <- numeric(n_rows)
      
      for(i in 2:n_rows) {
        
        # Extract previous row. 
        # Note: When extracting a single row, use [ ] to access columns by name.
        p_prev <- resultrun_df[i-1, ] 
        
        # --- Cumulative Transition Logic ---
        # (Assuming 'markov_matrix' is your probability table and 'tc' is transition costs)
        
        # 1. Transitions TO K2
        cost_to_k2 <- p_prev["K1"] * tc["K2"] * matrix["K1","K2"]
        
        # 2. Transitions TO K3
        cost_to_k3 <- (p_prev["K1"] * (tc["K2"] + tc["K3"]) * matrix["K1", "K3"]) + 
          (p_prev["K2"] * (tc["K3"]) * matrix["K2", "K3"])
        
        # 3. Transitions TO K4a
        cost_to_k4a <- (p_prev["K1"] * (tc["K2"] + tc["K3"] + tc["K4a"]) * matrix["K1", "K4a"]) + 
          (p_prev["K2"] * (tc["K3"] + tc["K4a"]) * matrix["K2", "K4a"]) + 
          (p_prev["K3"] * (tc["K4a"]) * matrix["K3", "K4a"])
        
        # 4. Transitions TO K4b
        cost_to_k4b <- (p_prev["K1"] * (tc["K2"] + tc["K3"] + tc["K4a"] + tc["K4b"]) * matrix["K1", "K4b"]) + 
          (p_prev["K2"] * (tc["K3"] + tc["K4a"] + tc["K4b"]) * matrix["K2", "K4b"]) + 
          (p_prev["K3"] * (tc["K4a"] + tc["K4b"]) * matrix["K3", "K4b"]) +
          (p_prev["K4a"] * (tc["K4b"]) * matrix["K4a", "K4b"])
        
        # Sum and Discount (using 'discount' vector defined earlier)
        cost_trans_total[i] <- (cost_to_k2 + cost_to_k3 + cost_to_k4a + cost_to_k4b) * discount[i]
      }
      resultrun_df$transition_cost <- cost_trans_total
      resultrun_df$total_cost <- as.numeric(resultrun_df$recurring_cost) + as.numeric(resultrun_df$transition_cost)
      
      ###Note, I did not seperate out the transitional cost of Kings disease states
      resultrun_df <- resultrun_df[c("c_K1", "c_K2", "c_K3", "c_K4a", "c_K4b", "recurring_cost", "transition_cost", "total_cost")]
      #df <- page1$control_markov_matrix() # stays live if reactive changes
      DT::datatable(resultrun_df, editable = FALSE, options = list(pageLength = 10))
    })
    
    
  })
}
