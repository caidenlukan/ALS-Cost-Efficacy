# --- page6.R: Price Solver Module ---
library(shiny)
library(shinydashboard)

page6_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page6",
    fluidRow(
      box(
        title = "Drug Price Solver",
        status = "primary",
        solidHeader = TRUE,
        width = 12,
        p("Calculate the drug price at which the treatment becomes cost-effective at your desired threshold."),
        p(strong("Note:"), "This solver adjusts the treatment drug cost to find the price point where the ICER equals your specified threshold.")
      )
    ),
    fluidRow(
      box(
        title = "Solver Settings",
        status = "warning",
        solidHeader = TRUE,
        width = 6,
        uiOutput(ns("comparison_info")),
        hr(),
        selectInput(
          ns("outcome_measure"),
          "Select Outcome Measure:",
          choices = c("QALY" = "qaly", "evLY" = "evly"),
          selected = "qaly"
        ),
        numericInput(
          ns("target_threshold"),
          "Target Threshold ($/QALY or $/evLY):",
          value = 150000,
          min = 0,
          step = 1000
        ),
        numericInput(
          ns("solver_tolerance"),
          "Solver Tolerance ($):",
          value = 100,
          min = 1,
          step = 10
        ),
        numericInput(
          ns("max_iterations"),
          "Maximum Iterations:",
          value = 50,
          min = 10,
          max = 200,
          step = 10
        ),
        hr(),
        actionButton(ns("run_solver"), "Run Solver",
                     class = "btn-success btn-lg",
                     style = "width: 100%;"),
        br(), br(),
        uiOutput(ns("solver_status"))
      ),
      box(
        title = "Solver Results",
        status = "success",
        solidHeader = TRUE,
        width = 6,
        uiOutput(ns("solver_results_ui"))
      )
    ),
    fluidRow(
      box(
        title = "Cost-Effectiveness at Target Price",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        tableOutput(ns("ce_summary_table"))
      )
    )
  )
}

page6_server <- function(id, page1, page2, base_case_R) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    library(scales)

    # Reactive value to store solver results
    solver_results <- reactiveVal(NULL)

    # Display comparison information
    output$comparison_info <- renderUI({
      model_output <- base_case_R()
      req(model_output)

      treatment_group <- model_output$params_treatment$tx_group
      control_group <- model_output$params_control$tx_group

      tagList(
        h5(strong("Current Comparison:")),
        p(sprintf("Treatment: %s vs Control: %s", treatment_group, control_group)),
        p(sprintf("Solver will adjust: %s drug cost", treatment_group))
      )
    })

    # Function to run the model with a specific drug price
    run_model_with_price <- function(drug_price, outcome_measure) {
      # Get the base case model output
      model_output <- base_case_R()
      req(model_output, model_output$params_control, model_output$params_treatment,
          model_output$static_data_populated)

      # Clone the parameters
      params_control <- model_output$params_control
      params_treatment <- model_output$params_treatment
      static_data <- model_output$static_data_populated

      # Modify the treatment drug cost in static_data
      # Find which drug we're modifying based on treatment group
      treatment_group <- params_treatment$tx_group

      # Update cost vectors with new drug price
      # Drug costs are in static_data$cost_vectors$drugs
      cost_vectors <- static_data$cost_vectors

      # Determine which drug cost to modify
      # Need to update both monthly and initial costs
      if (treatment_group == "Hypothetical") {
        # For hypothetical treatment, update hyp_tx_cost
        cost_vectors$drugs$hyp_tx_cost <- drug_price
        #cost_vectors$drugs$hyp_tx_initiation <- drug_price  # Also update initiation cost
      } else if (treatment_group == "Placeholder") {
        # For placeholder/AMX, update monthly and initial costs
        cost_vectors$drugs$amx_monthly <- drug_price + 216.77
        cost_vectors$drugs$amx_initial <- 3*drug_price + 3*216.77 #3 injections in first month with additional cost of the lumbar puncture
      } else if (treatment_group == "Edarvone") {
        # For Edarvone, update monthly and initial costs
        cost_vectors$drugs$edarv_monthly <- drug_price
        cost_vectors$drugs$edarv_initial <- drug_price
      } else {
        # For control group comparisons
        cost_vectors$drugs$amx_monthly <- drug_price
        cost_vectors$drugs$amx_initial <- drug_price
      }

      static_data$cost_vectors <- cost_vectors

      # Re-run the model with new drug price
      source("R/Modeling/economic_engine.R")

      res_c <- run_model_wrapper(params_control, static_data,
                                  page1$half_cycle_correction(),
                                  group_option = "group1")
      res_t <- run_model_wrapper(params_treatment, static_data,
                                  page1$half_cycle_correction(),
                                  group_option = "group2")

      # Calculate evLY (same logic as base_case_R in app.R)
      utility_df <- page2$utility_data()
      u_ext_row <- utility_df[utility_df$name == "u_ext", ]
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

      res_c$trace$evLY <- res_c$trace$cycle_QALYs
      ly_diff <- res_t$trace$cycle_LYs - res_c$trace$cycle_LYs
      res_t$trace$evLY <- ifelse(ly_diff > 0,
                                 res_t$trace$cycle_QALYs + (ly_diff * u_ext * res_t$trace$Discount),
                                 res_t$trace$cycle_QALYs)

      # Calculate outcomes
      delta_c <- res_t$Cost - res_c$Cost
      delta_q <- res_t$QALY - res_c$QALY

      evly_control <- sum(res_c$trace$evLY, na.rm = TRUE)
      evly_treatment <- sum(res_t$trace$evLY, na.rm = TRUE)
      delta_evly <- (evly_treatment - evly_control) / 12  # Convert to annual

      if (outcome_measure == "qaly") {
        icer <- delta_c / delta_q
        delta_outcome <- delta_q
      } else {  # evly
        icer <- delta_c / delta_evly
        delta_outcome <- delta_evly
      }

      return(list(
        icer = icer,
        delta_c = delta_c,
        delta_outcome = delta_outcome,
        res_c = res_c,
        res_t = res_t,
        drug_price = drug_price
      ))
    }

    # Solver logic using binary search
    observeEvent(input$run_solver, {
      req(input$target_threshold, input$outcome_measure, input$solver_tolerance, input$max_iterations)

      # Show progress
      output$solver_status <- renderUI({
        tagList(
          tags$div(
            class = "alert alert-info",
            icon("spinner", class = "fa-spin"),
            " Running solver... This may take a moment."
          )
        )
      })

      target_threshold <- input$target_threshold
      outcome_measure <- input$outcome_measure
      tolerance <- input$solver_tolerance
      max_iter <- input$max_iterations

      tryCatch({
        # Get baseline model to determine initial search range
        baseline <- run_model_with_price(0, outcome_measure)

        # If treatment is already dominated or delta_outcome <= 0, solver won't work
        if (baseline$delta_outcome <= 0) {
          output$solver_status <- renderUI({
            tagList(
              tags$div(
                class = "alert alert-danger",
                icon("exclamation-triangle"),
                " Solver cannot run: Treatment does not provide positive incremental outcomes."
              )
            )
          })
          solver_results(NULL)
          return()
        }

        # Binary search for the price
        # Lower bound: 0, Upper bound: start high enough to make it not cost-effective
        low <- 0
        high <- baseline$delta_c + (target_threshold * baseline$delta_outcome * 2)

        iteration <- 0
        best_result <- NULL

        while (iteration < max_iter && (high - low) > tolerance) {
          iteration <- iteration + 1
          mid <- (low + high) / 2

          result <- run_model_with_price(mid, outcome_measure)

          # Check if we've found a good solution
          if (abs(result$icer - target_threshold) < tolerance) {
            best_result <- result
            break
          }

          # Adjust search bounds
          if (result$icer < target_threshold) {
            # ICER too low, can increase price
            low <- mid
          } else {
            # ICER too high, need to decrease price
            high <- mid
          }

          best_result <- result
        }

        # Store results
        solver_results(best_result)

        # Update status
        output$solver_status <- renderUI({
          tagList(
            tags$div(
              class = "alert alert-success",
              icon("check-circle"),
              sprintf(" Solver completed in %d iterations.", iteration)
            )
          )
        })

      }, error = function(e) {
        output$solver_status <- renderUI({
          tagList(
            tags$div(
              class = "alert alert-danger",
              icon("exclamation-triangle"),
              sprintf(" Error: %s", e$message)
            )
          )
        })
        solver_results(NULL)
      })
    })

    # Display solver results
    output$solver_results_ui <- renderUI({
      results <- solver_results()
      req(results)

      outcome_label <- if(input$outcome_measure == "qaly") "QALY" else "evLY"

      # Get baseline ICER for comparison
      baseline <- base_case_R()
      baseline_delta_c <- baseline$res_t$Cost - baseline$res_c$Cost
      if(input$outcome_measure == "qaly") {
        baseline_delta_outcome <- baseline$res_t$QALY - baseline$res_c$QALY
      } else {
        baseline_evly_c <- sum(baseline$res_c$trace$evLY, na.rm = TRUE) / 12
        baseline_evly_t <- sum(baseline$res_t$trace$evLY, na.rm = TRUE) / 12
        baseline_delta_outcome <- baseline_evly_t - baseline_evly_c
      }
      baseline_icer <- baseline_delta_c / baseline_delta_outcome

      # Get baseline drug cost
      treatment_group <- baseline$params_treatment$tx_group
      if (treatment_group == "Hypothetical") {
        baseline_drug_cost <- baseline$static_data_populated$cost_vectors$drugs$hyp_tx_cost
      } else if (treatment_group == "Placeholder") {
        baseline_drug_cost <- baseline$static_data_populated$cost_vectors$drugs$amx_monthly
      } else if (treatment_group == "Edarvone") {
        baseline_drug_cost <- baseline$static_data_populated$cost_vectors$drugs$edarv_monthly
      } else {
        baseline_drug_cost <- baseline$static_data_populated$cost_vectors$drugs$amx_monthly
      }

      tagList(
        h4("Target Drug Price:"),
        h2(style = "color: #00a65a;", dollar(round(results$drug_price, 0))),
        p(style = "color: #999;", sprintf("(Baseline: %s)", dollar(round(baseline_drug_cost, 0)))),
        hr(),
        h5("At Target Price:"),
        tags$ul(
          tags$li(sprintf("ICER: %s per %s", dollar(round(results$icer, 0)), outcome_label)),
          tags$li(sprintf("Incremental Cost: %s", dollar(round(results$delta_c, 0)))),
          tags$li(sprintf("Incremental %s: %.3f", outcome_label, results$delta_outcome))
        ),
        hr(),
        h5("Baseline (Current Price):"),
        tags$ul(
          tags$li(sprintf("ICER: %s per %s", dollar(round(baseline_icer, 0)), outcome_label)),
          tags$li(sprintf("Drug Cost: %s", dollar(round(baseline_drug_cost, 0))))
        )
      )
    })

    # Display CE summary table
    output$ce_summary_table <- renderTable({
      results <- solver_results()
      req(results)

      res_c <- results$res_c
      res_t <- results$res_t

      outcome_label <- if(input$outcome_measure == "qaly") "QALY" else "evLY"

      # Calculate evLY totals
      evly_control <- sum(res_c$trace$evLY, na.rm = TRUE) / 12
      evly_treatment <- sum(res_t$trace$evLY, na.rm = TRUE) / 12

      data.frame(
        Metric = c("Total Cost", "Total QALYs", "Total evLY",
                   "Incremental Cost", "Incremental QALYs", "Incremental evLY",
                   sprintf("ICER (Cost/%s)", outcome_label)),
        Control = c(
          dollar(round(res_c$Cost, 0)),
          round(res_c$QALY, 3),
          round(evly_control, 3),
          "",
          "",
          "",
          ""
        ),
        Treatment = c(
          dollar(round(res_t$Cost, 0)),
          round(res_t$QALY, 3),
          round(evly_treatment, 3),
          "",
          "",
          "",
          ""
        ),
        Incremental = c(
          "",
          "",
          "",
          dollar(round(res_t$Cost - res_c$Cost, 0)),
          round(res_t$QALY - res_c$QALY, 3),
          round(evly_treatment - evly_control, 3),
          dollar(round(results$icer, 0))
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)

  })
}
