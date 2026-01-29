# --- page5.R ---
library(shiny)
library(shinydashboard)
library(DT)
library(openxlsx)

page5_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page5",
    fluidRow(
      column(10,
             h2("Cost-Effectiveness Base Case Results"),
             p("Review the deterministic outcomes of the economic model based on the inputs provided in Pages 1 and 2.")
      ),
      column(2,
             br(),
             downloadButton(ns("download_all_excel"), "Download All Tables (Excel)",
                            class = "btn-primary btn-lg", style = "width: 100%;")
      )
    ),
    fluidRow(
      valueBoxOutput(ns("icer_box"), width = 4),
      valueBoxOutput(ns("cost_box"), width = 4),
      valueBoxOutput(ns("qaly_box"), width = 4)
    ),
    fluidRow(
      box(
        title = "Treatment vs. Control Summary",
        status = "primary",
        solidHeader = TRUE,
        width = 12,
        tableOutput(ns("results_table"))
      )
    ),
    fluidRow(
      box(
        title = "State Occupancy Trace (Control Arm)",
        status = "info",
        solidHeader = TRUE,
        width = 6,
        plotOutput(ns("trace_plot_control"))
      ),
      box(
        title = "State Occupancy Trace (Treatment Arm)",
        status = "info",
        solidHeader = TRUE,
        width = 6,
        plotOutput(ns("trace_plot_treatment"))
      )
    ),
    fluidRow(
      box(
        title = "95% Confidence Intervals (from PSA)",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        collapsible = TRUE,
        p("These confidence intervals are calculated from Probabilistic Sensitivity Analysis (PSA). Run PSA on the PSA tab to generate these values."),
        downloadButton(ns("download_ci_table"), "Download CSV", class = "btn-sm"),
        br(), br(),
        DTOutput(ns("confidence_intervals_table"))
      )
    ),
    fluidRow(
      box(
        title = "Cost Breakdown by Type",
        status = "warning",
        solidHeader = TRUE,
        width = 6,
        downloadButton(ns("download_cost_breakdown"), "Download CSV", class = "btn-sm"),
        br(), br(),
        tableOutput(ns("cost_breakdown_table"))
      ),
      box(
        title = "QALY Breakdown by Health State",
        status = "success",
        solidHeader = TRUE,
        width = 6,
        downloadButton(ns("download_qaly_breakdown"), "Download CSV", class = "btn-sm"),
        br(), br(),
        tableOutput(ns("qaly_breakdown_table"))
      )
    ),
    fluidRow(
      box(
        title = "Detailed Cost Breakdown by Health State",
        status = "primary",
        solidHeader = TRUE,
        width = 6,
        fluidRow(
          column(4, downloadButton(ns("download_recurring_costs"), "Download Recurring", class = "btn-sm")),
          column(4, downloadButton(ns("download_transition_costs"), "Download Transition", class = "btn-sm")),
          column(4, downloadButton(ns("download_drug_costs"), "Download Drug", class = "btn-sm"))
        ),
        br(),
        tabsetPanel(
          tabPanel("Recurring Costs", tableOutput(ns("recurring_cost_table"))),
          tabPanel("Transition Costs", tableOutput(ns("transition_cost_table"))),
          tabPanel("Drug Costs", tableOutput(ns("drug_cost_table")))
        )
      ),
      box(
        title = "LY Breakdown by Health State",
        status = "success",
        solidHeader = TRUE,
        width = 6,
        downloadButton(ns("download_ly_breakdown"), "Download CSV", class = "btn-sm"),
        br(), br(),
        tableOutput(ns("ly_breakdown_table"))
      )
    ),
    fluidRow(
      box(
        title = "QALY Breakdown",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        downloadButton(ns("download_societal_qaly"), "Download CSV", class = "btn-sm"),
        br(), br(),
        tableOutput(ns("societal_qaly_breakdown_table"))
      )
    ),
    fluidRow(
      box(
        title = "Full Markov Trace Dataset",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        collapsible = TRUE,
        collapsed = TRUE,
        selectInput(ns("trace_selector"), "Select Arm:",
                    choices = c("Control" = "control", "Treatment" = "treatment"),
                    selected = "control"),
        DTOutput(ns("full_trace_table"))
      )
    )
  )
}

page5_server <- function(id, page1, page2, base_case_R, page4_results = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    library(scales)
    library(ggplot2)
    
    ############################################################################################################
    ############## A. Create a simple summary table for modeling
    ############################################################################################################
    summary_data_R <- reactive({
      model_output <- base_case_R()
      req(model_output, model_output$res_c, model_output$res_t)
      req(page1$qaly_threshold())

      res_c <- model_output$res_c
      res_t <- model_output$res_t
      threshold <- page1$qaly_threshold()

      # Calculate Deltas
      delta_c <- res_t$Cost - res_c$Cost
      delta_q <- res_t$QALY - res_c$QALY
      icer <- delta_c / delta_q

      # Calculate evLY totals and ICER based on evLY
      evly_control <- sum(res_c$trace$evLY, na.rm = TRUE)
      evly_treatment <- sum(res_t$trace$evLY, na.rm = TRUE)
      delta_evly <- evly_treatment - evly_control
      icer_evly <- delta_c / (delta_evly/12)  # Divide delta_evly by 12 to match annual units in table

      # Determine cost-effectiveness
      ce_decision <- if(delta_q > 0 && delta_c > 0) {
        # Treatment is more costly and more effective
        if(icer <= threshold) {
          "Cost-Effective"
        } else {
          "Not Cost-Effective"
        }
      } else if(delta_q > 0 && delta_c <= 0) {
        # Treatment is dominant (more effective, less costly)
        "Dominant"
      } else if(delta_q <= 0 && delta_c > 0) {
        # Treatment is dominated (less effective, more costly)
        "Dominated"
      } else {
        # Treatment is less effective and less costly
        "Less Effective & Less Costly"
      }

      # Create a summary table for display
      summary_table <- data.frame(
        Metric = c("Total Cost", "Total QALYs", "Total evLY",
                   "Incremental Cost", "Incremental QALYs", "Incremental evLY",
                   "ICER (Cost/QALY)", "ICER (Cost/evLY)",
                   "WTP Threshold", "Cost-Effectiveness"),
        Control = c(
          dollar(round(res_c$Cost, 0)),
          round(res_c$QALY, 3),
          round(evly_control / 12, 3),  # Divide by 12 to convert monthly to annual
          "",
          "",
          "",
          "",
          "",
          "",
          ""
        ),
        Treatment = c(
          dollar(round(res_t$Cost, 0)),
          round(res_t$QALY, 3),
          round(evly_treatment / 12, 3),  # Divide by 12 to convert monthly to annual
          "",
          "",
          "",
          "",
          "",
          "",
          ""
        ),
        Incremental = c(
          "",
          "",
          "",
          dollar(round(delta_c, 0)),
          round(delta_q, 3),
          round(delta_evly / 12, 3),  # Divide by 12 to convert monthly to annual
          dollar(round(icer, 0)),
          dollar(round(icer_evly, 0)),
          dollar(round(threshold, 0)),
          ce_decision
        ),
        stringsAsFactors = FALSE
      )

      return(list(
        icer = icer,
        icer_evly = icer_evly,
        delta_c = delta_c,
        delta_q = delta_q,
        delta_evly = delta_evly,
        evly_control = evly_control,
        evly_treatment = evly_treatment,
        threshold = threshold,
        ce_decision = ce_decision,
        summary_table = summary_table,
        res_c = res_c,
        res_t = res_t
      ))
    })

    ############################################################################################################
    ############## B. Confidence Intervals Table (from PSA)
    ############################################################################################################

    output$confidence_intervals_table <- renderDT({
      # Check if PSA data is available
      if(is.null(page4_results) || is.null(page4_results$psa_data)) {
        # Return empty table with message
        return(datatable(
          data.frame(Message = "No PSA data available. Please run PSA on the PSA tab first."),
          options = list(dom = 't', ordering = FALSE),
          rownames = FALSE
        ))
      }

      psa_res <- page4_results$psa_data()
      if(is.null(psa_res)) {
        return(datatable(
          data.frame(Message = "No PSA data available. Please run PSA on the PSA tab first."),
          options = list(dom = 't', ordering = FALSE),
          rownames = FALSE
        ))
      }

      psa_data <- psa_res$psa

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

      # Life Years by State
      ly_states <- c("K1", "K2", "K3", "K4a", "K4b")
      for(state in ly_states) {
        ly_base_col <- paste0("LY_", state, "_Base")
        ly_tx_col <- paste0("LY_", state, "_Tx")

        if(ly_base_col %in% colnames(psa_data) && ly_tx_col %in% colnames(psa_data)) {
          # Base arm
          ci_vals <- calc_ci(psa_data[[ly_base_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = "Life Years (Control)",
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

      # QALYs by State
      for(state in ly_states) {
        qaly_base_col <- paste0("QALY_", state, "_Base")
        qaly_tx_col <- paste0("QALY_", state, "_Tx")

        if(qaly_base_col %in% colnames(psa_data) && qaly_tx_col %in% colnames(psa_data)) {
          # Base arm
          ci_vals <- calc_ci(psa_data[[qaly_base_col]])
          ci_df <- rbind(ci_df, data.frame(
            Metric = "QALYs (Control)",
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
          Metric = "Recurring Costs (Control)",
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
          Metric = "Transition Costs (Control)",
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
          Metric = "Drug Costs (Control)",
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

    # Download handler for CI table
    output$download_ci_table <- downloadHandler(
      filename = function() {
        paste0("confidence_intervals_", Sys.Date(), ".csv")
      },
      content = function(file) {
        if(is.null(page4_results) || is.null(page4_results$psa_data)) {
          write.csv(data.frame(Message = "No PSA data available"), file, row.names = FALSE)
          return()
        }

        psa_res <- page4_results$psa_data()
        if(is.null(psa_res)) {
          write.csv(data.frame(Message = "No PSA data available"), file, row.names = FALSE)
          return()
        }

        psa_data <- psa_res$psa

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

        # Life Years by State
        ly_states <- c("K1", "K2", "K3", "K4a", "K4b")
        for(state in ly_states) {
          ly_base_col <- paste0("LY_", state, "_Base")
          ly_tx_col <- paste0("LY_", state, "_Tx")

          if(ly_base_col %in% colnames(psa_data) && ly_tx_col %in% colnames(psa_data)) {
            ci_vals <- calc_ci(psa_data[[ly_base_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = "Life Years (Control)",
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

        # QALYs by State
        for(state in ly_states) {
          qaly_base_col <- paste0("QALY_", state, "_Base")
          qaly_tx_col <- paste0("QALY_", state, "_Tx")

          if(qaly_base_col %in% colnames(psa_data) && qaly_tx_col %in% colnames(psa_data)) {
            ci_vals <- calc_ci(psa_data[[qaly_base_col]])
            ci_df <- rbind(ci_df, data.frame(
              Metric = "QALYs (Control)",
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
            Metric = "Recurring Costs (Control)",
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
            Metric = "Transition Costs (Control)",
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
            Metric = "Drug Costs (Control)",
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

    ############################################################################################################
    ############## C. Cost Breakdown Tables
    ############################################################################################################
    
    # Cost breakdown by type (Recurring, Transition, Drug)
    output$cost_breakdown_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t
      
      data.frame(
        Cost_Type = c("Recurring Costs", "Transition Costs", "Drug Costs", "Total Cost"),
        Control = c(
          dollar(round(res_c$Recurring_Cost, 0)),
          dollar(round(res_c$Trans_Cost, 0)),
          dollar(round(res_c$Drug_Cost, 0)),
          dollar(round(res_c$Cost, 0))
        ),
        Treatment = c(
          dollar(round(res_t$Recurring_Cost, 0)),
          dollar(round(res_t$Trans_Cost, 0)),
          dollar(round(res_t$Drug_Cost, 0)),
          dollar(round(res_t$Cost, 0))
        ),
        Incremental = c(
          dollar(round(res_t$Recurring_Cost - res_c$Recurring_Cost, 0)),
          dollar(round(res_t$Trans_Cost - res_c$Trans_Cost, 0)),
          dollar(round(res_t$Drug_Cost - res_c$Drug_Cost, 0)),
          dollar(round(res_t$Cost - res_c$Cost, 0))
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)
    
    # LY breakdown by health state
    output$ly_breakdown_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t
      
      data.frame(
        Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
        Control = c(
          round(res_c$LY_K1, 3),
          round(res_c$LY_K2, 3),
          round(res_c$LY_K3, 3),
          round(res_c$LY_K4a, 3),
          round(res_c$LY_K4b, 3),
          round(res_c$LY, 3)
        ),
        Treatment = c(
          round(res_t$LY_K1, 3),
          round(res_t$LY_K2, 3),
          round(res_t$LY_K3, 3),
          round(res_t$LY_K4a, 3),
          round(res_t$LY_K4b, 3),
          round(res_t$LY, 3)
        ),
        Incremental = c(
          round(res_t$LY_K1 - res_c$LY_K1, 3),
          round(res_t$LY_K2 - res_c$LY_K2, 3),
          round(res_t$LY_K3 - res_c$LY_K3, 3),
          round(res_t$LY_K4a - res_c$LY_K4a, 3),
          round(res_t$LY_K4b - res_c$LY_K4b, 3),
          round(res_t$LY - res_c$LY, 3)
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)
    
    # QALY breakdown by health state
    output$qaly_breakdown_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t
      
      data.frame(
        Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
        Control = c(
          round(res_c$QALY_K1, 3),
          round(res_c$QALY_K2, 3),
          round(res_c$QALY_K3, 3),
          round(res_c$QALY_K4a, 3),
          round(res_c$QALY_K4b, 3),
          round(res_c$QALY, 3)
        ),
        Treatment = c(
          round(res_t$QALY_K1, 3),
          round(res_t$QALY_K2, 3),
          round(res_t$QALY_K3, 3),
          round(res_t$QALY_K4a, 3),
          round(res_t$QALY_K4b, 3),
          round(res_t$QALY, 3)
        ),
        Incremental = c(
          round(res_t$QALY_K1 - res_c$QALY_K1, 3),
          round(res_t$QALY_K2 - res_c$QALY_K2, 3),
          round(res_t$QALY_K3 - res_c$QALY_K3, 3),
          round(res_t$QALY_K4a - res_c$QALY_K4a, 3),
          round(res_t$QALY_K4b - res_c$QALY_K4b, 3),
          round(res_t$QALY - res_c$QALY, 3)
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)

    # Societal QALY breakdown (Patient + Caregiver)
    output$societal_qaly_breakdown_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t

      # Get patient and caregiver QALYs (default to 0 if not available)
      patient_qaly_c <- if(!is.null(res_c$Patient_QALY)) res_c$Patient_QALY else sum(res_c$QALY_K1, res_c$QALY_K2, res_c$QALY_K3, res_c$QALY_K4a, res_c$QALY_K4b, na.rm = TRUE)
      patient_qaly_t <- if(!is.null(res_t$Patient_QALY)) res_t$Patient_QALY else sum(res_t$QALY_K1, res_t$QALY_K2, res_t$QALY_K3, res_t$QALY_K4a, res_t$QALY_K4b, na.rm = TRUE)

      caregiver_qaly_c <- if(!is.null(res_c$Caregiver_QALY)) res_c$Caregiver_QALY else 0
      caregiver_qaly_t <- if(!is.null(res_t$Caregiver_QALY)) res_t$Caregiver_QALY else 0

      data.frame(
        QALY_Type = c("Patient QALYs", "Caregiver QALYs", "Total QALYs"),
        Control = c(
          round(patient_qaly_c, 3),
          round(caregiver_qaly_c, 3),
          round(res_c$QALY, 3)
        ),
        Treatment = c(
          round(patient_qaly_t, 3),
          round(caregiver_qaly_t, 3),
          round(res_t$QALY, 3)
        ),
        Incremental = c(
          round(patient_qaly_t - patient_qaly_c, 3),
          round(caregiver_qaly_t - caregiver_qaly_c, 3),
          round(res_t$QALY - res_c$QALY, 3)
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)

    # Recurring costs by health state
    output$recurring_cost_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t
      
      data.frame(
        Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
        Control = c(
          dollar(round(res_c$Rec_Cost_K1, 0)),
          dollar(round(res_c$Rec_Cost_K2, 0)),
          dollar(round(res_c$Rec_Cost_K3, 0)),
          dollar(round(res_c$Rec_Cost_K4a, 0)),
          dollar(round(res_c$Rec_Cost_K4b, 0)),
          dollar(round(res_c$Recurring_Cost, 0))
        ),
        Treatment = c(
          dollar(round(res_t$Rec_Cost_K1, 0)),
          dollar(round(res_t$Rec_Cost_K2, 0)),
          dollar(round(res_t$Rec_Cost_K3, 0)),
          dollar(round(res_t$Rec_Cost_K4a, 0)),
          dollar(round(res_t$Rec_Cost_K4b, 0)),
          dollar(round(res_t$Recurring_Cost, 0))
        ),
        Incremental = c(
          dollar(round(res_t$Rec_Cost_K1 - res_c$Rec_Cost_K1, 0)),
          dollar(round(res_t$Rec_Cost_K2 - res_c$Rec_Cost_K2, 0)),
          dollar(round(res_t$Rec_Cost_K3 - res_c$Rec_Cost_K3, 0)),
          dollar(round(res_t$Rec_Cost_K4a - res_c$Rec_Cost_K4a, 0)),
          dollar(round(res_t$Rec_Cost_K4b - res_c$Rec_Cost_K4b, 0)),
          dollar(round(res_t$Recurring_Cost - res_c$Recurring_Cost, 0))
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)
    
    # Transition costs by health state
    output$transition_cost_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t

      # Check if death cost exists (only for societal perspective)
      death_cost_c <- if(!is.null(res_c$Trans_Cost_Death)) res_c$Trans_Cost_Death else 0
      death_cost_t <- if(!is.null(res_t$Trans_Cost_Death)) res_t$Trans_Cost_Death else 0

      # Build rows conditionally
      if(death_cost_c > 0 || death_cost_t > 0) {
        data.frame(
          Health_State = c("K2 (transitions to)", "K3 (transitions to)",
                           "K4a (transitions to)", "K4b (transitions to)",
                           "Death (transitions to)", "Total"),
          Control = c(
            dollar(round(res_c$Trans_Cost_K2, 0)),
            dollar(round(res_c$Trans_Cost_K3, 0)),
            dollar(round(res_c$Trans_Cost_K4a, 0)),
            dollar(round(res_c$Trans_Cost_K4b, 0)),
            dollar(round(death_cost_c, 0)),
            dollar(round(res_c$Trans_Cost, 0))
          ),
          Treatment = c(
            dollar(round(res_t$Trans_Cost_K2, 0)),
            dollar(round(res_t$Trans_Cost_K3, 0)),
            dollar(round(res_t$Trans_Cost_K4a, 0)),
            dollar(round(res_t$Trans_Cost_K4b, 0)),
            dollar(round(death_cost_t, 0)),
            dollar(round(res_t$Trans_Cost, 0))
          ),
          Incremental = c(
            dollar(round(res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2, 0)),
            dollar(round(res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3, 0)),
            dollar(round(res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a, 0)),
            dollar(round(res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b, 0)),
            dollar(round(death_cost_t - death_cost_c, 0)),
            dollar(round(res_t$Trans_Cost - res_c$Trans_Cost, 0))
          ),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          Health_State = c("K2 (transitions to)", "K3 (transitions to)",
                           "K4a (transitions to)", "K4b (transitions to)", "Total"),
          Control = c(
            dollar(round(res_c$Trans_Cost_K2, 0)),
            dollar(round(res_c$Trans_Cost_K3, 0)),
            dollar(round(res_c$Trans_Cost_K4a, 0)),
            dollar(round(res_c$Trans_Cost_K4b, 0)),
            dollar(round(res_c$Trans_Cost, 0))
          ),
          Treatment = c(
            dollar(round(res_t$Trans_Cost_K2, 0)),
            dollar(round(res_t$Trans_Cost_K3, 0)),
            dollar(round(res_t$Trans_Cost_K4a, 0)),
            dollar(round(res_t$Trans_Cost_K4b, 0)),
            dollar(round(res_t$Trans_Cost, 0))
          ),
          Incremental = c(
            dollar(round(res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2, 0)),
            dollar(round(res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3, 0)),
            dollar(round(res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a, 0)),
            dollar(round(res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b, 0)),
            dollar(round(res_t$Trans_Cost - res_c$Trans_Cost, 0))
          ),
          stringsAsFactors = FALSE
        )
      }
    }, bordered = TRUE, striped = TRUE)
    
    # Drug costs by health state
    output$drug_cost_table <- renderTable({
      s_data <- summary_data_R()
      res_c <- s_data$res_c
      res_t <- s_data$res_t

      data.frame(
        Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
        Control = c(
          dollar(round(res_c$Drug_Cost_K1, 0)),
          dollar(round(res_c$Drug_Cost_K2, 0)),
          dollar(round(res_c$Drug_Cost_K3, 0)),
          dollar(round(res_c$Drug_Cost_K4a, 0)),
          dollar(round(res_c$Drug_Cost_K4b, 0)),
          dollar(round(res_c$Drug_Cost, 0))
        ),
        Treatment = c(
          dollar(round(res_t$Drug_Cost_K1, 0)),
          dollar(round(res_t$Drug_Cost_K2, 0)),
          dollar(round(res_t$Drug_Cost_K3, 0)),
          dollar(round(res_t$Drug_Cost_K4a, 0)),
          dollar(round(res_t$Drug_Cost_K4b, 0)),
          dollar(round(res_t$Drug_Cost, 0))
        ),
        Incremental = c(
          dollar(round(res_t$Drug_Cost_K1 - res_c$Drug_Cost_K1, 0)),
          dollar(round(res_t$Drug_Cost_K2 - res_c$Drug_Cost_K2, 0)),
          dollar(round(res_t$Drug_Cost_K3 - res_c$Drug_Cost_K3, 0)),
          dollar(round(res_t$Drug_Cost_K4a - res_c$Drug_Cost_K4a, 0)),
          dollar(round(res_t$Drug_Cost_K4b - res_c$Drug_Cost_K4b, 0)),
          dollar(round(res_t$Drug_Cost - res_c$Drug_Cost, 0))
        ),
        stringsAsFactors = FALSE
      )
    }, bordered = TRUE, striped = TRUE)
    
    ############################################################################################################
    ############## D. Full Trace Dataset
    ############################################################################################################
    output$full_trace_table <- renderDT({
      req(input$trace_selector)
      s_data <- summary_data_R()

      # Select trace based on dropdown
      trace_df <- if(input$trace_selector == "control") {
        s_data$res_c$trace
      } else {
        s_data$res_t$trace
      }

      # Check if this is Placeholder trace (has 4 compartments - legacy AMX structure)
      # Note: Placeholder treatment may use the old AMX 4-compartment structure
      is_placeholder_trace <- "K1_OnAMX_OnIV" %in% names(trace_df)

      if(is_placeholder_trace) {
        # Placeholder trace - show all 4 compartments (legacy AMX structure)
        base_states <- c("K1", "K2", "K3", "K4a", "K4b", "D")

        # Build column list for 4-compartment structure
        comp1_cols <- paste0(base_states, "_OnAMX_OnIV")    # Placeholder ON + IV ON (legacy naming)
        comp2_cols <- paste0(base_states, "_OnAMX_OffIV")   # Placeholder ON + IV OFF
        comp3_cols <- paste0(base_states, "_OffAMX_OnIV")   # Placeholder OFF + IV ON
        comp4_cols <- paste0(base_states, "_OffAMX_OffIV")  # Placeholder OFF + IV OFF

        display_cols <- c("Age", "Discount",
                          comp1_cols, comp2_cols, comp3_cols, comp4_cols,
                          paste0(base_states, "_OnTx"),
                          paste0(base_states, "_OffTx"),
                          paste0(base_states, "_Total"),
                          paste0(base_states, "_OnIV_Total"))
      } else {
        # Standard trace - show ON/OFF
        display_cols <- c("Age", "Discount",
                          "K1_OnTx", "K2_OnTx", "K3_OnTx", "K4a_OnTx", "K4b_OnTx", "D_OnTx",
                          "K1_OffTx", "K2_OffTx", "K3_OffTx", "K4a_OffTx", "K4b_OffTx", "D_OffTx",
                          "K1_Total", "K2_Total", "K3_Total", "K4a_Total", "K4b_Total", "D_Total")
      }

      # Add outcome columns (QALY, LY, Costs)
      outcome_cols <- c("QALY_K1", "QALY_K2", "QALY_K3", "QALY_K4a", "QALY_K4b", "cycle_QALYs", "avg_QALY_per_patient", "total_alive", "evLY",
                        "LY_K1", "LY_K2", "LY_K3", "LY_K4a", "LY_K4b", "cycle_LYs",
                        "Rec_Cost_K1", "Rec_Cost_K2", "Rec_Cost_K3", "Rec_Cost_K4a", "Rec_Cost_K4b", "recurring_cost",
                        "Trans_Cost_K2", "Trans_Cost_K3", "Trans_Cost_K4a", "Trans_Cost_K4b", "Trans_Cost_Death", "trans_cost",
                        "drug_cost_placeholder", "drug_cost_amx", "drug_cost_edarv", "drug_cost_rilu", "drug_cost", "total_cost",
                        "caregiver_QALYs", "caregiver_alive")

      existing_outcome_cols <- outcome_cols[outcome_cols %in% names(trace_df)]
      display_cols <- c(display_cols, existing_outcome_cols)

      # Filter to only columns that exist
      display_cols <- display_cols[display_cols %in% names(trace_df)]

      datatable(
        trace_df[, display_cols],
        options = list(
          pageLength = 500,
          scrollX = TRUE,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel')
        ),
        extensions = 'Buttons',
        rownames = FALSE
      ) %>%
        formatRound(columns = grep("Age|Discount|K[1-4]|D_", names(trace_df[, display_cols]), value = TRUE), digits = 5) %>%
        formatRound(columns = grep("QALY|Cost|cost|LY|cycle", names(trace_df[, display_cols]), value = TRUE), digits = 5)

    })
    
    ############################################################################################################
    ############## E. Value Boxes and Original Outputs
    ############################################################################################################
    
    output$icer_box <- renderValueBox({
      s_data <- summary_data_R()
      icer_val <- s_data$icer
      threshold <- s_data$threshold
      ce_decision <- s_data$ce_decision

      # Determine color based on cost-effectiveness decision
      status <- if (ce_decision == "Cost-Effective" || ce_decision == "Dominant") {
        "green"
      } else if (ce_decision == "Not Cost-Effective" || ce_decision == "Dominated") {
        "red"
      } else {
        "yellow"
      }

      valueBox(
        value = paste0("$", format(round(icer_val, 0), big.mark = ",")),
        subtitle = "Incremental Cost-Effectiveness Ratio (ICER)",
        icon = icon("arrow-up-right-dots"),
        color = status
      )
    })
    
    output$cost_box <- renderValueBox({
      s_data <- summary_data_R()
      delta_c <- s_data$delta_c
      
      valueBox(
        value = paste0("$", format(round(delta_c, 0), big.mark = ",")),
        subtitle = "Incremental Cost",
        icon = icon("sack-dollar"),
        color = "yellow"
      )
    })
    
    output$qaly_box <- renderValueBox({
      s_data <- summary_data_R()
      delta_q <- s_data$delta_q
      
      valueBox(
        value = format(round(delta_q, 3)),
        subtitle = "Incremental QALYs Gained",
        icon = icon("heart-pulse"),
        color = "green"
      )
    })
    
    output$results_table <- renderTable({
      summary_data_R()$summary_table
    }, bordered = TRUE)
    
    output$trace_plot_control <- renderPlot({
      req(summary_data_R())
      res_c <- summary_data_R()$res_c

      if ("trace" %in% names(res_c)) {
        trace_df <- as.data.frame(res_c$trace)
        trace_df$Cycle <- 0:(nrow(trace_df) - 1)

        # Select only health state columns for plotting
        trace_plot_df <- trace_df[, c("Cycle", "K1_Total", "K2_Total", "K3_Total", "K4a_Total", "K4b_Total", "D_Total")]
        trace_long <- reshape2::melt(trace_plot_df, id.vars = "Cycle",
                                     variable.name = "Health_State", value.name = "Proportion")

        ggplot(trace_long, aes(x = Cycle, y = Proportion, fill = Health_State)) +
          geom_area(position = "stack") +
          scale_fill_brewer(palette = "Paired") +
          labs(title = "State Occupancy Over Time (Control Arm)",
               y = "Proportion of Cohort",
               fill = "Health State") +
          theme_minimal()
      } else {
        plot(1, type = "n", axes = FALSE, xlab = "", ylab = "")
        text(1, 1, "Trace data not available", cex = 1.5)
      }
    })

    output$trace_plot_treatment <- renderPlot({
      req(summary_data_R())
      res_t <- summary_data_R()$res_t

      if ("trace" %in% names(res_t)) {
        trace_df <- as.data.frame(res_t$trace)
        trace_df$Cycle <- 0:(nrow(trace_df) - 1)

        # Select only health state columns for plotting
        trace_plot_df <- trace_df[, c("Cycle", "K1_Total", "K2_Total", "K3_Total", "K4a_Total", "K4b_Total", "D_Total")]
        trace_long <- reshape2::melt(trace_plot_df, id.vars = "Cycle",
                                     variable.name = "Health_State", value.name = "Proportion")

        ggplot(trace_long, aes(x = Cycle, y = Proportion, fill = Health_State)) +
          geom_area(position = "stack") +
          scale_fill_brewer(palette = "Paired") +
          labs(title = "State Occupancy Over Time (Treatment Arm)",
               y = "Proportion of Cohort",
               fill = "Health State") +
          theme_minimal()
      } else {
        plot(1, type = "n", axes = FALSE, xlab = "", ylab = "")
        text(1, 1, "Trace data not available", cex = 1.5)
      }
    })

    ############################################################################################################
    ############## F. Download Handlers
    ############################################################################################################

    # Download Cost Breakdown by Type
    output$download_cost_breakdown <- downloadHandler(
      filename = function() {
        paste0("cost_breakdown_by_type_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        df <- data.frame(
          Cost_Type = c("Recurring Costs", "Transition Costs", "Drug Costs", "Total Cost"),
          Control = c(
            round(res_c$Recurring_Cost, 2),
            round(res_c$Trans_Cost, 2),
            round(res_c$Drug_Cost, 2),
            round(res_c$Cost, 2)
          ),
          Treatment = c(
            round(res_t$Recurring_Cost, 2),
            round(res_t$Trans_Cost, 2),
            round(res_t$Drug_Cost, 2),
            round(res_t$Cost, 2)
          ),
          Incremental = c(
            round(res_t$Recurring_Cost - res_c$Recurring_Cost, 2),
            round(res_t$Trans_Cost - res_c$Trans_Cost, 2),
            round(res_t$Drug_Cost - res_c$Drug_Cost, 2),
            round(res_t$Cost - res_c$Cost, 2)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download QALY Breakdown by Health State
    output$download_qaly_breakdown <- downloadHandler(
      filename = function() {
        paste0("qaly_breakdown_by_state_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        df <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(
            round(res_c$QALY_K1, 3),
            round(res_c$QALY_K2, 3),
            round(res_c$QALY_K3, 3),
            round(res_c$QALY_K4a, 3),
            round(res_c$QALY_K4b, 3),
            round(res_c$QALY, 3)
          ),
          Treatment = c(
            round(res_t$QALY_K1, 3),
            round(res_t$QALY_K2, 3),
            round(res_t$QALY_K3, 3),
            round(res_t$QALY_K4a, 3),
            round(res_t$QALY_K4b, 3),
            round(res_t$QALY, 3)
          ),
          Incremental = c(
            round(res_t$QALY_K1 - res_c$QALY_K1, 3),
            round(res_t$QALY_K2 - res_c$QALY_K2, 3),
            round(res_t$QALY_K3 - res_c$QALY_K3, 3),
            round(res_t$QALY_K4a - res_c$QALY_K4a, 3),
            round(res_t$QALY_K4b - res_c$QALY_K4b, 3),
            round(res_t$QALY - res_c$QALY, 3)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download Recurring Costs
    output$download_recurring_costs <- downloadHandler(
      filename = function() {
        paste0("recurring_costs_by_state_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        df <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(
            round(res_c$Rec_Cost_K1, 2),
            round(res_c$Rec_Cost_K2, 2),
            round(res_c$Rec_Cost_K3, 2),
            round(res_c$Rec_Cost_K4a, 2),
            round(res_c$Rec_Cost_K4b, 2),
            round(res_c$Recurring_Cost, 2)
          ),
          Treatment = c(
            round(res_t$Rec_Cost_K1, 2),
            round(res_t$Rec_Cost_K2, 2),
            round(res_t$Rec_Cost_K3, 2),
            round(res_t$Rec_Cost_K4a, 2),
            round(res_t$Rec_Cost_K4b, 2),
            round(res_t$Recurring_Cost, 2)
          ),
          Incremental = c(
            round(res_t$Rec_Cost_K1 - res_c$Rec_Cost_K1, 2),
            round(res_t$Rec_Cost_K2 - res_c$Rec_Cost_K2, 2),
            round(res_t$Rec_Cost_K3 - res_c$Rec_Cost_K3, 2),
            round(res_t$Rec_Cost_K4a - res_c$Rec_Cost_K4a, 2),
            round(res_t$Rec_Cost_K4b - res_c$Rec_Cost_K4b, 2),
            round(res_t$Recurring_Cost - res_c$Recurring_Cost, 2)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download Transition Costs
    output$download_transition_costs <- downloadHandler(
      filename = function() {
        paste0("transition_costs_by_state_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        # Check if death cost exists
        death_cost_c <- if(!is.null(res_c$Trans_Cost_Death)) res_c$Trans_Cost_Death else 0
        death_cost_t <- if(!is.null(res_t$Trans_Cost_Death)) res_t$Trans_Cost_Death else 0

        if(death_cost_c > 0 || death_cost_t > 0) {
          df <- data.frame(
            Health_State = c("K2 (transitions to)", "K3 (transitions to)",
                             "K4a (transitions to)", "K4b (transitions to)",
                             "Death (transitions to)", "Total"),
            Control = c(
              round(res_c$Trans_Cost_K2, 2),
              round(res_c$Trans_Cost_K3, 2),
              round(res_c$Trans_Cost_K4a, 2),
              round(res_c$Trans_Cost_K4b, 2),
              round(death_cost_c, 2),
              round(res_c$Trans_Cost, 2)
            ),
            Treatment = c(
              round(res_t$Trans_Cost_K2, 2),
              round(res_t$Trans_Cost_K3, 2),
              round(res_t$Trans_Cost_K4a, 2),
              round(res_t$Trans_Cost_K4b, 2),
              round(death_cost_t, 2),
              round(res_t$Trans_Cost, 2)
            ),
            Incremental = c(
              round(res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2, 2),
              round(res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3, 2),
              round(res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a, 2),
              round(res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b, 2),
              round(death_cost_t - death_cost_c, 2),
              round(res_t$Trans_Cost - res_c$Trans_Cost, 2)
            )
          )
        } else {
          df <- data.frame(
            Health_State = c("K2 (transitions to)", "K3 (transitions to)",
                             "K4a (transitions to)", "K4b (transitions to)", "Total"),
            Control = c(
              round(res_c$Trans_Cost_K2, 2),
              round(res_c$Trans_Cost_K3, 2),
              round(res_c$Trans_Cost_K4a, 2),
              round(res_c$Trans_Cost_K4b, 2),
              round(res_c$Trans_Cost, 2)
            ),
            Treatment = c(
              round(res_t$Trans_Cost_K2, 2),
              round(res_t$Trans_Cost_K3, 2),
              round(res_t$Trans_Cost_K4a, 2),
              round(res_t$Trans_Cost_K4b, 2),
              round(res_t$Trans_Cost, 2)
            ),
            Incremental = c(
              round(res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2, 2),
              round(res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3, 2),
              round(res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a, 2),
              round(res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b, 2),
              round(res_t$Trans_Cost - res_c$Trans_Cost, 2)
            )
          )
        }
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download Drug Costs
    output$download_drug_costs <- downloadHandler(
      filename = function() {
        paste0("drug_costs_by_state_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        df <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(
            round(res_c$Drug_Cost_K1, 2),
            round(res_c$Drug_Cost_K2, 2),
            round(res_c$Drug_Cost_K3, 2),
            round(res_c$Drug_Cost_K4a, 2),
            round(res_c$Drug_Cost_K4b, 2),
            round(res_c$Drug_Cost, 2)
          ),
          Treatment = c(
            round(res_t$Drug_Cost_K1, 2),
            round(res_t$Drug_Cost_K2, 2),
            round(res_t$Drug_Cost_K3, 2),
            round(res_t$Drug_Cost_K4a, 2),
            round(res_t$Drug_Cost_K4b, 2),
            round(res_t$Drug_Cost, 2)
          ),
          Incremental = c(
            round(res_t$Drug_Cost_K1 - res_c$Drug_Cost_K1, 2),
            round(res_t$Drug_Cost_K2 - res_c$Drug_Cost_K2, 2),
            round(res_t$Drug_Cost_K3 - res_c$Drug_Cost_K3, 2),
            round(res_t$Drug_Cost_K4a - res_c$Drug_Cost_K4a, 2),
            round(res_t$Drug_Cost_K4b - res_c$Drug_Cost_K4b, 2),
            round(res_t$Drug_Cost - res_c$Drug_Cost, 2)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download LY Breakdown
    output$download_ly_breakdown <- downloadHandler(
      filename = function() {
        paste0("ly_breakdown_by_state_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        df <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(
            round(res_c$LY_K1, 3),
            round(res_c$LY_K2, 3),
            round(res_c$LY_K3, 3),
            round(res_c$LY_K4a, 3),
            round(res_c$LY_K4b, 3),
            round(res_c$LY, 3)
          ),
          Treatment = c(
            round(res_t$LY_K1, 3),
            round(res_t$LY_K2, 3),
            round(res_t$LY_K3, 3),
            round(res_t$LY_K4a, 3),
            round(res_t$LY_K4b, 3),
            round(res_t$LY, 3)
          ),
          Incremental = c(
            round(res_t$LY_K1 - res_c$LY_K1, 3),
            round(res_t$LY_K2 - res_c$LY_K2, 3),
            round(res_t$LY_K3 - res_c$LY_K3, 3),
            round(res_t$LY_K4a - res_c$LY_K4a, 3),
            round(res_t$LY_K4b - res_c$LY_K4b, 3),
            round(res_t$LY - res_c$LY, 3)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download Societal QALY Breakdown
    output$download_societal_qaly <- downloadHandler(
      filename = function() {
        paste0("societal_qaly_breakdown_", Sys.Date(), ".csv")
      },
      content = function(file) {
        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        patient_qaly_c <- if(!is.null(res_c$Patient_QALY)) res_c$Patient_QALY else sum(res_c$QALY_K1, res_c$QALY_K2, res_c$QALY_K3, res_c$QALY_K4a, res_c$QALY_K4b, na.rm = TRUE)
        patient_qaly_t <- if(!is.null(res_t$Patient_QALY)) res_t$Patient_QALY else sum(res_t$QALY_K1, res_t$QALY_K2, res_t$QALY_K3, res_t$QALY_K4a, res_t$QALY_K4b, na.rm = TRUE)

        caregiver_qaly_c <- if(!is.null(res_c$Caregiver_QALY)) res_c$Caregiver_QALY else 0
        caregiver_qaly_t <- if(!is.null(res_t$Caregiver_QALY)) res_t$Caregiver_QALY else 0

        df <- data.frame(
          QALY_Type = c("Patient QALYs", "Caregiver QALYs", "Total QALYs"),
          Control = c(
            round(patient_qaly_c, 3),
            round(caregiver_qaly_c, 3),
            round(res_c$QALY, 3)
          ),
          Treatment = c(
            round(patient_qaly_t, 3),
            round(caregiver_qaly_t, 3),
            round(res_t$QALY, 3)
          ),
          Incremental = c(
            round(patient_qaly_t - patient_qaly_c, 3),
            round(caregiver_qaly_t - caregiver_qaly_c, 3),
            round(res_t$QALY - res_c$QALY, 3)
          )
        )
        write.csv(df, file, row.names = FALSE)
      }
    )

    # Download ALL Tables to Excel
    output$download_all_excel <- downloadHandler(
      filename = function() {
        # Get comparison groups
        treatment_group <- page1$treatment_treatment_group()
        control_group <- page1$control_treatment_group()

        # Get HR for death based on treatment group
        hr_value <- switch(treatment_group,
          "Hypothetical" = page1$hr_tx_death(),
          "Placeholder" = page1$hr_placeholder_death(),
          "Edarvone" = page1$hr_edarv_death(),
          "Control" = page1$hr_control_death(),
          1.0  # Default
        )

        # Format HR value (remove decimal point and leading zero if present)
        hr_formatted <- gsub("\\.", "", sprintf("%.2f", hr_value))

        # Create filename
        paste0("ALS_CEA_", treatment_group, "_vs_", control_group, "_HR", hr_formatted, "_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        library(openxlsx)

        s_data <- summary_data_R()
        res_c <- s_data$res_c
        res_t <- s_data$res_t

        # Create a new workbook
        wb <- createWorkbook()

        # 1. Input Parameters (Efficacy and Cost)
        addWorksheet(wb, "Input Parameters")

        # Gather all input parameters
        input_params <- data.frame(
          Category = character(),
          Parameter = character(),
          Value = character(),
          stringsAsFactors = FALSE
        )

        # Efficacy Parameters
        input_params <- rbind(input_params, data.frame(
          Category = "EFFICACY PARAMETERS",
          Parameter = "---",
          Value = "---"
        ))

        # Hazard Ratios - Hypothetical Treatment
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "HR Progression",
          Value = as.character(page1$hr_tx_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "HR 4a to 4b",
          Value = as.character(page1$hr_tx_4a_4b())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "HR Death",
          Value = as.character(page1$hr_tx_death())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "RR Progression",
          Value = as.character(page1$rr_tx_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "Treatment Benefit",
          Value = as.character(page1$tx_benefit_tx())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Hypothetical Treatment",
          Parameter = "Discontinuation Probability",
          Value = as.character(page1$tx_disc_probability())
        ))

        # Hazard Ratios - Placeholder Treatment
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "HR Progression",
          Value = as.character(page1$hr_placeholder_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "HR 4a to 4b",
          Value = as.character(page1$hr_placeholder_4a_4b())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "HR Death",
          Value = as.character(page1$hr_placeholder_death())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "RR Progression",
          Value = as.character(page1$rr_placeholder_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "Treatment Benefit",
          Value = as.character(page1$tx_benefit_placeholder())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Placeholder Treatment",
          Parameter = "Discontinuation Probability",
          Value = as.character(page1$placeholder_disc_probability())
        ))

        # Hazard Ratios - Edarvone
        input_params <- rbind(input_params, data.frame(
          Category = "Edarvone",
          Parameter = "HR Progression",
          Value = as.character(page1$hr_edarv_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Edarvone",
          Parameter = "HR 4a to 4b",
          Value = as.character(page1$hr_edarv_4a_4b())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Edarvone",
          Parameter = "HR Death",
          Value = as.character(page1$hr_edarv_death())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Edarvone",
          Parameter = "Treatment Benefit",
          Value = as.character(page1$tx_benefit_edarv())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Edarvone",
          Parameter = "Discontinuation Probability",
          Value = as.character(page1$Edarvone_disc_probability())
        ))

        # Control Group
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "HR Progression",
          Value = as.character(page1$hr_control_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "HR 4a to 4b",
          Value = as.character(page1$hr_control_4a_4b())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "HR Death",
          Value = as.character(page1$hr_control_death())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "RR Progression",
          Value = as.character(page1$rr_control_progression())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "Treatment Benefit",
          Value = as.character(page1$tx_benefit_control())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "Control Group",
          Parameter = "Discontinuation Probability",
          Value = as.character(page1$control_disc_probability())
        ))

        # General Model Parameters
        input_params <- rbind(input_params, data.frame(
          Category = "GENERAL PARAMETERS",
          Parameter = "---",
          Value = "---"
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Discount Rate",
          Value = as.character(page1$discount_rate())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "WTP Threshold",
          Value = as.character(page1$qaly_threshold())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Perspective",
          Value = as.character(page1$perspective())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Half-Cycle Correction",
          Value = as.character(page1$half_cycle_correction())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "IV Use",
          Value = as.character(page1$iv_use())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Drug Coverage",
          Value = as.character(page1$drug_coverage())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Min Age",
          Value = as.character(page1$min_age())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Max Age",
          Value = as.character(page1$max_age())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Treatment Group",
          Value = as.character(page1$treatment_treatment_group())
        ))
        input_params <- rbind(input_params, data.frame(
          Category = "General",
          Parameter = "Control Group",
          Value = as.character(page1$control_treatment_group())
        ))

        # Cost Parameters
        input_params <- rbind(input_params, data.frame(
          Category = "COST PARAMETERS",
          Parameter = "---",
          Value = "---"
        ))

        # Get cost data and calculate Live column
        cost_data <- page2$cost_data()
        # Calculate Live column: if User.Input is NA or blank, use Default.cost
        cost_data$Live <- ifelse(
          is.na(cost_data$User.Input) | cost_data$User.Input == "",
          cost_data$Default.cost,
          cost_data$User.Input
        )
        for(i in 1:nrow(cost_data)) {
          input_params <- rbind(input_params, data.frame(
            Category = "Costs",
            Parameter = cost_data$Description[i],
            Value = as.character(cost_data$Live[i])
          ))
        }

        # Utility Parameters
        input_params <- rbind(input_params, data.frame(
          Category = "UTILITY PARAMETERS",
          Parameter = "---",
          Value = "---"
        ))

        # Get utility data and calculate Live column
        utility_data <- page2$utility_data()
        # Calculate Live column: if User.Input is NA or blank, use Default.utility
        utility_data$Live <- ifelse(
          is.na(utility_data$User.Input) | utility_data$User.Input == "",
          utility_data$Default.utility,
          utility_data$User.Input
        )
        for(i in 1:nrow(utility_data)) {
          input_params <- rbind(input_params, data.frame(
            Category = "Utilities",
            Parameter = utility_data$Description[i],
            Value = as.character(utility_data$Live[i])
          ))
        }

        writeData(wb, "Input Parameters", input_params)

        # 2. Summary Table
        addWorksheet(wb, "Summary")
        writeData(wb, "Summary", s_data$summary_table)

        # 3. Cost Breakdown by Type
        addWorksheet(wb, "Cost Breakdown")
        cost_breakdown <- data.frame(
          Cost_Type = c("Recurring Costs", "Transition Costs", "Drug Costs", "Total Cost"),
          Control = c(res_c$Recurring_Cost, res_c$Trans_Cost, res_c$Drug_Cost, res_c$Cost),
          Treatment = c(res_t$Recurring_Cost, res_t$Trans_Cost, res_t$Drug_Cost, res_t$Cost),
          Incremental = c(
            res_t$Recurring_Cost - res_c$Recurring_Cost,
            res_t$Trans_Cost - res_c$Trans_Cost,
            res_t$Drug_Cost - res_c$Drug_Cost,
            res_t$Cost - res_c$Cost
          )
        )
        writeData(wb, "Cost Breakdown", cost_breakdown)

        # 4. QALY Breakdown by Health State
        addWorksheet(wb, "QALY Breakdown")
        qaly_breakdown <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(res_c$QALY_K1, res_c$QALY_K2, res_c$QALY_K3, res_c$QALY_K4a, res_c$QALY_K4b, res_c$QALY),
          Treatment = c(res_t$QALY_K1, res_t$QALY_K2, res_t$QALY_K3, res_t$QALY_K4a, res_t$QALY_K4b, res_t$QALY),
          Incremental = c(
            res_t$QALY_K1 - res_c$QALY_K1,
            res_t$QALY_K2 - res_c$QALY_K2,
            res_t$QALY_K3 - res_c$QALY_K3,
            res_t$QALY_K4a - res_c$QALY_K4a,
            res_t$QALY_K4b - res_c$QALY_K4b,
            res_t$QALY - res_c$QALY
          )
        )
        writeData(wb, "QALY Breakdown", qaly_breakdown)

        # 5. LY Breakdown by Health State
        addWorksheet(wb, "LY Breakdown")
        ly_breakdown <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(res_c$LY_K1, res_c$LY_K2, res_c$LY_K3, res_c$LY_K4a, res_c$LY_K4b, res_c$LY),
          Treatment = c(res_t$LY_K1, res_t$LY_K2, res_t$LY_K3, res_t$LY_K4a, res_t$LY_K4b, res_t$LY),
          Incremental = c(
            res_t$LY_K1 - res_c$LY_K1,
            res_t$LY_K2 - res_c$LY_K2,
            res_t$LY_K3 - res_c$LY_K3,
            res_t$LY_K4a - res_c$LY_K4a,
            res_t$LY_K4b - res_c$LY_K4b,
            res_t$LY - res_c$LY
          )
        )
        writeData(wb, "LY Breakdown", ly_breakdown)

        # 6. Recurring Costs by Health State
        addWorksheet(wb, "Recurring Costs")
        recurring_costs <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(res_c$Rec_Cost_K1, res_c$Rec_Cost_K2, res_c$Rec_Cost_K3, res_c$Rec_Cost_K4a, res_c$Rec_Cost_K4b, res_c$Recurring_Cost),
          Treatment = c(res_t$Rec_Cost_K1, res_t$Rec_Cost_K2, res_t$Rec_Cost_K3, res_t$Rec_Cost_K4a, res_t$Rec_Cost_K4b, res_t$Recurring_Cost),
          Incremental = c(
            res_t$Rec_Cost_K1 - res_c$Rec_Cost_K1,
            res_t$Rec_Cost_K2 - res_c$Rec_Cost_K2,
            res_t$Rec_Cost_K3 - res_c$Rec_Cost_K3,
            res_t$Rec_Cost_K4a - res_c$Rec_Cost_K4a,
            res_t$Rec_Cost_K4b - res_c$Rec_Cost_K4b,
            res_t$Recurring_Cost - res_c$Recurring_Cost
          )
        )
        writeData(wb, "Recurring Costs", recurring_costs)

        # 7. Transition Costs by Health State
        addWorksheet(wb, "Transition Costs")
        death_cost_c <- if(!is.null(res_c$Trans_Cost_Death)) res_c$Trans_Cost_Death else 0
        death_cost_t <- if(!is.null(res_t$Trans_Cost_Death)) res_t$Trans_Cost_Death else 0

        if(death_cost_c > 0 || death_cost_t > 0) {
          transition_costs <- data.frame(
            Health_State = c("K2", "K3", "K4a", "K4b", "Death", "Total"),
            Control = c(res_c$Trans_Cost_K2, res_c$Trans_Cost_K3, res_c$Trans_Cost_K4a, res_c$Trans_Cost_K4b, death_cost_c, res_c$Trans_Cost),
            Treatment = c(res_t$Trans_Cost_K2, res_t$Trans_Cost_K3, res_t$Trans_Cost_K4a, res_t$Trans_Cost_K4b, death_cost_t, res_t$Trans_Cost),
            Incremental = c(
              res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2,
              res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3,
              res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a,
              res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b,
              death_cost_t - death_cost_c,
              res_t$Trans_Cost - res_c$Trans_Cost
            )
          )
        } else {
          transition_costs <- data.frame(
            Health_State = c("K2", "K3", "K4a", "K4b", "Total"),
            Control = c(res_c$Trans_Cost_K2, res_c$Trans_Cost_K3, res_c$Trans_Cost_K4a, res_c$Trans_Cost_K4b, res_c$Trans_Cost),
            Treatment = c(res_t$Trans_Cost_K2, res_t$Trans_Cost_K3, res_t$Trans_Cost_K4a, res_t$Trans_Cost_K4b, res_t$Trans_Cost),
            Incremental = c(
              res_t$Trans_Cost_K2 - res_c$Trans_Cost_K2,
              res_t$Trans_Cost_K3 - res_c$Trans_Cost_K3,
              res_t$Trans_Cost_K4a - res_c$Trans_Cost_K4a,
              res_t$Trans_Cost_K4b - res_c$Trans_Cost_K4b,
              res_t$Trans_Cost - res_c$Trans_Cost
            )
          )
        }
        writeData(wb, "Transition Costs", transition_costs)

        # 8. Drug Costs by Health State
        addWorksheet(wb, "Drug Costs")
        drug_costs <- data.frame(
          Health_State = c("K1", "K2", "K3", "K4a", "K4b", "Total"),
          Control = c(res_c$Drug_Cost_K1, res_c$Drug_Cost_K2, res_c$Drug_Cost_K3, res_c$Drug_Cost_K4a, res_c$Drug_Cost_K4b, res_c$Drug_Cost),
          Treatment = c(res_t$Drug_Cost_K1, res_t$Drug_Cost_K2, res_t$Drug_Cost_K3, res_t$Drug_Cost_K4a, res_t$Drug_Cost_K4b, res_t$Drug_Cost),
          Incremental = c(
            res_t$Drug_Cost_K1 - res_c$Drug_Cost_K1,
            res_t$Drug_Cost_K2 - res_c$Drug_Cost_K2,
            res_t$Drug_Cost_K3 - res_c$Drug_Cost_K3,
            res_t$Drug_Cost_K4a - res_c$Drug_Cost_K4a,
            res_t$Drug_Cost_K4b - res_c$Drug_Cost_K4b,
            res_t$Drug_Cost - res_c$Drug_Cost
          )
        )
        writeData(wb, "Drug Costs", drug_costs)

        # 9. Societal QALY Breakdown
        addWorksheet(wb, "Societal QALY")
        patient_qaly_c <- if(!is.null(res_c$Patient_QALY)) res_c$Patient_QALY else sum(res_c$QALY_K1, res_c$QALY_K2, res_c$QALY_K3, res_c$QALY_K4a, res_c$QALY_K4b, na.rm = TRUE)
        patient_qaly_t <- if(!is.null(res_t$Patient_QALY)) res_t$Patient_QALY else sum(res_t$QALY_K1, res_t$QALY_K2, res_t$QALY_K3, res_t$QALY_K4a, res_t$QALY_K4b, na.rm = TRUE)
        caregiver_qaly_c <- if(!is.null(res_c$Caregiver_QALY)) res_c$Caregiver_QALY else 0
        caregiver_qaly_t <- if(!is.null(res_t$Caregiver_QALY)) res_t$Caregiver_QALY else 0

        societal_qaly <- data.frame(
          QALY_Type = c("Patient QALYs", "Caregiver QALYs", "Total QALYs"),
          Control = c(patient_qaly_c, caregiver_qaly_c, res_c$QALY),
          Treatment = c(patient_qaly_t, caregiver_qaly_t, res_t$QALY),
          Incremental = c(
            patient_qaly_t - patient_qaly_c,
            caregiver_qaly_t - caregiver_qaly_c,
            res_t$QALY - res_c$QALY
          )
        )
        writeData(wb, "Societal QALY", societal_qaly)

        # 10. Full Markov Trace - Control
        addWorksheet(wb, "Trace - Control")
        trace_control <- as.data.frame(res_c$trace)
        writeData(wb, "Trace - Control", trace_control)

        # 11. Full Markov Trace - Treatment
        addWorksheet(wb, "Trace - Treatment")
        trace_treatment <- as.data.frame(res_t$trace)
        writeData(wb, "Trace - Treatment", trace_treatment)

        # Save the workbook
        saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

  })
}