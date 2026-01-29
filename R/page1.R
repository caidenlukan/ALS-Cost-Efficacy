source("R/Modeling/model_inputs.R")
source("R/Modeling/economic_engine.R")

# ---- Helper Function: Slider with Numeric Input ----
sliderNumericInput <- function(ns, inputId, label, min, max, value, step = 0.001) {
  tagList(
    tags$div(
      style = "display: flex; align-items: flex-start; gap: 10px; margin-bottom: 15px;",
      tags$div(
        style = "flex: 3;",
        sliderInput(
          inputId = ns(inputId),
          label = label,
          min = min,
          max = max,
          value = value,
          step = step
        )
      ),
      tags$div(
        style = "flex: 1; padding-top: 25px;",
        numericInput(
          inputId = ns(paste0(inputId, "_numeric")),
          label = NULL,
          min = min,
          max = max,
          value = value,
          step = step,
          width = "100%"
        )
      )
    )
  )
}

# ---- Page 1 Module ----
page1_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page1",
    fluidRow(
      box(
        title = "User Inputs", width = 6, solidHeader = TRUE, status = "info",
        p("Note -- The drop down for cycle length does not connect to the markov transition matrix yet-Use Months."), 
        numericInput(
          ns("starting_age"), 
          label = "Starting Age:",
          value = 60,
          min = 0, 
          max = 98, 
          step = 1
        ),
        numericInput(
          ns("ending_age"), 
          label = "Maximum Age:",
          value = 85,
          min = 0, 
          max = 99, 
          step = 1
        ),
        numericInput(
          ns("proportion_female"), 
          label = "Proportion Female:",
          value = 0.5,
          min = 0, 
          max = 1, 
          step = 0.01
        ), 
        selectizeInput(
          inputId = ns("control_treatment_group"),
          label = "Control Treatment Group:",
          choices = c("Hypothetical Treatment Option" = "Hypothetical",
                      "Placeholder + Riluzole" = "Placeholder",
                      "Edarvone + Riluzole" = "Edarvone",
                      "Riluzole (Standard of Care)" = "Control"),
          selected = "Control",
          multiple = FALSE,
          options = list(
            placeholder = 'Select a treatment group...',
            create = FALSE
          )
        ),
        selectizeInput(
          inputId = ns("treatment_treatment_group"),
          label = "Comparison Treatment Group:",
          choices = c("Hypothetical Treatment Option" = "Hypothetical",
                      "Placeholder + Riluzole" = "Placeholder",
                      "Edarvone + Riluzole" = "Edarvone",
                      "Riluzole (Standard of Care)" = "Control"),
          selected = "Hypothetical",
          multiple = FALSE,
          options = list(
            placeholder = 'Select a treatment group...',
            create = FALSE
          )
        ),
        selectizeInput(
          inputId = ns("drug_coverage"),
          label = "Stages to incur drug cost:",
          choices = c("All stages" = FALSE, 
                      "1 - 3"=TRUE),
          selected = TRUE,
          multiple = FALSE,
          options = list(
            placeholder = 'Select drug coverage...',
            create = FALSE
          )
        ),
        numericInput(
          ns("discount_rate"), 
          label = "Discount rate (0-1):",
          value = 0.03,
          min = 0, 
          max = 1, 
          step = 0.001
        ), 
        selectizeInput(
          inputId = ns("time_frame_units"),
          label = "Time Frame: DO NOT CHANGE",
          choices = c("Years" = "Y", 
                      "Daily"="D",
                      "Weekly"="W",
                      "Monthly"="M",
                      "Q2 weeks" = "Q2W", 
                      "Q3 months" = "Q3M", 
                      "Q6 months" = "Q6M"),
          selected = "M",
          multiple = FALSE,
          options = list(
            placeholder = 'Select a time frame...',
            create = FALSE
          )
        ), 
        selectizeInput(
          inputId = ns("cycle_length_units"),
          label = "Cycle Length: DO NOT CHANGE",
          choices = c("Years" = "Y", 
                      "Daily"="D",
                      "Weekly"="W",
                      "Monthly"="M",
                      "Q2 weeks" = "Q2W", 
                      "Q3 months" = "Q3M", 
                      "Q6 months" = "Q6M"),
          selected = "M",
          multiple = FALSE,
          options = list(
            placeholder = 'Select a time frame...',
            create = FALSE
          )
        )
      ),
      box(
        title = "General Inputs", width = 6, solidHeader = TRUE, status = "info",
        p("Adjust general model parameters below."),
        
        
        numericInput(
          ns("psa_simulations"), 
          label = "PSA simulations:",
          value = 100,
          min = 0, 
          max = 10000, 
          step = 100
        ), 
        numericInput(
          ns("owsa_variability"), 
          label = "OWSA variability:",
          value = 0.1,
          min = 0, 
          max = 1, 
          step = 0.05
        ),
        selectizeInput(
          inputId = ns("perspective"),
          label = "Perspective:",
          choices = c("Payer" = "P", 
                      "Societal"="S"),
          selected = "P",
          multiple = FALSE,
          options = list(
            placeholder = 'Select a perspective...',
            create = FALSE
          )
        ), 
        selectizeInput(
          inputId = ns("caregiver_99"),
          label = "If there is 99% of people who die, do you want to stop adding caregiver lifeyears to utilities:",
          choices = c("Yes" = TRUE, 
                      "No"=FALSE),
          selected = FALSE,
          multiple = FALSE,
          options = list(
            placeholder = 'Select an option...',
            create = FALSE
          )
        ), 
        selectizeInput(
          inputId = ns("lifetable_option"),
          label = "Life Table Option for patients:",
          choices = c("Yes" = TRUE, 
                      "No"= FALSE),
          selected = FALSE,
          multiple = FALSE,
          options = list(
            placeholder = 'Select an option...',
            create = FALSE
          )
        ), 
        selectizeInput(
          inputId = ns("lifetable_option_caregivers"),
          label = "Life table option for care givers:",
          choices = c("Yes" = TRUE, 
                      "No"= FALSE),
          selected = FALSE,
          multiple = FALSE,
          options = list(
            placeholder = 'Select an option...',
            create = FALSE
          )
        ), 
        selectizeInput(
          inputId = ns("half_cycle_correction"),
          label = "Apply half cycle correction:",
          choices = c("Yes" = TRUE,
                      "No"=FALSE),
          selected = FALSE,
          multiple = FALSE,
          options = list(
            placeholder = 'Select an option...',
            create = FALSE
          )
        ),
        numericInput(
          ns("qaly_threshold"),
          label = "QALY Threshold ($/QALY):",
          value = 150000,
          min = 0,
          max = 1000000,
          step = 10000
        ),
        checkboxInput(
          ns("use_evly"),
          label = "Use evLY (extrapolated Life Years) instead of QALYs for ICER",
          value = FALSE
        )
      )
    ),
    fluidRow(
      box(title = "Hypothetical Treatment Parameters", width = 3, solidHeader = TRUE, status = "info",
        checkboxGroupInput(
          inputId = ns("hyp_tx_initiation_stages"),
          label = "Stages where hypothetical drug can be initiated:",
          choices = c("K1" = "K1", "K2" = "K2", "K3" = "K3"),
          selected = c("K1", "K2", "K3"),
          inline = TRUE
        ),
        selectizeInput(
          inputId = ns("hyp_tx_frequency"),
          label = "Treatment Frequency:",
          choices = c("One-time only" = "one_time",
                      "Every month" = "monthly",
                      "Every 3 months" = "quarterly",
                      "Every 6 months" = "biannual"),
          selected = "one_time",
          multiple = FALSE,
          options = list(
            placeholder = 'Select treatment frequency...',
            create = FALSE
          )
        ),
        checkboxInput(
          inputId = ns("hyp_include_riluzole"),
          label = "Include Riluzole costs for patients NOT on hypothetical treatment",
          value = TRUE
        ),
        sliderNumericInput(
          ns = ns,
          inputId = "hazard_ratio_tx_progression_other",
          label = "HR progression (stages 1-3) (0-1):",
          min = 0,
          max = 1,
          value = 1,
          step = 0.001
        ),
        sliderNumericInput(
          ns = ns,
          inputId = "hazard_ratio_tx_4a_4b",
          label = "HR 4a-4b (0-1):",
          min = 0,
          max = 1,
          value = 1,
          step = 0.001
        ),
        sliderNumericInput(
          ns = ns,
          inputId = "hazard_ratio_tx_death",
          label = "HR death (0-1):",
          min = 0,
          max = 1,
          value = 1,
          step = 0.001
        ),
        sliderNumericInput(
          ns = ns,
          inputId = "relative_risk_tx_progression",
          label = "RR progression (0-1):",
          min = 0,
          max = 1,
          value = 0.5,
          step = 0.001
        ),
        sliderNumericInput(
          ns = ns,
          inputId = "relative_risk_tx_death",
          label = "RR death (0-1):",
          min = 0,
          max = 1,
          value = 0.5,
          step = 0.001
        ),
        numericInput(
          ns("tx_benefit_tx"),
          label = "Treatment Benefit for treatment (0-1):",
          min = 0,
          max = 1,
          value = 1,
          step = 0.01
        ),
        numericInput(
          ns("tx_disc_probability"),
          label = "Treatment discontinuation probability; Recommended value is XXX:",
          min = 0,
          max = 1,
          value = 0,
          step = 0.000001
        )
      ), 
      box(title = "Placeholder Treatment Parameters (+ Riluzole)", width = 3, solidHeader = TRUE, status = "info",
        checkboxGroupInput(
          inputId = ns("placeholder_tx_initiation_stages"),
          label = "Stages where placeholder drug can be initiated:",
          choices = c("K1" = "K1", "K2" = "K2", "K3" = "K3"),
          selected = c("K1", "K2", "K3"),
          inline = TRUE
        ),
        selectizeInput(
          inputId = ns("placeholder_tx_frequency"),
          label = "Treatment Frequency:",
          choices = c("One-time only" = "one_time",
                      "Every month" = "monthly",
                      "Every 3 months" = "quarterly",
                      "Every 6 months" = "biannual"),
          selected = "one_time",
          multiple = FALSE,
          options = list(
            placeholder = 'Select treatment frequency...',
            create = FALSE
          )
        ),
        checkboxInput(
          inputId = ns("placeholder_include_riluzole"),
          label = "Include Riluzole costs for all patients",
          value = TRUE
        ),
        checkboxInput(
          inputId = ns("placeholder_delay_hr_rr"),
          label = "Apply HR/RR only after first year (12 cycles)",
          value = FALSE
        ),
        sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_placeholder_progression",
            label = "HR progression (stages 1-3) (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_placeholder_4a_4b",
            label = "HR 4a-4b (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_placeholder_death",
            label = "HR death (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "relative_risk_placeholder_progression",
            label = "RR progression (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "relative_risk_placeholder_death",
            label = "RR death (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          numericInput(
            ns("tx_benefit_placeholder"),
            label = "Treatment Benefit (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.01
          ),
          numericInput(
            ns("placeholder_disc_probability"),
            label = "Discontinuation probability:",
            min = 0,
            max = 1,
            value = 0,
            step = 0.0001
          ),
          numericInput(
            ns("placeholder_IV_use"),
            label = "IV use proportion (0-1):",
            min = 0,
            max = 1,
            value = 0,
            step = 0.01
          )
      ),
      box(title = "Edarvone Parameters", width = 3, solidHeader = TRUE, status = "info",
        sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_Edarvone_progression",
            label = "HR progression:",
            min = 0,
            max = 1,
            value = 0.665,
            step = 0.000001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_Edarvone_4a_4b",
            label = "Hazard Ratio 4a 4b:",
            min = 0,
            max = 1,
            value = 1,
            step = 0.000001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_Edarvone_death",
            label = "Hazard Ratio Death:",
            min = 0,
            max = 1,
            value = 1,
            step = 0.000001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "relative_risk_Edarvone_death",
            label = "RR death (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          numericInput(
            ns("tx_benefit_Edarvone"),
            label = "Treatment Benefit(0-1):",
            min = 0,
            max = 1,
            value = 0.35,
            step = 0.0001
          ),
          numericInput(
            ns("Edarvone_disc_probability"),
            label = "Discontinuation probability:",
            min = 0,
            max = 1,
            value = 1 - exp(log(1-0.014)/6),
            step = 0.000000000001
          ),
          numericInput(
            ns("Edarvone_IV_use"),
            label = "IV use proportion (0-1):",
            min = 0,
            max = 1,
            value = 0.253,
            step = 0.000001
          ),
          selectizeInput(
            inputId = ns("Edarvone_IV_switch"),
            label = "IV Administration:",
            choices = c("On (use proportion above)" = "on",
                        "Off (ignore proportion, set to 1)" = "off"),
            selected = "on",
            multiple = FALSE,
            options = list(
              placeholder = 'Select IV option...',
              create = FALSE
            )
          )
      ),
    
    box(title = "Control Riluzole Parameters", width = 3, solidHeader = TRUE, status = "info",
        sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_control_progression",
            label = "HR progression (stages 1-3) (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_control_4a_4b",
            label = "HR 4a-4b (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "hazard_ratio_control_death",
            label = "HR death (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "relative_risk_control_progression",
            label = "RR progression (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          sliderNumericInput(
            ns = ns,
            inputId = "relative_risk_control_death",
            label = "RR death (0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.001
          ),
          numericInput(
            ns("tx_benefit_control"),
            label = "Treatment Benefit(0-1):",
            min = 0,
            max = 1,
            value = 1,
            step = 0.01
          ),
          numericInput(
            ns("control_disc_probability"),
            label = "Discontinuation probability:",
            min = 0,
            max = 1,
            value = 0,
            step = 0.000001
          ),
          numericInput(
            ns("control_baseline_use"),
            label = "Baseline use (0-1)",
            min = 0,
            max = 1,
            value = 1,
            step = 0.000001
          )
      )
    ),
    fluidRow(
      box(
        title = "Control Probability Inputs", width = 6, solidHeader = TRUE, status = "info",
        DTOutput(ns("control_matrix"))
      ),
      box(
        title = "Treatment Probability Inputs", width = 6, solidHeader = TRUE, status = "info",
        DTOutput(ns("treatment_matrix"))
      )
    ),
    fluidRow(
      box(
        title = "Sensitivity Analysis Parameter Selection", width = 12, solidHeader = TRUE, status = "warning",
        p("Select which clinical parameters to include in OWSA and PSA (unchecked parameters will use base case values):"),
        fluidRow(
          column(3,
            h4("Hypothetical Treatment"),
            checkboxInput(ns("include_hr_tx_progression"), "HR Progression", value = TRUE),
            checkboxInput(ns("include_hr_tx_4a_4b"), "HR 4a-4b", value = TRUE),
            checkboxInput(ns("include_hr_tx_death"), "HR Death", value = TRUE),
            checkboxInput(ns("include_rr_tx_progression"), "RR Progression", value = TRUE),
            checkboxInput(ns("include_rr_tx_death"), "RR Death", value = TRUE),
            checkboxInput(ns("include_tx_benefit_tx"), "Treatment Benefit", value = TRUE),
            checkboxInput(ns("include_p_disc_tx"), "Discontinuation Probability", value = TRUE)
          ),
          column(3,
            h4("Placeholder"),
            checkboxInput(ns("include_hr_placeholder_progression"), "HR Progression", value = TRUE),
            checkboxInput(ns("include_hr_placeholder_4a_4b"), "HR 4a-4b", value = TRUE),
            checkboxInput(ns("include_hr_placeholder_death"), "HR Death", value = TRUE),
            checkboxInput(ns("include_rr_placeholder_progression"), "RR Progression", value = TRUE),
            checkboxInput(ns("include_rr_placeholder_death"), "RR Death", value = TRUE),
            checkboxInput(ns("include_tx_benefit_placeholder"), "Treatment Benefit", value = TRUE),
            checkboxInput(ns("include_p_disc_placeholder"), "Discontinuation Probability", value = TRUE)
          ),
          column(3,
            h4("Edarvone"),
            checkboxInput(ns("include_hr_edarv_progression"), "HR Progression", value = TRUE),
            checkboxInput(ns("include_hr_edarv_4a_4b"), "HR 4a-4b", value = TRUE),
            checkboxInput(ns("include_hr_edarv_death"), "HR Death", value = TRUE),
            checkboxInput(ns("include_rr_edarv_death"), "RR Death", value = TRUE),
            checkboxInput(ns("include_tx_benefit_edarv"), "Treatment Benefit", value = TRUE),
            checkboxInput(ns("include_p_disc_edarv"), "Discontinuation Probability", value = TRUE)
          ),
          column(3,
            h4("Control"),
            checkboxInput(ns("include_hr_control_progression"), "HR Progression", value = TRUE),
            checkboxInput(ns("include_hr_control_4a_4b"), "HR 4a-4b", value = TRUE),
            checkboxInput(ns("include_hr_control_death"), "HR Death", value = TRUE),
            checkboxInput(ns("include_rr_control_progression"), "RR Progression", value = TRUE),
            checkboxInput(ns("include_rr_control_death"), "RR Death", value = TRUE),
            checkboxInput(ns("include_tx_benefit_control"), "Treatment Benefit", value = TRUE),
            checkboxInput(ns("include_p_disc_control"), "Discontinuation Probability", value = TRUE)
          )
        ),
        hr(),
        fluidRow(
          column(12,
            h4("Transition Probabilities"),
            p("Select which transition probabilities to include in sensitivity analysis:"),
            p(strong("OWSA:"), "Each selected transition is varied individually. ",
              strong("PSA:"), "If any transition from a state is selected, the entire row is sampled using Dirichlet distribution."),
            # K1 Transitions
            h5("From K1:"),
            fluidRow(
              column(2, checkboxInput(ns("include_tp_K1_K1"), "K1→K1", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K1_K2"), "K1→K2", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K1_K3"), "K1→K3", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K1_K4a"), "K1→K4a", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K1_K4b"), "K1→K4b", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K1_D"), "K1→D", value = TRUE))
            ),
            # K2 Transitions
            h5("From K2:"),
            fluidRow(
              column(2, checkboxInput(ns("include_tp_K2_K2"), "K2→K2", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K2_K3"), "K2→K3", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K2_K4a"), "K2→K4a", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K2_K4b"), "K2→K4b", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K2_D"), "K2→D", value = TRUE))
            ),
            # K3 Transitions
            h5("From K3:"),
            fluidRow(
              column(2, checkboxInput(ns("include_tp_K3_K3"), "K3→K3", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K3_K4a"), "K3→K4a", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K3_K4b"), "K3→K4b", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K3_D"), "K3→D", value = TRUE))
            ),
            # K4a Transitions
            h5("From K4a:"),
            fluidRow(
              column(2, checkboxInput(ns("include_tp_K4a_K4a"), "K4a→K4a", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K4a_K4b"), "K4a→K4b", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K4a_D"), "K4a→D", value = TRUE))
            ),
            # K4b Transitions
            h5("From K4b:"),
            fluidRow(
              column(2, checkboxInput(ns("include_tp_K4b_K4b"), "K4b→K4b", value = TRUE)),
              column(2, checkboxInput(ns("include_tp_K4b_D"), "K4b→D", value = TRUE))
            )
          )
        )
      )
    ),
    fluidRow(
      box(
        title = "Distribution Inputs", width = 12, solidHeader = TRUE, status = "info",
        p("Enter all parameters below -- Ensure the sum is equal to one:"),
        fluidRow(
          column(2, numericInput(ns("K1_dist"), "K1", value = 675/3199, step = 0.0001)),
          column(2, numericInput(ns("K2_dist"), "K2", value = 895/3199, step = 0.0001)),
          column(2, numericInput(ns("K3_dist"), "K3", value = 804/3199, step = 0.0001)),
          column(2, numericInput(ns("K4a_dist"), "K4a", value = 685/3199, step = 0.0001)),
          column(2, numericInput(ns("K4b_dist"), "K4b", value = 140/3199, step = 0.0001)),
          column(2, numericInput(ns("D"), "Death", value = 0, step = 0.1))
        )
      )
    )
  )
}
page1_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Sync Slider and Numeric Inputs ---
    # Helper function to create sync observers
    syncSliderNumeric <- function(inputId) {
      # Sync slider to numeric
      observeEvent(input[[paste0(inputId, "_numeric")]], {
        val <- input[[paste0(inputId, "_numeric")]]
        if (!is.null(val) && !identical(val, input[[inputId]])) {
          updateSliderInput(session, inputId, value = val)
        }
      }, ignoreInit = TRUE)

      # Sync numeric to slider
      observeEvent(input[[inputId]], {
        val <- input[[inputId]]
        if (!is.null(val) && !identical(val, input[[paste0(inputId, "_numeric")]])) {
          updateNumericInput(session, paste0(inputId, "_numeric"), value = val)
        }
      }, ignoreInit = TRUE)
    }

    # Sync all slider-numeric pairs
    # Hypothetical Treatment
    syncSliderNumeric("hazard_ratio_tx_progression_other")
    syncSliderNumeric("hazard_ratio_tx_4a_4b")
    syncSliderNumeric("hazard_ratio_tx_death")
    syncSliderNumeric("relative_risk_tx_progression")
    syncSliderNumeric("relative_risk_tx_death")

    # Placeholder Treatment
    syncSliderNumeric("hazard_ratio_placeholder_progression")
    syncSliderNumeric("hazard_ratio_placeholder_4a_4b")
    syncSliderNumeric("hazard_ratio_placeholder_death")
    syncSliderNumeric("relative_risk_placeholder_progression")
    syncSliderNumeric("relative_risk_placeholder_death")

    # Edarvone
    syncSliderNumeric("hazard_ratio_Edarvone_progression")
    syncSliderNumeric("hazard_ratio_Edarvone_4a_4b")
    syncSliderNumeric("hazard_ratio_Edarvone_death")
    syncSliderNumeric("relative_risk_Edarvone_death")

    # Control (Riluzole)
    syncSliderNumeric("hazard_ratio_control_progression")
    syncSliderNumeric("hazard_ratio_control_4a_4b")
    syncSliderNumeric("hazard_ratio_control_death")
    syncSliderNumeric("relative_risk_control_progression")
    syncSliderNumeric("relative_risk_control_death")

    # --- 1. Reactive Variable Definitions (Explicitly defined local reactives) ---
    
    # Selection Groups
    reactive_control_treatment_group <- reactive({ input$control_treatment_group })
    reactive_treatment_treatment_group <- reactive({ input$treatment_treatment_group })
    # print("HI")

    ####Treatment (Hypothetical)####
    # These take the UI input and wrap them in a local reactive function
    reactive_hr_tx_progression <- reactive({ input$hazard_ratio_tx_progression_other })
    reactive_hr_tx_4a_4b <- reactive({ input$hazard_ratio_tx_4a_4b })
    reactive_hr_tx_death <- reactive({ input$hazard_ratio_tx_death })
    reactive_rr_tx_progression <- reactive({ input$relative_risk_tx_progression })
    reactive_rr_tx_death <- reactive({ input$relative_risk_tx_death })
    reactive_tx_benefit_tx <- reactive({ input$tx_benefit_tx })

    # print("Reactive Functions Loaded.")
    ####Placeholder####
    reactive_hr_placeholder_progression <- reactive({ input$hazard_ratio_placeholder_progression })
    reactive_hr_placeholder_4a_4b <- reactive({ input$hazard_ratio_placeholder_4a_4b })
    reactive_hr_placeholder_death <- reactive({ input$hazard_ratio_placeholder_death })
    reactive_rr_placeholder_progression <- reactive({ input$relative_risk_placeholder_progression })
    reactive_rr_placeholder_death <- reactive({ input$relative_risk_placeholder_death })
    reactive_tx_benefit_placeholder <- reactive({ input$tx_benefit_placeholder })

    ####Edarvone####
    reactive_hr_edarv_progression <- reactive({ input$hazard_ratio_Edarvone_progression })
    reactive_hr_edarv_4a_4b <- reactive({ input$hazard_ratio_Edarvone_4a_4b })
    reactive_hr_edarv_death <- reactive({ input$hazard_ratio_Edarvone_death })
    reactive_rr_edarv_death <- reactive({ input$relative_risk_Edarvone_death })
    reactive_tx_benefit_edarv <- reactive({ input$tx_benefit_Edarvone })

    ####Control (Riluzole)####
    reactive_hr_control_progression <- reactive({ input$hazard_ratio_control_progression })
    reactive_hr_control_4a_4b <- reactive({ input$hazard_ratio_control_4a_4b })
    reactive_hr_control_death <- reactive({ input$hazard_ratio_control_death })
    reactive_rr_control_progression <- reactive({ input$relative_risk_control_progression })
    reactive_rr_control_death <- reactive({ input$relative_risk_control_death })
    reactive_tx_benefit_control <- reactive({ input$tx_benefit_control })
    
    
    # --- 2. Markov Matrix Creation (Control Arm) ---
    reactive_transition_matrix_control <- reactive({

      req(input$control_treatment_group)

      # Initialize variables (Calling the local reactives here with '()')
      hr_prog <- reactive_hr_control_progression()
      hr_4a_4b <- reactive_hr_control_4a_4b()
      hr_death <- reactive_hr_control_death()
      hr_death2 <- FALSE
      rr_progression <- reactive_rr_control_progression()
      rr_death <- reactive_rr_control_death()
      tx_ben <-  reactive_tx_benefit_control()

      # Determine HR based on selected control group
      if (input$control_treatment_group == "Hypothetical") {
        # CRITICAL: These must call the local reactive functions
        hr_prog <- reactive_hr_tx_progression()
        hr_4a_4b <- reactive_hr_tx_4a_4b()
        hr_death <- reactive_hr_tx_death()
        hr_death2 <- FALSE
        rr_progression <- reactive_rr_tx_progression()
        rr_death <- reactive_rr_tx_death()
        tx_ben <-  reactive_tx_benefit_tx()
      } else if (input$control_treatment_group == "Placeholder") {
        # Placeholder specific HRs (same structure as Control/Riluzole)
        hr_prog <- reactive_hr_placeholder_progression()
        hr_4a_4b <- reactive_hr_placeholder_4a_4b()
        hr_death <- reactive_hr_placeholder_death()
        hr_death2 <- FALSE
        rr_progression <- reactive_rr_placeholder_progression()
        rr_death <- reactive_rr_placeholder_death()
        tx_ben <-  reactive_tx_benefit_placeholder()
      } else if (input$control_treatment_group == "Edarvone") {
        hr_prog <- reactive_hr_edarv_progression()
        hr_4a_4b <- reactive_hr_edarv_4a_4b()
        hr_death <- reactive_hr_edarv_death()
        hr_death2 <- FALSE
        rr_progression <- FALSE
        rr_death <- reactive_rr_edarv_death()
        tx_ben <-  reactive_tx_benefit_edarv()
      } else if (input$control_treatment_group == "Control") {
        # Control (Riluzole) - use defaults already set above
        # Variables already initialized with Control reactive values
      }

      transition_matrix_creator(
        transition_probabilities,
        hr_tx_progression_var = hr_prog,
        hr_tx_4a_4b_var = hr_4a_4b,
        hr_tx_death_var = hr_death,
        hr_tx_death2_var = hr_death2,
        rr_tx_progression_var = rr_progression,
        rr_tx_death_var = rr_death,
        tx_benefit_var = tx_ben,
        iv_use_var = input$Edarvone_IV_use,
        tx_group_var = input$control_treatment_group
      )
    })
    
    output$control_matrix <- DT::renderDT({
      mat <- reactive_transition_matrix_control()
      # Convert matrix to data frame and round to 3 decimal places
      df <- as.data.frame(round(mat, 3))
      DT::datatable(df, editable = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    
    
    
    # --- 3. Markov Matrix Creation (Treatment Arm) ---
    reactive_transition_matrix_treatment <- reactive({

      req(input$treatment_treatment_group)

      # Initialize variables
      hr_prog <- reactive_hr_control_progression()
      hr_4a_4b <- reactive_hr_control_4a_4b()
      hr_death <- reactive_hr_control_death()
      hr_death2 <- FALSE
      rr_progression <- reactive_rr_control_progression()
      rr_death <- reactive_rr_control_death()
      tx_ben <-  reactive_tx_benefit_control()

      # Determine HR based on selected treatment group
      if (input$treatment_treatment_group == "Hypothetical") {
        # CRITICAL: These must call the local reactive functions
        hr_prog <- reactive_hr_tx_progression()
        hr_4a_4b <- reactive_hr_tx_4a_4b()
        hr_death <- reactive_hr_tx_death()
        hr_death2 <- FALSE
        rr_progression <- reactive_rr_tx_progression()
        rr_death <- reactive_rr_tx_death()
        tx_ben <-  reactive_tx_benefit_tx()
      } else if (input$treatment_treatment_group == "Placeholder") {
        # Placeholder specific HRs (same structure as Control/Riluzole)
        hr_prog <- reactive_hr_placeholder_progression()
        hr_4a_4b <- reactive_hr_placeholder_4a_4b()
        hr_death <- reactive_hr_placeholder_death()
        hr_death2 <- FALSE
        rr_progression <- reactive_rr_placeholder_progression()
        rr_death <- reactive_rr_placeholder_death()
        tx_ben <-  reactive_tx_benefit_placeholder()
      } else if (input$treatment_treatment_group == "Edarvone") {
        hr_prog <- reactive_hr_edarv_progression()
        hr_4a_4b <- reactive_hr_edarv_4a_4b()
        hr_death <- reactive_hr_edarv_death()
        hr_death2 <- FALSE
        rr_progression <- FALSE
        rr_death <- reactive_rr_edarv_death()
        tx_ben <-  reactive_tx_benefit_edarv()
      } else if (input$treatment_treatment_group == "Control") {
        # Control (Riluzole) - use defaults already set above
        # Variables already initialized with Control reactive values
      }

      transition_matrix_creator(
        transition_probabilities,
        hr_tx_progression_var = hr_prog,
        hr_tx_4a_4b_var = hr_4a_4b,
        hr_tx_death_var = hr_death,
        hr_tx_death2_var = hr_death2,
        rr_tx_progression_var = rr_progression,
        rr_tx_death_var = rr_death,
        tx_benefit_var = tx_ben,
        iv_use_var = input$Edarvone_IV_use,
        tx_group_var = input$treatment_treatment_group
      )
    })
    
    output$treatment_matrix <- DT::renderDT({
      mat <- reactive_transition_matrix_treatment()
      # Convert matrix to data frame and round to 3 decimal places
      df <- as.data.frame(round(mat, 3))
      DT::datatable(df, editable = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    
    
    
    # --- 4. Other Reactive Values ---
    reactive_input_distributiton <- reactive({
      setNames(
        c(input$K1_dist, input$K2_dist, input$K3_dist, input$K4a_dist, input$K4b_dist, input$D),
        c("K1", "K2", "K3", "K4a", "K4b", "D")
      )
    })
    
    # Define remaining reactive variables
    reactive_start_age <- reactive({ input$starting_age })
    reactive_end_age <- reactive({ input$ending_age })
    reactive_owsa_variability <- reactive({ input$owsa_variability })
    reactive_psa_simulations <- reactive({ input$psa_simulations })
    reactive_half_cycle_correction <- reactive({ input$half_cycle_correction })
    reactive_discount_rate <- reactive({ input$discount_rate })
    reactive_drug_coverage <- reactive({ input$drug_coverage})
    reactive_perspective <- reactive({ input$perspective})
    reactive_life_table_option <- reactive( {input$lifetable_option})
    reactive_tx_disc_probability <- reactive({ input$tx_disc_probability})
    reactive_placeholder_disc_probability <- reactive({ input$placeholder_disc_probability})
    reactive_Edarvone_disc_probability <- reactive({ input$Edarvone_disc_probability})
    reactive_control_disc_probability <- reactive({ input$control_disc_probability})
    reactive_placeholder_iv_use <- reactive({ input$placeholder_IV_use})
    reactive_edarvone_iv_use <- reactive({
      if(input$Edarvone_IV_switch == "on") {
        # Use whatever value is in the numeric input box
        input$Edarvone_IV_use
      } else {
        # Off: ignore the box and use 1
        1
      }
    })
    
    reactive_caregiver_99 <- reactive({input$caregiver_99})
    reactive_lifetable_option_caregivers <- reactive({input$lifetable_option_caregivers})
    reactive_hyp_tx_initiation_stages <- reactive({input$hyp_tx_initiation_stages})
    reactive_qaly_threshold <- reactive({input$qaly_threshold})
    reactive_use_evly <- reactive({input$use_evly})
    reactive_hyp_tx_frequency <- reactive({input$hyp_tx_frequency})
    reactive_hyp_include_riluzole <- reactive({input$hyp_include_riluzole})
    reactive_placeholder_tx_initiation_stages <- reactive({input$placeholder_tx_initiation_stages})
    reactive_placeholder_tx_frequency <- reactive({input$placeholder_tx_frequency})
    reactive_placeholder_include_riluzole <- reactive({input$placeholder_include_riluzole})
    reactive_placeholder_delay_hr_rr <- reactive({input$placeholder_delay_hr_rr})

    # --- Sensitivity Analysis Inclusion Flags ---
    # Hypothetical Treatment
    reactive_include_hr_tx_progression <- reactive({input$include_hr_tx_progression})
    reactive_include_hr_tx_4a_4b <- reactive({input$include_hr_tx_4a_4b})
    reactive_include_hr_tx_death <- reactive({input$include_hr_tx_death})
    reactive_include_rr_tx_progression <- reactive({input$include_rr_tx_progression})
    reactive_include_rr_tx_death <- reactive({input$include_rr_tx_death})
    reactive_include_tx_benefit_tx <- reactive({input$include_tx_benefit_tx})
    reactive_include_p_disc_tx <- reactive({input$include_p_disc_tx})

    # AMX
    reactive_include_hr_placeholder_progression <- reactive({input$include_hr_placeholder_progression})
    reactive_include_hr_placeholder_4a_4b <- reactive({input$include_hr_placeholder_4a_4b})
    reactive_include_hr_placeholder_death <- reactive({input$include_hr_placeholder_death})
    reactive_include_rr_placeholder_progression <- reactive({input$include_rr_placeholder_progression})
    reactive_include_rr_placeholder_death <- reactive({input$include_rr_placeholder_death})
    reactive_include_tx_benefit_placeholder <- reactive({input$include_tx_benefit_placeholder})
    reactive_include_p_disc_placeholder <- reactive({input$include_p_disc_placeholder})

    # Edarvone
    reactive_include_hr_edarv_progression <- reactive({input$include_hr_edarv_progression})
    reactive_include_hr_edarv_4a_4b <- reactive({input$include_hr_edarv_4a_4b})
    reactive_include_hr_edarv_death <- reactive({input$include_hr_edarv_death})
    reactive_include_rr_edarv_death <- reactive({input$include_rr_edarv_death})
    reactive_include_tx_benefit_edarv <- reactive({input$include_tx_benefit_edarv})
    reactive_include_p_disc_edarv <- reactive({input$include_p_disc_edarv})

    # Control
    reactive_include_hr_control_progression <- reactive({input$include_hr_control_progression})
    reactive_include_hr_control_4a_4b <- reactive({input$include_hr_control_4a_4b})
    reactive_include_hr_control_death <- reactive({input$include_hr_control_death})
    reactive_include_rr_control_progression <- reactive({input$include_rr_control_progression})
    reactive_include_rr_control_death <- reactive({input$include_rr_control_death})
    reactive_include_tx_benefit_control <- reactive({input$include_tx_benefit_control})
    reactive_include_p_disc_control <- reactive({input$include_p_disc_control})

    # Transition Probabilities - Individual Transitions
    # K1 transitions
    reactive_include_tp_K1_K1 <- reactive({input$include_tp_K1_K1})
    reactive_include_tp_K1_K2 <- reactive({input$include_tp_K1_K2})
    reactive_include_tp_K1_K3 <- reactive({input$include_tp_K1_K3})
    reactive_include_tp_K1_K4a <- reactive({input$include_tp_K1_K4a})
    reactive_include_tp_K1_K4b <- reactive({input$include_tp_K1_K4b})
    reactive_include_tp_K1_D <- reactive({input$include_tp_K1_D})
    # K2 transitions
    reactive_include_tp_K2_K2 <- reactive({input$include_tp_K2_K2})
    reactive_include_tp_K2_K3 <- reactive({input$include_tp_K2_K3})
    reactive_include_tp_K2_K4a <- reactive({input$include_tp_K2_K4a})
    reactive_include_tp_K2_K4b <- reactive({input$include_tp_K2_K4b})
    reactive_include_tp_K2_D <- reactive({input$include_tp_K2_D})
    # K3 transitions
    reactive_include_tp_K3_K3 <- reactive({input$include_tp_K3_K3})
    reactive_include_tp_K3_K4a <- reactive({input$include_tp_K3_K4a})
    reactive_include_tp_K3_K4b <- reactive({input$include_tp_K3_K4b})
    reactive_include_tp_K3_D <- reactive({input$include_tp_K3_D})
    # K4a transitions
    reactive_include_tp_K4a_K4a <- reactive({input$include_tp_K4a_K4a})
    reactive_include_tp_K4a_K4b <- reactive({input$include_tp_K4a_K4b})
    reactive_include_tp_K4a_D <- reactive({input$include_tp_K4a_D})
    # K4b transitions
    reactive_include_tp_K4b_K4b <- reactive({input$include_tp_K4b_K4b})
    reactive_include_tp_K4b_D <- reactive({input$include_tp_K4b_D})

    # --- 5. Return List ---
    # CRITICAL: These are the names the parent server (app.R) and other modules (page3.R) must use.
    # They should NOT contain 'hazard_ratio_...'
    return(list(
      # Hypothetical HRs
      hr_tx_progression = reactive_hr_tx_progression,
      hr_tx_4a_4b = reactive_hr_tx_4a_4b,
      hr_tx_death = reactive_hr_tx_death,
      rr_tx_progression = reactive_rr_tx_progression,
      rr_tx_death = reactive_rr_tx_death,
      tx_benefit_tx = reactive_tx_benefit_tx,

      # Placeholder HR/RRs
      hr_placeholder_progression = reactive_hr_placeholder_progression,
      hr_placeholder_4a_4b = reactive_hr_placeholder_4a_4b,
      hr_placeholder_death = reactive_hr_placeholder_death,
      rr_placeholder_progression = reactive_rr_placeholder_progression,
      rr_placeholder_death = reactive_rr_placeholder_death,
      tx_benefit_placeholder = reactive_tx_benefit_placeholder,

      # Edarvone HRs
      hr_edarv_progression = reactive_hr_edarv_progression,
      hr_edarv_4a_4b = reactive_hr_edarv_4a_4b,
      hr_edarv_death = reactive_hr_edarv_death,
      rr_edarv_death = reactive_rr_edarv_death,
      tx_benefit_edarv = reactive_tx_benefit_edarv,

      # Control HRs
      hr_control_progression = reactive_hr_control_progression,
      hr_control_4a_4b = reactive_hr_control_4a_4b,
      hr_control_death = reactive_hr_control_death,
      rr_control_progression = reactive_rr_control_progression,
      rr_control_death = reactive_rr_control_death,
      tx_benefit_control = reactive_tx_benefit_control,
      
      # General Model Inputs
      iv_use = reactive_edarvone_iv_use,
      input_distribution = reactive_input_distributiton,
      control_markov_matrix = reactive_transition_matrix_control,
      treatment_markov_matrix = reactive_transition_matrix_treatment,
      min_age = reactive_start_age,
      max_age = reactive_end_age, 
      owsa_variability = reactive_owsa_variability, 
      psa_simulations = reactive_psa_simulations, 
      half_cycle_correction = reactive_half_cycle_correction,
      control_treatment_group = reactive_control_treatment_group,
      treatment_treatment_group = reactive_treatment_treatment_group,
      discount_rate = reactive_discount_rate, 
      drug_coverage = reactive_drug_coverage, 
      perspective = reactive_perspective, 
      lifetable_option = reactive_life_table_option,
      lifetable_option_caregivers = reactive_lifetable_option_caregivers,
      caregiver_99 = reactive_caregiver_99,
      hyp_tx_initiation_stages = reactive_hyp_tx_initiation_stages,
      qaly_threshold = reactive_qaly_threshold,
      use_evly = reactive_use_evly,
      hyp_tx_frequency = reactive_hyp_tx_frequency,
      hyp_include_riluzole = reactive_hyp_include_riluzole,
      placeholder_tx_initiation_stages = reactive_placeholder_tx_initiation_stages,
      placeholder_tx_frequency = reactive_placeholder_tx_frequency,
      placeholder_include_riluzole = reactive_placeholder_include_riluzole,
      placeholder_delay_hr_rr = reactive_placeholder_delay_hr_rr,

      # Discontinuation Probability Reactives
      tx_disc_probability = reactive_tx_disc_probability,
      control_disc_probability = reactive_control_disc_probability,
      placeholder_disc_probability = reactive_placeholder_disc_probability,
      Edarvone_disc_probability = reactive_Edarvone_disc_probability,
      placeholder_iv_use = reactive_placeholder_iv_use,

      # Sensitivity Analysis Inclusion Flags
      # Hypothetical Treatment
      include_hr_tx_progression = reactive_include_hr_tx_progression,
      include_hr_tx_4a_4b = reactive_include_hr_tx_4a_4b,
      include_hr_tx_death = reactive_include_hr_tx_death,
      include_rr_tx_progression = reactive_include_rr_tx_progression,
      include_rr_tx_death = reactive_include_rr_tx_death,
      include_tx_benefit_tx = reactive_include_tx_benefit_tx,
      include_p_disc_tx = reactive_include_p_disc_tx,
      # Placeholder
      include_hr_placeholder_progression = reactive_include_hr_placeholder_progression,
      include_hr_placeholder_4a_4b = reactive_include_hr_placeholder_4a_4b,
      include_hr_placeholder_death = reactive_include_hr_placeholder_death,
      include_rr_placeholder_progression = reactive_include_rr_placeholder_progression,
      include_rr_placeholder_death = reactive_include_rr_placeholder_death,
      include_tx_benefit_placeholder = reactive_include_tx_benefit_placeholder,
      include_p_disc_placeholder = reactive_include_p_disc_placeholder,
      # Edarvone
      include_hr_edarv_progression = reactive_include_hr_edarv_progression,
      include_hr_edarv_4a_4b = reactive_include_hr_edarv_4a_4b,
      include_hr_edarv_death = reactive_include_hr_edarv_death,
      include_rr_edarv_death = reactive_include_rr_edarv_death,
      include_tx_benefit_edarv = reactive_include_tx_benefit_edarv,
      include_p_disc_edarv = reactive_include_p_disc_edarv,
      # Control
      include_hr_control_progression = reactive_include_hr_control_progression,
      include_hr_control_4a_4b = reactive_include_hr_control_4a_4b,
      include_hr_control_death = reactive_include_hr_control_death,
      include_rr_control_progression = reactive_include_rr_control_progression,
      include_rr_control_death = reactive_include_rr_control_death,
      include_tx_benefit_control = reactive_include_tx_benefit_control,
      include_p_disc_control = reactive_include_p_disc_control,
      # Transition Probabilities - Individual Transitions
      # K1 transitions
      include_tp_K1_K1 = reactive_include_tp_K1_K1,
      include_tp_K1_K2 = reactive_include_tp_K1_K2,
      include_tp_K1_K3 = reactive_include_tp_K1_K3,
      include_tp_K1_K4a = reactive_include_tp_K1_K4a,
      include_tp_K1_K4b = reactive_include_tp_K1_K4b,
      include_tp_K1_D = reactive_include_tp_K1_D,
      # K2 transitions
      include_tp_K2_K2 = reactive_include_tp_K2_K2,
      include_tp_K2_K3 = reactive_include_tp_K2_K3,
      include_tp_K2_K4a = reactive_include_tp_K2_K4a,
      include_tp_K2_K4b = reactive_include_tp_K2_K4b,
      include_tp_K2_D = reactive_include_tp_K2_D,
      # K3 transitions
      include_tp_K3_K3 = reactive_include_tp_K3_K3,
      include_tp_K3_K4a = reactive_include_tp_K3_K4a,
      include_tp_K3_K4b = reactive_include_tp_K3_K4b,
      include_tp_K3_D = reactive_include_tp_K3_D,
      # K4a transitions
      include_tp_K4a_K4a = reactive_include_tp_K4a_K4a,
      include_tp_K4a_K4b = reactive_include_tp_K4a_K4b,
      include_tp_K4a_D = reactive_include_tp_K4a_D,
      # K4b transitions
      include_tp_K4b_K4b = reactive_include_tp_K4b_K4b,
      include_tp_K4b_D = reactive_include_tp_K4b_D
    ))
  })
}