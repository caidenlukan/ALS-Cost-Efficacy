# ---- Page 2 Module ----

# -----------------------
page2_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "page2",
    fluidRow(##############COST INPUTS########################
      box(
        title = "Cost Inputs", width = 12, solidHeader = TRUE, status = "info",
        DTOutput(ns("input_costs"))
      )
    ), ##End here
    fluidRow(##############UTILITY INPUTS########################
      box(
        title = "Utility Inputs", width = 12, solidHeader = TRUE, status = "info",
        DTOutput(ns("input_utility"))
      )
    ) ##End here
  )
}


page2_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ##############COST INPUTS########################
    # ---- Load data ----
    cost_input_data <- read.csv("ModelInputs/cost_inputs.csv" ,header = TRUE)
    # Initialize Live column
    cost_input_data$Live <- ifelse(
      is.na(cost_input_data$User.Input) | cost_input_data$User.Input == "",
      cost_input_data$Default.cost,
      cost_input_data$User.Input
    )
    # ---- Reactive data ----
    reactive_cost_data <- reactiveVal(cost_input_data)
    # ---- Render editable table ----
    output$input_costs <- DT::renderDT({
      df <- reactive_cost_data()
      # Update 'live' column: if user_input is NA or blank, use default
      df$Live <- ifelse(
        is.na(df$User.Input) | df$Default.cost == "",
        df$Default.cost,
        df$User.Input
      )
      DT::datatable(
        df,
        editable = TRUE,
        options = list(pageLength = 10, autoWidth = TRUE)
      )
    })
    # ---- Handle cell edits ----
    observeEvent(input$input_costs_cell_edit, {
      info <- input$input_costs_cell_edit
      df <- reactive_cost_data()
      
      # Update the edited cell
      df[info$row, info$col] <- as.numeric(info$value)
      
      # Recompute live column after every edit
      df$Live <- ifelse(
        is.na(df$User.Input) | df$User.Input == ""|!is.numeric(df$User.Input),
        df$Default.cost,
        df$User.Input
      )
      reactive_cost_data(df)
    })
    
    
    ##############UTILITY INPUTS########################
    # ---- Load data ----
    utility_input_data <- read.csv("ModelInputs/utility_inputs.csv" ,header = TRUE)
    # Initialize Live column
    utility_input_data$Live <- ifelse(
      is.na(utility_input_data$User.Input) | utility_input_data$User.Input == "",
      utility_input_data$Default.utility,
      utility_input_data$User.Input
    )
    # ---- Reactive data ----
    reactive_utility_data <- reactiveVal(utility_input_data)
    # ---- Render editable table ----
    output$input_utility <- DT::renderDT({
      df <- reactive_utility_data()
      # Update 'live' column: if user_input is NA or blank, use default
      df$Live <- ifelse(
        is.na(df$User.Input) | df$Default.utility == "",
        df$Default.utility,
        df$User.Input
      )
      DT::datatable(
        df,
        editable = TRUE,
        options = list(pageLength = 10, autoWidth = TRUE)
      )
    })
    # ---- Handle cell edits ----
    observeEvent(input$input_utility_cell_edit, {
      info <- input$input_utility_cell_edit
      df <- reactive_utility_data()
      
      # Update the edited cell
      df[info$row, info$col] <- as.numeric(info$value)
      
      # Recompute live column after every edit
      df$Live <- ifelse(
        is.na(df$User.Input) | df$User.Input == ""|!is.numeric(df$User.Input),
        df$Default.utility,
        df$User.Input
      )
      reactive_utility_data(df)
    })
    # ---- RETURN reactive values so other modules can use them ----
    return(list(
      cost_data = reactive_cost_data,
      utility_data = reactive_utility_data
    ))

    
    
  })
}

