# ---- Home Page Module ----
home_page_ui <- function(id) {
  ns <- NS(id)
  tabItem(
    tabName = "home",
    fluidRow(
      box(
        title = "Welcome", width = 12, solidHeader = TRUE, status = "primary",
        h1("Welcome to the Shiny Web App"),
        p("This is the home page. Use the sidebar to navigate between sections."), 
        h2("To Do List"), 
        h3("Double check the cost and utility outputs reflect the base excel"),
        p("Output of cost for all disease stages -- Seperate by drug cost, transitional cost, and recurring costs. "),
        p("Input cost-effectiveness threshold"), 
        h3("Current Problems"), 
        p("Next drug; Optimistic break through; Break through; Cure\n Start with a different proportion mix of medications\n Extended dominance plot
Threshold -- Should be going backward to where it should be \n Do patients have to take hydroxyurea after receeiving their sickle celll medication")
      ) 
      
    )
  )
}

home_page_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Server logic for home page (if any)
  })
}
