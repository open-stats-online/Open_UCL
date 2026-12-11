# OPEN UCL ##############################################################
# R/placeholder01.R
#
# "Placeholder only - no functionality

# UI ----------------------------------------------------------------------
mod_placeholder02_ui <- function(id) {
  ns <- NS(id)
  # navset_card_tab() (bslib) replaces shinydashboard fluidRow(tabBox(...))
  navset_card_tab(
    id = ns("tabset_placeholder02"),
    nav_panel("Placeholder02", "Feature to be added"),
    nav_panel("Instructions and Help", "No instructions yet")
  )
}


# SERVER --------------------------------------------------------------------
mod_placeholder02_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing to do yet - no functionality implemented for this tab.
  })
}
