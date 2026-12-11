# OPEN UCL ##############################################################
# R/placeholder01.R
#
# "Placeholder only - no functionality yet.

# UI ----------------------------------------------------------------------
mod_placeholder01_ui <- function(id) {
  ns <- NS(id)
  # navset_card_tab() (bslib) replaces shinydashboard fluidRow(tabBox(...))
  navset_card_tab(
    id = ns("tabset_placeholder01"),
    nav_panel("Placeholder01", "Feature to be added"),
    nav_panel("Instructions and Help", "No instructions")
  )
}


# SERVER --------------------------------------------------------------------
mod_placeholder01_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing to do yet - no functionality implemented for this tab.
  })
}
