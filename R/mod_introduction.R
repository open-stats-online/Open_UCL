# OPEN UCL ##############################################################
# R/mod_introduction.R
#
# "Introduction" tab. Purely informational


# UI ----------------------------------------------------------------------
mod_introduction_ui <- function(id) {
  ns <- NS(id)
  card(
    card_body(includeMarkdown("Introduction.md"))
  )
}


# SERVER --------------------------------------------------------------------
mod_introduction_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing to do - this tab has no inputs or outputs.
  })
}
