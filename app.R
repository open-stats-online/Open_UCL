# OPEN UCL 10.00 Version "Major Tom" #############################################################
# app.R
#
# This file is now the "assembly" file. It:
#   1. Sets the app theme ({bslib})
#   2. Lays out the page (side menu + one page per tab, each tab's UI
#      coming from its own module file in R directory)
#   3. Wires up each tab's server logic (one module call per tab)
#
# TO ADD A NEW TAB:
#   1. Copy R/mod_placeholder01.R to R/mod_yourtab.R
#      and rename the two functions inside it, e.g.
#      mod_yourtab_ui() / mod_yourtab_server()
#   2. Add a menu_item(...) and a menu_page(...) for it in `ui` below,
#      the page calling mod_yourtab_ui()
#   3. Add a mod_yourtab_server("yourtab") call in the `server` function
#      below
# That should be all you need to do.

# global.R (packages and shared helpers) is loaded here, into the global
# environment so the PDF reports can use its helpers too.
# The files in the R folder (one per tab) are loaded automatically by Shiny
# before this file runs, so they are not source()d here (V10.00: they were
# being loaded twice).
source("global.R")


# THEME ##################################################################
# Theming is done with {bslib} (Bootstrap 5). This replaced {dashboardthemes}
# ("poor_mans_flatly"), which is no longer maintained, in V8.12.
# The app uses the Bootswatch "spacelab" preset.
# To try another look, change preset (e.g. "flatly", "cosmo", "lumen",
# "sandstone", "yeti") or add colours, e.g. bs_theme(preset = "spacelab", primary = "#2C3E50").
# bslib::bs_theme_preview(app_theme) opens a live theme editor.

app_theme <- bs_theme(
  version = 5,
  preset = "spacelab",
  font_scale = 0.8   # 1 = default; try 0.85, 0.9, 1.1
)


# LAYOUT #################################################################
# page_sidebar() replaces shinydashboard's dashboardPage():
#   - the left sidebar (collapsible) holds the tab menu (menu_item(), one per
#     tab, was menuItem) and the license block (sidebar_license_html, in global.R)
#   - the body holds one menu_page() per tab (was tabItem)
# Each tab's content is supplied by that tab's module UI function defined in
# the R folder. Each module is given a unique id ("basicstats", "trenda" etc ...).
#
# TO ADD A NEW TAB: add a menu_item(...) to the sidebar AND a menu_page(...)
# to the body with the same tab name, calling mod_yourtab_ui(), plus a
# mod_yourtab_server("yourtab") call in the `server` function.

# Side menu helpers. These are plain Bootstrap 5 tabs: clicking a menu_item
# shows the menu_page with the same tab name. selected = TRUE marks the tab
# shown when the app opens (use it on one item and its matching page).
menu_item <- function(label, tab, icon = NULL, selected = FALSE) {
  tags$li(
    class = "nav-item",
    tags$a(
      class = paste("nav-link", if (selected) "active"),
      href = paste0("#menu-", tab),
      `data-bs-toggle` = "tab",
      role = "tab",
      icon, label
    )
  )
}
menu_page <- function(tab, ..., selected = FALSE) {
  div(
    class = paste("tab-pane", if (selected) "active"),
    id = paste0("menu-", tab),
    role = "tabpanel",
    ...
  )
}

# Header bar style. var(--bs-primary) is the theme's main colour (spacelab's
# dark blue); use any other colour code instead if wanted, e.g. #18BC9C.
header_css <- "
  .open-ucl-header {
    background-color: var(--bs-primary);
    color: #fff;
    font-size: 1.25rem;
    padding: 10px 15px;
    width: 100%;
  }
  .navbar:has(.open-ucl-header),
  .navbar:has(.open-ucl-header) > .container-fluid {
    padding: 0;
    background-color: var(--bs-primary) !important;
    border: none !important;
    box-shadow: none !important;
  }
  .navbar:has(.open-ucl-header) .navbar-brand { margin: 0; padding: 0; width: 100%; }
  .bslib-page-title,
  .bslib-page-title.navbar,
  .navbar:has(.open-ucl-header) {
    background-color: var(--bs-primary) !important;
    background-image: none !important;
    border: 0 !important;
    padding: 0 !important;
    margin: 0 !important;
  }
"

ui <- page_sidebar(
  # Header bar with logo and version. Its colour is set by header_css below.
  title = div(
    class = "open-ucl-header",
    tags$img(src = "Open ucl LOGO.png", height = "30px", style = "margin-right: 8px;"),
    tags$b("Open UCL"),
    tags$span("V10.00", style = "margin-left: 8px; font-size: 0.9rem; opacity: 0.85;")
  ),
  window_title = "OpenUCL",
  theme = app_theme,
  fillable = FALSE, # tabs scroll normally (plots have fixed heights)
  tags$head(
    tags$link(rel = "icon", type = "image/png", href = "OSO.png"), # browser tab icon (www/OSO.png)
    tags$style(header_css)
  ),
  sidebar = sidebar(
    width = 300,
    open = "desktop", # open on wide screens, collapsible; closed on phones
    tags$ul(
      class = "nav nav-pills flex-column",
      role = "tablist",
      menu_item("Introduction", "introduction", icon("house"), selected = TRUE),
      menu_item("Basic Stats and UCL", "basicstats", icon("code")),
      menu_item("Trend Analysis", "trenda", icon("chart-line")),
      menu_item("Placeholder01", "Placeholder01", icon("ghost")),
      menu_item("Placeholder02", "Placeholder02", icon("dumpster-fire"))
    ),
    sidebar_license_html
  ),
  div(
    class = "tab-content",
    menu_page("introduction", mod_introduction_ui("introduction"), selected = TRUE),
    menu_page("basicstats", mod_basicstats_ui("basicstats")),
    menu_page("trenda", mod_trenda_ui("trenda")),
    menu_page("Placeholder01", mod_placeholder01_ui("Placeholder01")),
    menu_page("Placeholder02", mod_placeholder02_ui("Placeholder02"))
  )
)
# Other icons to use poo, ghost, gear, snowflake, dumpster-fire, sun, poo-storm, user-secret.
# Others at https://fontawesome.com/search?q=Home&ip=classic&ic=free-collection


# SHINY SERVER ###########################################################

server <- function(input, output, session) {
  mod_introduction_server("introduction")
  mod_basicstats_server("basicstats")
  mod_trenda_server("trenda")
  mod_placeholder01_server("Placeholder01")
  mod_placeholder02_server("Placeholder02")
}

shinyApp(ui = ui, server = server)
