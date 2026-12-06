# -----------------------------------------------------------------------------
# Stability App - single entry point.
# Loads shared setup (libraries, dependency bootstrap, helper modules), then the
# UI and server objects, and assembles the Shiny application. Used by Domino
# (app.sh -> runApp) and by RStudio's "Run App".
# -----------------------------------------------------------------------------
source("global.R")
ui     <- source("ui.R",     local = TRUE)$value
server <- source("server.R", local = TRUE)$value
shinyApp(ui, server)
