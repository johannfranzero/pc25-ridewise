# Starts the dashboard for the video recording without the login screen.
# The login itself is recorded on the real app (port 4321); this copy only
# replaces the sign-in step so the walkthrough can run unattended. Local use only.
source("renv/activate.R")
secure_app    <- function(ui, ...) ui
secure_server <- function(...) shiny::reactiveValues(user = "demo", name = "Demo session",
                                                     role = "Video recording (sign-in shown separately)")
shiny::runApp("dashboard", port = 4323, launch.browser = FALSE)
