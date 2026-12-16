# =============================================================================
# RideWise | dashboard/setup_credentials.R
#
# Creates the ENCRYPTED SQLite credentials database used by the dashboard
# login (shinymanager). No password is written in any code file: everything
# is read from environment variables, normally kept in the project's
# .Renviron file (which is git-ignored).
#
# 1. Copy .Renviron.example to .Renviron in the project folder.
# 2. Replace every "change-me" value with your own.
# 3. Restart R (so .Renviron is read), then run:
#       source("dashboard/setup_credentials.R")
#
# Output: dashboard/credentials.sqlite (git-ignored)
# =============================================================================

if (!requireNamespace("shinymanager", quietly = TRUE) ||
    !requireNamespace("here", quietly = TRUE)) {
  stop("Packages shinymanager and here are needed. Run renv::restore() first.", call. = FALSE)
}

# Read .Renviron again in case R was started somewhere else.
renviron <- here::here(".Renviron")
if (file.exists(renviron)) readRenviron(renviron)

get_env <- function(name, required = TRUE) {
  value <- Sys.getenv(name, unset = "")
  if (required && (value == "" || grepl("change-me", value, fixed = TRUE))) {
    stop("Environment variable ", name, " is not set (or still says 'change-me').\n",
         "Copy .Renviron.example to .Renviron, fill it in, restart R and run this script again.",
         call. = FALSE)
  }
  value
}

passphrase <- get_env("RIDEWISE_DB_PASSPHRASE")

# Two accounts: an administrator (operations analyst) and a read-only viewer.
credentials <- data.frame(
  user     = c(get_env("RIDEWISE_ADMIN_USER"),     get_env("RIDEWISE_VIEWER_USER")),
  password = c(get_env("RIDEWISE_ADMIN_PASSWORD"), get_env("RIDEWISE_VIEWER_PASSWORD")),
  name     = c(get_env("RIDEWISE_ADMIN_NAME"),     get_env("RIDEWISE_VIEWER_NAME")),
  role     = c("Operations analyst",               "Viewer"),
  admin    = c(TRUE, FALSE),
  stringsAsFactors = FALSE
)

db_path <- here::here("dashboard", "credentials.sqlite")
if (file.exists(db_path)) file.remove(db_path)

# shinymanager hashes the passwords and encrypts the whole database with the
# passphrase, so the .sqlite file is unreadable without it.
shinymanager::create_db(credentials_data = credentials,
                        sqlite_path = db_path,
                        passphrase = passphrase)

message("Credentials database created: dashboard/credentials.sqlite (",
        nrow(credentials), " users). Start the app with shiny::runApp(\"dashboard\").")
