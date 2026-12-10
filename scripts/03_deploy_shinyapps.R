# ==============================================================================
# scripts/03_deploy_shinyapps.R
# Deploys the Oregon School Enrollment Explorer Shiny Dashboard to shinyapps.io
# using a lean bundle (only app.R, R/dashboard_helpers.R, and data/processed/).
#
# One-time setup (if no shinyapps.io account is registered yet):
#   1. Go to https://www.shinyapps.io/admin/#/tokens
#   2. Click "Show" -> "Show Secret" -> "Copy to clipboard"
#   3. Run that rsconnect::setAccountInfo(name=..., token=..., secret=...) command
#      once in your R console (it saves securely to your local Windows AppData).
#
# Usage from project root:
#   Rscript scripts/03_deploy_shinyapps.R
# ==============================================================================

library(rsconnect)

accts <- rsconnect::accounts(server = "shinyapps.io")
if (nrow(accts) == 0) {
  stop(
    "No shinyapps.io account is registered locally yet.\n",
    "Go to https://www.shinyapps.io/admin/#/tokens and run\n",
    "rsconnect::setAccountInfo(name='...', token='...', secret='...') in R once,\n",
    "then re-run Rscript scripts/03_deploy_shinyapps.R."
  )
}

target_account <- accts$name[1]
app_name       <- Sys.getenv("SHINYAPPS_APP_NAME", unset = "oregon-school-enrollment")

deploy_files <- c(
  "app.R",
  "R/dashboard_helpers.R",
  "data/processed/ode_school_enrollment_panel.rds",
  "data/processed/ode_school_enrollment_panel.csv",
  "data/processed/ode_school_enrollment_by_grade.csv",
  "data/processed/ode_school_enrollment_by_race.csv"
)

missing <- deploy_files[!file.exists(deploy_files)]
if (length(missing) > 0) {
  stop("Missing required deployment files:\n", paste(missing, collapse = "\n"))
}

message(sprintf("Deploying '%s' to shinyapps.io account '%s'...",
                app_name, target_account))

rsconnect::deployApp(
  appDir       = ".",
  appFiles     = deploy_files,
  appName      = app_name,
  appTitle     = "Oregon School Enrollment Explorer (2016-2026)",
  account      = target_account,
  server       = "shinyapps.io",
  forceUpdate  = TRUE,
  launch.browser = FALSE
)

message(sprintf("\nDeployment complete! Live URL:\n  https://%s.shinyapps.io/%s/",
                target_account, app_name))
