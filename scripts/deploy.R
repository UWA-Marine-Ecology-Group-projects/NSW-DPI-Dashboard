#!/usr/bin/env Rscript
# Deploy the NSW DPIRD reef fish dashboard to shinyapps.io
# (https://marine-ecology.shinyapps.io/NSW-DPIRD-Dashboard/)
#
# Run from the project folder. Account details come from environment
# variables (set as GitHub secrets for the workflow, or in .Renviron locally).
options(error = function() { traceback(2); quit(status = 1) })

if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")

rsconnect::setAccountInfo(
  name   = Sys.getenv("SHINYAPPS_ACCOUNT"),
  token  = Sys.getenv("SHINYAPPS_TOKEN"),
  secret = Sys.getenv("SHINYAPPS_SECRET"),
  server = "shinyapps.io"
)

rsconnect::deployApp(
  appDir = ".",
  appName = "NSW-DPIRD-Dashboard",
  forceUpdate = TRUE
)
