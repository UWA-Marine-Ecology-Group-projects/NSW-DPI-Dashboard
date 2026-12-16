#!/usr/bin/env Rscript
#################################################################
# TEMPLATE: not in use yet
#
# Nightly data update, run by .github/workflows/ga-refresh-commit-deploy.yml.
# Waiting to move to the new version of GlobalArchive before this is set up.
#
# When it is, this script should:
#   1. Download the BRUV data from GlobalArchive, reading the API token from
#      Sys.getenv("API_USER_TOKEN") (no interactive prompts in GitHub Actions)
#   2. Run dev/01_Download and format data for app/02_Create Metrics.R
#   3. Run dev/01_Download and format data for app/RLS/02_create_rls_metrics.R
#      (once the RLS data download is scripted)
#   4. Write state/last_successful_update.rds
# The workflow then commits app_data/ and state/ and deploys if they changed.
#################################################################
options(error = function() { traceback(2); quit(status = 1) })

stop("scripts/update_ga_data.R is a template and is not set up yet.")

dir.create("state", recursive = TRUE, showWarnings = FALSE)

if (Sys.getenv("API_USER_TOKEN") == "") stop("API_USER_TOKEN is missing")

# 1) Download the BRUV data from GlobalArchive
# source("dev/01_Download and format data for app/<new download script>.R")

# 2) and 3) Make the app data
# source("dev/01_Download and format data for app/02_Create Metrics.R")
# source("dev/01_Download and format data for app/RLS/02_create_rls_metrics.R")

# 4) Marker of the last successful run
saveRDS(Sys.time(), file = "state/last_successful_update.rds")
message("Update pipeline complete.")
