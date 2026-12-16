# NSW DPIRD reef fish dashboard

Shiny dashboard of NSW subtidal reef fish monitoring for the NSW Department of
Primary Industries and Regional Development: stereo-BRUVs (NSW Statewide BRUV
program) and dive transects (Reef Life Survey and ATRC).

- App: `ui.R`, `server.R`, `global.R`, `R/`, `www/`
- App data: `app_data/`, made by the scripts in `dev/01_Download and format data for app/`
- Deploy: `scripts/deploy.R` (shinyapps.io, NSW-DPIRD-Dashboard)
- Nightly update (`scripts/update_ga_data.R` and the GitHub workflow): templates, not in use yet
