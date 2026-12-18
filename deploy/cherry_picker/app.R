# app.R: entry point for hosted deployments (shinyapps.io, Posit Connect).
# Starts the Cherry Picker (Picker, Imputation and Statistics tabs) in upload
# mode. Cherry Picker Stats has its own entry point: deploy/cherry_picker_stats.
# Deploy from this folder: rsconnect::deployApp("deploy/cherry_picker")
library(cherryPicker)

# arrow is optional for the package but needed to read Parquet uploads.
# Naming it here makes rsconnect install it with the deployment.
if (FALSE) library(arrow)

cherryPicker::run_app()

# rsconnect::deployApp(
#   appDir = "C:/Users/mbirch/Documents/cherryPicker_support/",          # current folder
#   appName = "cherry_picker",   # choose a name
#   account = "mattbirch"
# )
