# app.R: entry point for hosting Cherry Picker Stats (shinyapps.io, Posit
# Connect) in upload mode: the Outliers, Imputation and Statistics tabs.
# Each hosted app needs its own folder, so this one lives apart from the
# Cherry Picker's app.R at the top of the package.
library(cherryPicker)

# arrow is optional for the package but needed to read Parquet uploads.
# Naming it here makes rsconnect install it with the deployment.
if (FALSE) library(arrow)

cherryPicker::run_app(c("outliers", "impute", "stats"))

# rsconnect::deployApp(
#   appDir = "deploy/cherry_picker_stats",
#   appName = "cherry_picker_stats",
#   account = "<your account>"
# )