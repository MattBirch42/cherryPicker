# app.R: entry point for hosted deployments (shinyapps.io, Posit Connect).
# Starts the Cherry Picker in upload mode.
library(cherryPicker)

cherryPicker::run_app("picker")

# rsconnect::deployApp(
#   appDir = "C:/Users/mbirch/Documents/cherryPicker_support/",          # current folder
#   appName = "cherry_picker",   # choose a name
#   account = "mattbirch"
# )
