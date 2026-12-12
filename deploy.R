# Deploy the Session 4 app to shinyapps.io so anyone can open it with a link.
# Put this file and app.R in the same folder, open RStudio there, and run the lines below.

# 1. Packages (once per computer)
install.packages(c("shiny", "shinydashboard", "survival", "ggplot2", "rsconnect"))

# 2. Connect RStudio to your shinyapps.io account (once per computer).
#    Sign in at https://www.shinyapps.io, open Account > Tokens > Show > Copy to clipboard,
#    and paste that line here in place of the one below, then run it.
# rsconnect::setAccountInfo(name = "atanubayesian", token = "PASTE-TOKEN", secret = "PASTE-SECRET")

# 3. Publish (run again after any change to app.R; the link stays the same)
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) setwd(dirname(rstudioapi::getSourceEditorContext()$path))   # the folder holding app.R
rsconnect::deployApp(
  appDir      = ".",
  appFiles    = "app.R",
  appName     = "session4-effect-measures",
  appTitle    = "Session 4 - Effect measures and confidence intervals",
  account     = "atanubayesian",
  forceUpdate = TRUE
)

# The app will be at https://atanubayesian.shinyapps.io/session4-effect-measures/
# Pages can be opened directly with ?tab=, for example ?tab=nnt, ?tab=hr or ?tab=data.
# shinyapps.io apps are public by default: on the app's page in the dashboard,
# Users > Authentication should read "Public" so anyone with the link can open it.
