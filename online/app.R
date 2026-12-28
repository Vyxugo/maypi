# The application of maypi for Posit Connect Cloud.
# After a new version of maypi, install it from GitHub and write the list of
# packages again: rsconnect::writeManifest("online", appFiles = "app.R")
library(maypi)

maypi_cache(file.path(tempdir(), "maypi"))
shiny::shinyAppDir(system.file("app", package = "maypi"))
