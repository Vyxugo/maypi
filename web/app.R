# The application of maypi inside a web page. build.R writes the packages here.
#packages#
lib <- file.path(tempdir(), "lib"); dir.create(lib, showWarnings = FALSE)
if (!dir.exists(file.path(lib, "maypi"))) {
  untar("maypi.tgz", exdir = lib, tar = "internal")
  file.append(file.path(lib, "maypi", "app", "www", "editor.js"), "page.js")
}
.libPaths(c(lib, .libPaths()))
source("web.R")
web$letters("fonts")
app <- shiny::shinyAppDir(file.path(lib, "maypi", "app"))
# What the first map needs is opened later, when the first page is already on the screen.
app$serverFuncSource <- local({
  first <- app$serverFuncSource
  function() {
    server <- first()
    function(input, output, session) {
      server(input, output, session)
      session$onFlushed(function() shiny:::timerCallbacks$schedule(1500, function() for (p in c("sf", "rnaturalearthdata", "ragg", "magick")) loadNamespace(p)))
    }
  }
})
app
