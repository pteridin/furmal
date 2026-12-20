function(app, launch, port) {
  shiny::runApp(app, launch.browser = launch, port = port, quiet = TRUE) # nocov
}
