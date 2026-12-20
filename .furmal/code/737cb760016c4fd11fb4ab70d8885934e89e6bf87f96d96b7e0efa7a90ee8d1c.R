function(path, by) {
  shiny::shinyApp(ui = review_ui(path, by), server = review_server(path, by))
}
