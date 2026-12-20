function(
  path = here::here(),
  by = current_user(path),
  launch_browser = TRUE,
  port = NULL
) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    cli::cli_abort(c(
      "The {.pkg shiny} package is required for the review wizard.",
      "i" = "Install it with {.code install.packages(\"shiny\")}."
    ))
  }
  path <- check_project(path)
  check_string(by)
  if (!is.logical(launch_browser) || length(launch_browser) != 1) {
    cli::cli_abort("{.arg launch_browser} must be TRUE or FALSE.")
  }

  launch <- if (isTRUE(launch_browser)) {
    function(url) {
      cli::cli_inform(c("i" = "furmal review running at {.url {url}}"))
      open_external(url)
    }
  } else {
    function(url) {
      cli::cli_inform(c("i" = "furmal review running at {.url {url}}"))
    }
  }
  shiny::runApp(
    review_app(path, by),
    launch.browser = launch,
    port = port,
    quiet = TRUE
  )
  invisible()
}
