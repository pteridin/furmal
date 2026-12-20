function(url) {
  sys <- Sys.info()[["sysname"]]
  if (sys == "Darwin") {
    system2("open", shQuote(url), wait = FALSE)
  } else if (.Platform$OS.type == "windows") {
    utils::browseURL(url, browser = NULL)
  } else {
    utils::browseURL(url, browser = Sys.getenv("R_BROWSER", "xdg-open"))
  }
}
