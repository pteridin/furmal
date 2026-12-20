function() {
  show <- getOption("furmal.review_show", "all")
  if (!is.character(show) || !show[[1]] %in% c("all", "todo", "verified")) {
    show <- "all"
  }
  show[[1]]
}
