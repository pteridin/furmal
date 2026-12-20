function(path) {
  user <- getOption("furmal.user")
  if (is.character(user) && length(user) == 1 && nzchar(user)) {
    return(user)
  }
  git_user <- git_lines(path, c("config", "user.name"))
  if (length(git_user) >= 1 && nzchar(git_user[[1]])) {
    return(git_user[[1]])
  }
  Sys.info()[["user"]]
}
