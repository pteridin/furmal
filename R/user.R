# Who is running furmal, and who wrote a function (from git blame).

#' Is git installed?
#'
#' @returns `TRUE` or `FALSE`.
#' @noRd
git_available <- function() {
  nzchar(Sys.which("git"))
}

#' Run git in a folder
#'
#' @param path Folder to run git in.
#' @param args Arguments to git.
#' @returns The lines git printed, or `NULL` on any failure.
#' @noRd
git_lines <- function(path, args) {
  if (!git_available()) {
    return(NULL)
  }
  out <- tryCatch(
    suppressWarnings(system2(
      "git",
      c("-C", shQuote(path), args),
      stdout = TRUE,
      stderr = FALSE
    )),
    error = function(e) NULL
  )
  status <- attr(out, "status")
  if (is.null(out) || (!is.null(status) && status != 0)) {
    return(NULL)
  }
  out
}

#' Name of the current user
#'
#' @param path Path to the project root.
#' @returns Option `furmal.user`, else git `user.name`, else the system user.
#' @noRd
current_user <- function(path) {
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

#' Author of most lines of a function, from git blame
#'
#' Uncommitted lines count as the current user.
#'
#' @param path Path to the project root.
#' @param file File relative to `path`.
#' @param line,end_line Line range of the function.
#' @returns The author's name, or `NA` when git blame is not available for it.
#' @noRd
blame_author <- function(path, file, line, end_line) {
  out <- git_lines(
    path,
    c(
      "blame",
      "--line-porcelain",
      "-L",
      paste0(line, ",", end_line),
      "--",
      shQuote(file)
    )
  )
  authors <- sub("^author ", "", grep("^author ", out, value = TRUE))
  if (length(authors) == 0) {
    return(NA_character_)
  }
  authors[authors == "Not Committed Yet"] <- current_user(path)
  counts <- table(factor(authors, levels = unique(authors)))
  names(counts)[which.max(counts)]
}
