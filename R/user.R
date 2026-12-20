# Who is running furmal, and who wrote a function (from git blame).

git_available <- function() {
  nzchar(Sys.which("git"))
}

# Runs git in `path`; returns stdout lines, or NULL on any failure.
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

# Author of most of the lines `line`..`end_line` of `file` (relative to
# `path`), or NA when git blame is not available for it. Uncommitted lines
# count as the current user.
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
