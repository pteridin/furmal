# Creates a temporary project with the given files and returns its path.
# `files` is a named list: `"R/a.R" = c("line 1", "line 2")`. An `R/` folder
# is always created. With `git = TRUE` the project is a git repository with
# one commit by "Test Author".
local_project <- function(files = list(), git = FALSE, env = parent.frame()) {
  path <- withr::local_tempdir(.local_envir = env)
  path <- normalizePath(path, winslash = "/")
  dir.create(file.path(path, "R"), showWarnings = FALSE)
  for (name in names(files)) {
    target <- file.path(path, name)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], target)
  }
  if (git) {
    git_run <- function(...) {
      system2("git", c("-C", path, ...), stdout = FALSE, stderr = FALSE)
    }
    git_run("init", "-q")
    git_run("config", "user.name", shQuote("Test Author"))
    git_run("config", "user.email", "test@example.com")
    git_run("config", "commit.gpgsign", "false")
    git_run("add", "-A")
    git_run("commit", "-q", "-m", "init")
  }
  path
}

# find_functions() plus the status columns, as if recorded for the first time.
fixture_state <- function(path, implementer = "Claude") {
  fns <- find_functions(path)
  fns$implementer <- rep(implementer, nrow(fns))
  fns$verified <- rep(FALSE, nrow(fns))
  fns$verified_by <- rep(NA_character_, nrow(fns))
  fns$verified_at <- rep(NA_character_, nrow(fns))
  fns
}

# Replaces a temp project path in snapshot output.
scrub_path <- function(path) {
  \(x) gsub(path, "<project>", x, fixed = TRUE)
}
