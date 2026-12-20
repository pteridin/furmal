# Copies the example targets pipeline into a temporary folder and returns
# its path.
local_pipeline <- function(env = parent.frame()) {
  src <- system.file("examples", "pipeline", package = "furmal")
  path <- withr::local_tempdir(.local_envir = env)
  path <- normalizePath(path, winslash = "/")
  file.copy(list.files(src, full.names = TRUE), path, recursive = TRUE)
  path
}

skip_if_no_pipeline_tools <- function() {
  skip_if_not_installed("targets")
  skip_if_not_installed("tarchetypes")
  skip_if_not_installed("callr")
}
