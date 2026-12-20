function(path = here::here(), level = NULL) {
  path <- check_project(path)
  level <- level %||% read_config(path)$ci_level
  check_string(level)
  if (!level %in% ci_levels) {
    cli::cli_abort(
      "{.arg level} must be one of {.or {.val {ci_levels}}}, not {.val {level}}."
    )
  }

  fns <- build_state(path)
  s <- summarise_functions(fns)
  unverified <- fns$name[!fns$verified]
  self_only <- fns$name[
    fns$verified & (is.na(fns$verified_by) | fns$verified_by == fns$implementer)
  ]
  cli::cli_inform(c(
    "i" = paste0(
      "furmal ({level}): {s$verified}/{s$functions} function{?s} verified, ",
      "{s$four_eyes} under the four-eyes principle."
    )
  ))

  failures <- character()
  if (level %in% c("strict", "four-eyes") && length(unverified) > 0) {
    failures <- c(failures, "x" = "Unverified: {.fn {unverified}}.")
  }
  if (level == "four-eyes" && length(self_only) > 0) {
    failures <- c(
      failures,
      "x" = "Verified only by their implementer: {.fn {self_only}}."
    )
  }
  if (length(failures) > 0) {
    cli::cli_abort(c("furmal check failed at level {.val {level}}.", failures))
  }
  if (level != "report") {
    cli::cli_inform(c("v" = "furmal check passed at level {.val {level}}."))
  }
  invisible(TRUE)
}
