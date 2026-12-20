function(fns, n) {
  s <- summarise_functions(fns)
  status <- "{s$verified}/{s$functions} function{?s} verified"
  if (n$written) {
    cli::cli_inform(c("v" = paste0("Snapshot {n$n} written: ", status, ".")))
  } else {
    cli::cli_inform(c(
      "i" = paste0("No changes since snapshot {n$n}: ", status, ".")
    ))
  }
  todo <- fns[!fns$verified, , drop = FALSE]
  if (nrow(todo) > 0) {
    shown <- utils::head(todo, 20)
    items <- paste0("{.fn ", shown$name, "} ({.file ", shown$file, "})")
    items <- vapply(
      seq_along(items),
      \(i) cli::format_inline(items[[i]]),
      character(1)
    )
    names(items) <- rep("*", length(items))
    more <- nrow(todo) - nrow(shown)
    cli::cli_inform(c(
      "Unverified:",
      items,
      if (more > 0) c(" " = paste0("... and ", more, " more."))
    ))
  }
}
