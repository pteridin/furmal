function(data) {
  s <- data$summary
  statement <- sprintf(
    "**%d of %d functions verified; %d under the four-eyes principle.**",
    s$verified,
    s$functions,
    s$four_eyes
  )
  out <- c(
    "# Summary",
    "",
    sprintf(
      "Project **%s**, snapshot %d, recorded %s.",
      md_escape(data$project),
      data$snapshot,
      sub("T", " ", sub("Z$", " UTC", data$created_at))
    ),
    "",
    statement,
    "",
    paste(
      "Every function in the project's `R/` folder is identified by a hash",
      "of its code. A verification applies to exactly that code: any change",
      "other than whitespace or comments requires a new verification.",
      "Under the four-eyes principle, the verifier is not the implementer."
    ),
    ""
  )
  if (data$outdated) {
    out <- c(
      out,
      paste(
        "*Note: the code has changed since this snapshot was recorded.",
        "This report describes the state at the time of the snapshot.*"
      ),
      ""
    )
  }
  out <- c(out, "# People", "")
  if (nrow(data$people) == 0) {
    out <- c(out, "No functions recorded.", "")
  } else {
    people <- data.frame(Role = data$people$role, Name = data$people$name)
    out <- c(out, typst_table(people))
  }

  fns <- data$functions
  if (!is.null(fns)) {
    out <- c(out, "# Functions", "")
    if (nrow(fns) == 0) {
      out <- c(out, "No functions recorded.", "")
    } else {
      table <- data.frame(
        Function = fns$name,
        File = fns$file,
        Hash = substr(fns$hash, 1, 8),
        Implementer = or_dash(fns$implementer),
        `Verified by` = or_dash(fns$verified_by),
        `Verified at` = or_dash(sub("T.*", "", fns$verified_at)),
        check.names = FALSE
      )
      out <- c(
        out,
        typst_table(
          table,
          code = c("Function", "File", "Hash"),
          widths = "(2fr, 1.4fr, auto, 1fr, 1fr, auto)"
        )
      )
    }
  }

  if (!is.null(data$code) && nrow(fns) > 0) {
    out <- c(out, "# Code and history", "")
    for (i in seq_len(nrow(fns))) {
      fn <- fns[i, ]
      code <- data$code[[fn$hash]]
      if (is.na(code)) {
        code <- "# (code not archived)"
      }
      fence <- strrep("`", max(3, max_backtick_run(code) + 1))
      hist <- data$history[
        data$history$name == fn$name | data$history$hash == fn$hash,
        ,
        drop = FALSE
      ]
      hist_table <- data.frame(
        Snapshot = hist$snapshot,
        Hash = substr(hist$hash, 1, 8),
        Status = ifelse(hist$verified, "verified", "unverified"),
        `Verified by` = or_dash(hist$verified_by),
        `Verified at` = or_dash(hist$verified_at),
        check.names = FALSE
      )
      out <- c(
        out,
        paste0("## ", md_escape(fn$name)),
        "",
        paste0("File ", md_code(fn$file), ", line ", fn$line, "."),
        "",
        paste0("Hash: ", md_code(fn$hash)),
        "",
        paste0(fence, "r"),
        code,
        fence,
        "",
        typst_table(hist_table, code = "Hash")
      )
    }
  }
  paste(out, collapse = "\n")
}
