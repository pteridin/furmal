report_levels <- c("plain", "intermediate", "full")

#' Everything the report shows, as plain R data
#'
#' @param path Path to the project root.
#' @param snapshot Snapshot number, or `NULL` for the latest.
#' @param verbose_level `"plain"`, `"intermediate"` or `"full"`.
#' @returns A list with the project, snapshot, summary, functions and (by
#'   level) code.
#' @noRd
report_data <- function(path, snapshot = NULL, verbose_level = "plain") {
  numbers <- snapshot_numbers(path)
  if (length(numbers) == 0) {
    cli::cli_abort(
      c(
        "No snapshot found in {.path {furmal_dir(path)}}.",
        "i" = "Run {.run furmal::furmal()} first."
      ),
      call = NULL
    )
  }
  n <- snapshot %||% max(numbers)
  if (!n %in% numbers) {
    cli::cli_abort(
      "Snapshot {n} does not exist. Available: {numbers}.",
      call = NULL
    )
  }
  record <- snapshot_read(path, n)
  fns <- record$functions

  current <- find_functions(path)
  key <- \(x) sort(paste(x$name, x$file, x$hash))
  outdated <- !identical(key(current), key(fns))

  implementers <- sort(unique(stats::na.omit(fns$implementer)))
  reviewers <- sort(unique(stats::na.omit(fns$verified_by[fns$verified])))
  people <- data.frame(
    role = c(
      rep("Implementer", length(implementers)),
      rep("Reviewer", length(reviewers))
    ),
    name = c(implementers, reviewers)
  )

  data <- list(
    project = basename(path),
    snapshot = as.integer(n),
    created_at = record$created_at,
    verbose_level = verbose_level,
    summary = summarise_functions(fns),
    people = people,
    functions = NULL,
    code = NULL,
    history = NULL,
    outdated = outdated
  )
  if (verbose_level %in% c("intermediate", "full")) {
    data$functions <- fns
  }
  if (verbose_level == "full") {
    data$code <- stats::setNames(
      vapply(fns$hash, \(h) archive_read(path, h), character(1)),
      fns$hash
    )
    history <- snapshot_history(path)
    history <- history[
      history$snapshot <= n &
        (history$name %in% fns$name | history$hash %in% fns$hash),
      ,
      drop = FALSE
    ]
    history <- history[order(history$snapshot), , drop = FALSE]
    keep <- !duplicated(history[c(
      "name",
      "hash",
      "verified",
      "verified_by",
      "verified_at"
    )])
    history <- history[
      keep,
      c("name", "hash", "snapshot", "verified", "verified_by", "verified_at")
    ]
    rownames(history) <- NULL
    data$history <- history
  }
  data
}

#' Render a client report
#'
#' Renders a PDF report (Quarto with Typst) of a snapshot: which functions
#' exist, who implemented them and who verified them.
#'
#' * `"plain"`: project, date, snapshot, overall statement, implementers and
#'   reviewers.
#' * `"intermediate"`: adds a table with one row per function.
#' * `"full"`: adds, per function, its full hash, its source code and its
#'   approval history.
#'
#' Requires the quarto R package and the Quarto CLI (>= 1.4).
#'
#' @param path Path to the project root (the folder that contains `R/`).
#' @param verbose_level Level of detail: `"plain"`, `"intermediate"` or
#'   `"full"`.
#' @param output_file Path of the PDF to write. Defaults to
#'   `furmal-report-<snapshot>-<verbose_level>.pdf` in `path`.
#' @param snapshot Number of the snapshot to report on. Defaults to the
#'   latest.
#' @returns The path of the PDF, invisibly.
#' @export
#' @examples
#' \dontrun{
#' furmal_report(verbose_level = "intermediate")
#' }
furmal_report <- function(
  path = here::here(),
  verbose_level = c("plain", "intermediate", "full"),
  output_file = NULL,
  snapshot = NULL
) {
  path <- check_project(path)
  verbose_level <- verbose_level[[1]]
  check_string(verbose_level)
  if (!verbose_level %in% report_levels) {
    cli::cli_abort(
      "{.arg verbose_level} must be one of {.or {.val {report_levels}}}."
    )
  }
  check_string(output_file, allow_null = TRUE)
  if (!is.null(snapshot) && (!is.numeric(snapshot) || length(snapshot) != 1)) {
    cli::cli_abort("{.arg snapshot} must be a single snapshot number or NULL.")
  }
  check_quarto()

  data <- report_data(path, snapshot = snapshot, verbose_level = verbose_level)
  if (data$outdated) {
    cli::cli_warn(c(
      "The code differs from snapshot {data$snapshot}.",
      "i" = "Run {.run furmal::furmal()} to record the current state."
    ))
  }
  output_file <- output_file %||%
    file.path(
      path,
      paste0("furmal-report-", data$snapshot, "-", verbose_level, ".pdf")
    )

  dir <- tempfile("furmal-report-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  input <- file.path(dir, "report.qmd")
  write_utf8(report_qmd(data), input)
  render_typst(input)
  file.copy(file.path(dir, "report.pdf"), output_file, overwrite = TRUE)
  cli::cli_inform(c("v" = "Wrote {.file {output_file}}."))
  invisible(output_file)
}

#' Render a Quarto document to PDF with Typst
#'
#' A wrapper so tests can run `furmal_report()` without Quarto.
#'
#' @param input Path of the `.qmd` file; the PDF is written next to it.
#' @returns Nothing useful.
#' @noRd
render_typst <- function(input) {
  quarto::quarto_render(input, output_format = "typst", quiet = TRUE) # nocov
}

#' Fail unless the quarto package and Quarto CLI >= 1.4 are available
#'
#' @param call Calling environment, for error messages.
#' @returns Nothing.
#' @noRd
check_quarto <- function(call = parent.frame()) {
  if (!has_package("quarto")) {
    cli::cli_abort(
      c(
        "The {.pkg quarto} package is required to render reports.",
        "i" = "Install it with {.code install.packages(\"quarto\")}."
      ),
      call = call
    )
  }
  version <- tryCatch(quarto::quarto_version(), error = function(e) NULL)
  if (is.null(version) || version < "1.4") {
    cli::cli_abort(
      c(
        "The Quarto CLI (>= 1.4) is required to render reports.",
        "i" = "Install it from {.url https://quarto.org}."
      ),
      call = call
    )
  }
}

#' The report document
#'
#' @param data Result of `report_data()`.
#' @returns The shipped template `inst/report/report.qmd` filled with
#'   Markdown, as a string.
#' @noRd
report_qmd <- function(data) {
  template <- readLines(
    system.file("report", "report.qmd", package = "furmal"),
    encoding = "UTF-8"
  )
  template <- paste(template, collapse = "\n")
  fill <- list(
    project = yaml_escape(data$project),
    date = substr(data$created_at, 1, 10),
    toc = if (data$verbose_level == "full") "true" else "false",
    body = report_body(data)
  )
  for (key in names(fill)) {
    template <- gsub(
      paste0("{{", key, "}}"),
      fill[[key]],
      template,
      fixed = TRUE
    )
  }
  template
}

#' Escape double quotes for a YAML string
#'
#' @param x A string.
#' @returns `x`, escaped.
#' @noRd
yaml_escape <- function(x) {
  gsub("\"", "\\\\\"", x)
}

#' Escape Markdown special characters
#'
#' @param x A string.
#' @returns `x`, escaped.
#' @noRd
md_escape <- function(x) {
  gsub("([\\\\`*_\\[\\]#<>|$@])", "\\\\\\1", x, perl = TRUE)
}

#' Inline Markdown code that may contain backticks
#'
#' @param x A string.
#' @returns `x` in enough backticks.
#' @noRd
md_code <- function(x) {
  ticks <- strrep("`", max_backtick_run(x) + 1)
  pad <- if (grepl("`", x, fixed = TRUE)) " " else ""
  paste0(ticks, pad, x, pad, ticks)
}

#' A Typst string literal
#'
#' @param x A string.
#' @returns `x`, quoted and escaped.
#' @noRd
typst_string <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  paste0("\"", x, "\"")
}

#' A raw Typst table
#'
#' @param df A data.frame.
#' @param code Names of the columns shown in monospace.
#' @param widths A Typst column specification such as `"(auto, 1fr)"`, or
#'   `NULL` for all `auto`.
#' @returns Markdown lines with a raw Typst block.
#' @noRd
typst_table <- function(df, code = character(), widths = NULL) {
  widths <- widths %||%
    paste0("(", paste(rep("auto", ncol(df)), collapse = ", "), ")")
  cell <- function(x, col) {
    x <- as.character(x)
    if (col %in% code) {
      paste0("text(size: 8pt, raw(", typst_string(x), "))")
    } else {
      typst_string(x)
    }
  }
  titles <- vapply(names(df), \(n) paste0("strong(", typst_string(n), ")"), "")
  header <- paste0("table.header(", paste(titles, collapse = ", "), ")")
  rows <- vapply(
    seq_len(nrow(df)),
    function(i) {
      paste(
        vapply(names(df), \(col) cell(df[[col]][[i]], col), character(1)),
        collapse = ", "
      )
    },
    character(1)
  )
  c(
    "```{=typst}",
    "#table(",
    paste0("  columns: ", widths, ","),
    "  stroke: none,",
    "  inset: (x: 4pt, y: 3pt),",
    "  table.hline(),",
    paste0("  ", header, ","),
    "  table.hline(stroke: 0.5pt),",
    paste0("  ", rows, ","),
    "  table.hline(),",
    ")",
    "```",
    ""
  )
}

#' Replace missing values with a dash
#'
#' @param x A character vector.
#' @returns `x` with `NA` and `""` replaced by an en dash.
#' @noRd
or_dash <- function(x) {
  ifelse(is.na(x) | x == "", "\u2013", x)
}

#' The Markdown body of the report
#'
#' @param data Result of `report_data()`.
#' @returns Markdown as a string.
#' @noRd
report_body <- function(data) {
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

#' Longest run of backticks in a string
#'
#' @param x A string.
#' @returns An integer.
#' @noRd
max_backtick_run <- function(x) {
  runs <- regmatches(x, gregexpr("`+", x))[[1]]
  if (length(runs) == 0) 0L else max(nchar(runs))
}
