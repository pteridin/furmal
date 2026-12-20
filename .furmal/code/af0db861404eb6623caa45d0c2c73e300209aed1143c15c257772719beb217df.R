function(path, snapshot = NULL, verbose_level = "plain") {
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
