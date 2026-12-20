# Numbered snapshots (.furmal/N.yaml) and the code archive (.furmal/code/).

status_cols <- c("implementer", "verified", "verified_by", "verified_at")
record_cols <- c("name", "file", "line", "hash", status_cols)

furmal_dir <- function(path) {
  file.path(path, ".furmal")
}

snapshot_path <- function(path, n) {
  file.path(furmal_dir(path), paste0(n, ".yaml"))
}

snapshot_numbers <- function(path) {
  files <- list.files(furmal_dir(path), pattern = "^[0-9]+\\.yaml$")
  sort(as.integer(sub("\\.yaml$", "", files)))
}

utc_now <- function(now = Sys.time()) {
  format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

summarise_functions <- function(fns) {
  verified <- fns$verified %in% TRUE
  four_eyes <- verified &
    !is.na(fns$verified_by) &
    fns$verified_by != fns$implementer
  list(
    functions = nrow(fns),
    verified = sum(verified),
    four_eyes = sum(four_eyes)
  )
}

snapshot_write <- function(path, fns, created_by, now = Sys.time()) {
  n <- max(c(snapshot_numbers(path), 0L)) + 1L
  dir.create(furmal_dir(path), showWarnings = FALSE)
  na_null <- \(x) if (is.na(x)) NULL else x
  functions <- lapply(seq_len(nrow(fns)), function(i) {
    list(
      name = fns$name[[i]],
      file = fns$file[[i]],
      line = as.integer(fns$line[[i]]),
      hash = fns$hash[[i]],
      implementer = na_null(fns$implementer[[i]]),
      verified = isTRUE(fns$verified[[i]]),
      verified_by = na_null(fns$verified_by[[i]]),
      verified_at = na_null(fns$verified_at[[i]])
    )
  })
  record <- list(
    furmal_version = as.character(utils::packageVersion("furmal")),
    hash_version = 1L,
    snapshot = n,
    created_at = utc_now(now),
    created_by = created_by,
    summary = summarise_functions(fns),
    functions = functions
  )
  yaml::write_yaml(
    record,
    snapshot_path(path, n),
    handlers = list(logical = yaml_logical)
  )
  n
}

# Writes TRUE/FALSE as `true`/`false` instead of yaml's default `yes`/`no`.
yaml_logical <- function(x) {
  out <- ifelse(x, "true", "false")
  class(out) <- "verbatim"
  out
}

snapshot_read <- function(path, n) {
  file <- snapshot_path(path, n)
  if (!file.exists(file)) {
    cli::cli_abort("Snapshot {.file {file}} does not exist.", call = NULL)
  }
  record <- yaml::read_yaml(file)
  record$functions <- functions_from_yaml(record$functions)
  record
}

functions_from_yaml <- function(entries) {
  get <- function(field, empty) {
    vals <- lapply(entries, \(e) if (is.null(e[[field]])) empty else e[[field]])
    unlist(c(list(vector(typeof(empty), 0)), vals))
  }
  data.frame(
    name = as.character(get("name", NA_character_)),
    file = as.character(get("file", NA_character_)),
    line = as.integer(get("line", NA_integer_)),
    hash = as.character(get("hash", NA_character_)),
    implementer = as.character(get("implementer", NA_character_)),
    verified = as.logical(get("verified", FALSE)),
    verified_by = as.character(get("verified_by", NA_character_)),
    verified_at = as.character(get("verified_at", NA_character_))
  )
}

snapshot_latest <- function(path) {
  numbers <- snapshot_numbers(path)
  if (length(numbers) == 0) {
    return(NULL)
  }
  snapshot_read(path, max(numbers))
}

# TRUE when the recorded fields of `fns` equal those of `snapshot`.
same_functions <- function(fns, snapshot) {
  if (is.null(snapshot)) {
    return(FALSE)
  }
  old <- snapshot$functions
  if (nrow(old) != nrow(fns)) {
    return(FALSE)
  }
  for (col in record_cols) {
    a <- fns[[col]]
    b <- old[[col]]
    if (col == "line") {
      a <- as.integer(a)
    }
    if (!identical(a, b)) {
      return(FALSE)
    }
  }
  TRUE
}

archive_dir <- function(path) {
  file.path(furmal_dir(path), "code")
}

archive_write <- function(path, hashes, codes) {
  dir.create(archive_dir(path), recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(hashes)) {
    file <- file.path(archive_dir(path), paste0(hashes[[i]], ".R"))
    if (!file.exists(file)) {
      writeLines(codes[[i]], file, useBytes = TRUE)
    }
  }
  invisible(hashes)
}

archive_read <- function(path, hash) {
  file <- file.path(archive_dir(path), paste0(hash, ".R"))
  if (!file.exists(file)) {
    return(NA_character_)
  }
  paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
