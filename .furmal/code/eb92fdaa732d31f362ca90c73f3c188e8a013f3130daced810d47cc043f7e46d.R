function(path) {
  enc <- read_config(path)$encoding
  from <- "config"
  if (is.null(enc)) {
    desc <- file.path(path, "DESCRIPTION")
    if (file.exists(desc)) {
      enc <- read.dcf(desc, fields = "Encoding")[1, 1]
      enc <- if (is.na(enc)) NULL else trimws(enc)
      from <- "DESCRIPTION"
    }
  }
  if (is.null(enc)) {
    enc <- "UTF-8"
    from <- "default"
  }
  known <- tryCatch(
    !is.na(iconv("a", enc, "UTF-8")),
    error = function(e) FALSE
  )
  if (!is.character(enc) || length(enc) != 1 || !known) {
    cli::cli_abort(
      c(
        "Unknown encoding {.val {enc}} in {encoding_origin(from)}.",
        "i" = "Use a name {.fn iconv} knows, such as {.val UTF-8} or {.val latin1}."
      ),
      call = NULL
    )
  }
  structure(enc, from = from)
}
