function(call = parent.frame()) {
  if (!requireNamespace("quarto", quietly = TRUE)) {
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
