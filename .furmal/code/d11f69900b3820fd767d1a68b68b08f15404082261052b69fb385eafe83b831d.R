function(from) {
  switch(
    from,
    config = "{.file .furmal/config.yaml}",
    DESCRIPTION = "the {.field Encoding} field of {.file DESCRIPTION}",
    "furmal's default"
  ) |>
    cli::format_inline()
}
