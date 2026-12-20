function(input) {
  quarto::quarto_render(input, output_format = "typst", quiet = TRUE) # nocov
}
