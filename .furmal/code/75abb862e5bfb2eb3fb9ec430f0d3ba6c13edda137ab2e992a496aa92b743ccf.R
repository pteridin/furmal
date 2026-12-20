function(text) {
  paras <- trimws(strsplit(text, "\n\\s*\n")[[1]])
  paras[nzchar(paras)]
}
