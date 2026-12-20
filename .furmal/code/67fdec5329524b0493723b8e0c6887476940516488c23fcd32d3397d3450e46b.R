function(x, file, ...) {
  write_utf8(sub("\n$", "", yaml::as.yaml(x, ...)), file)
}
