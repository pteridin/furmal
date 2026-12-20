function(path) {
  defaults <- list(ci_level = "report")
  file <- file.path(furmal_dir(path), "config.yaml")
  if (!file.exists(file)) {
    return(defaults)
  }
  config <- yaml::read_yaml(file) %||% list()
  utils::modifyList(defaults, config)
}
