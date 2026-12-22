function(error = NULL) {
  list(
    targets = data.frame(
      name = character(),
      type = character(),
      command = character()
    ),
    edges = data.frame(
      from = character(),
      to = character(),
      from_type = character()
    ),
    groups = data.frame(group = character(), name = character()),
    error = error
  )
}
