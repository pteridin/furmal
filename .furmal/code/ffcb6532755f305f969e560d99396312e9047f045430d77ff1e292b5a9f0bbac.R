function(path) {
  numbers <- snapshot_numbers(path)
  if (length(numbers) == 0) {
    return(NULL)
  }
  snapshot_read(path, max(numbers))
}
