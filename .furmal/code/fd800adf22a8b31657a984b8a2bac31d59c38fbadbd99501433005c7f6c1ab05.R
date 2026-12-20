function(entries) {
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
