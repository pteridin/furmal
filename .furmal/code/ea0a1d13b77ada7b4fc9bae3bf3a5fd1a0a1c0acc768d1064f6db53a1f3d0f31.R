function(pd, srcref) {
  start <- srcref[[1]] * 1e6 + srcref[[5]]
  end <- srcref[[3]] * 1e6 + srcref[[6]]
  tok_start <- pd$line1 * 1e6 + pd$col1
  tok_end <- pd$line2 * 1e6 + pd$col2
  tok <- pd[tok_start >= start & tok_end <= end, , drop = FALSE]
  text <- utils::getParseText(pd, tok$id)
  cli::hash_sha256(paste(paste0(tok$token, "\t", text), collapse = "\n"))
}
