function(name, code) {
  fallback <- paste0(name, "(...)")
  pd <- terminal_tokens(code)
  fun <- if (is.null(pd)) {
    NA
  } else {
    which(pd$token %in% c("FUNCTION", "'\\\\'"))[1]
  }
  if (is.na(fun)) {
    return(fallback)
  }
  depth <- 0L
  close <- NA
  for (k in seq(fun + 1L, nrow(pd))) {
    depth <- depth + (pd$token[[k]] == "'('") - (pd$token[[k]] == "')'")
    if (depth == 0L) {
      close <- k
      break
    }
  }
  if (is.na(close)) {
    return(fallback)
  }
  lines <- split_lines(code)
  keep <- lapply(lines, \(x) rep(FALSE, nchar(x)))
  for (k in seq(fun + 1L, close)) {
    if (pd$token[[k]] == "COMMENT") {
      next
    }
    for (l in pd$line1[[k]]:pd$line2[[k]]) {
      cols <- char_cols(lines[[l]])
      from <- if (l == pd$line1[[k]]) pd$col1[[k]] else 1L
      to <- if (l == pd$line2[[k]]) pd$col2[[k]] else Inf
      keep[[l]][cols >= from & cols <= to] <- TRUE
    }
  }
  # Also keep the whitespace between kept tokens, as one space.
  text <- vapply(
    seq_along(lines),
    function(l) {
      chars <- strsplit(lines[[l]], "")[[1]]
      paste(ifelse(keep[[l]], chars, " "), collapse = "")
    },
    character(1)
  )
  args <- trimws(gsub("\\s+", " ", paste(text, collapse = " ")))
  args <- gsub("\\( ", "(", gsub(" \\)", ")", gsub(" ,", ",", args)))
  truncate_text(paste0(name, args), 120)
}
