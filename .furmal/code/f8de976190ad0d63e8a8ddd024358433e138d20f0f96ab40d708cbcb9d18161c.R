function(code, targets = NULL) {
  lines <- split_lines(code)
  out <- rep(list(empty_tokens()), length(lines))
  pd <- terminal_tokens(code)
  if (is.null(pd)) {
    return(out)
  }
  pd$class <- unname(token_classes[pd$token])
  pd$target <- NA_integer_
  if (!is.null(targets) && nrow(targets) > 0) {
    prev <- c("", pd$token[-nrow(pd)])
    call <- pd$token == "SYMBOL_FUNCTION_CALL" &
      !prev %in% c("NS_GET", "NS_GET_INT")
    pd$target[call] <- match(pd$text[call], targets$name)
  }
  pd <- pd[!is.na(pd$class), , drop = FALSE]

  cols <- lapply(lines, char_cols)
  rows <- vector("list", length(lines))
  for (k in seq_len(nrow(pd))) {
    for (l in pd$line1[[k]]:pd$line2[[k]]) {
      if (l > length(lines)) {
        break
      }
      from <- if (l == pd$line1[[k]]) pd$col1[[k]] else 1L
      to <- if (l == pd$line2[[k]]) pd$col2[[k]] else Inf
      start <- which(cols[[l]] >= from)[1]
      end <- max(0L, which(cols[[l]] <= to))
      if (is.na(start) || end < start) {
        next
      }
      rows[[l]] <- c(
        rows[[l]],
        list(data.frame(
          start = start,
          end = end,
          class = pd$class[[k]],
          target = pd$target[[k]]
        ))
      )
    }
  }
  for (l in seq_along(lines)) {
    out[[l]] <- do.call(rbind, c(list(empty_tokens()), rows[[l]]))
  }
  out
}
