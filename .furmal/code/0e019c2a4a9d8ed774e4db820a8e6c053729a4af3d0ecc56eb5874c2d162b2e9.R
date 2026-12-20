function(old, new) {
  old <- split_lines(old)
  new <- split_lines(new)
  ops <- lcs_ops(old, new)

  rows <- list()
  dels <- integer()
  adds <- integer()
  flush <- function() {
    k <- max(length(dels), length(adds))
    if (k == 0) {
      return(NULL)
    }
    o <- dels[seq_len(k)]
    a <- adds[seq_len(k)]
    data.frame(
      type = ifelse(
        !is.na(o) & !is.na(a),
        "change",
        ifelse(is.na(a), "delete", "insert")
      ),
      old_line = o,
      old_text = old[o],
      new_line = a,
      new_text = new[a]
    )
  }
  for (op in ops) {
    if (op[[1]] == "=") {
      rows[[length(rows) + 1]] <- flush()
      dels <- integer()
      adds <- integer()
      rows[[length(rows) + 1]] <- data.frame(
        type = "equal",
        old_line = op[[2]],
        old_text = old[[op[[2]]]],
        new_line = op[[3]],
        new_text = new[[op[[3]]]]
      )
    } else if (op[[1]] == "-") {
      dels <- c(dels, op[[2]])
    } else {
      adds <- c(adds, op[[3]])
    }
  }
  rows[[length(rows) + 1]] <- flush()
  empty <- data.frame(
    type = character(),
    old_line = integer(),
    old_text = character(),
    new_line = integer(),
    new_text = character()
  )
  out <- do.call(rbind, c(list(empty), rows))
  out$old_line <- as.integer(out$old_line)
  out$new_line <- as.integer(out$new_line)
  rownames(out) <- NULL
  out
}
