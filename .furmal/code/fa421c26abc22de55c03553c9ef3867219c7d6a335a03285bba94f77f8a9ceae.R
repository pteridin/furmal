function(old, new) {
  n <- length(old)
  m <- length(new)
  len <- matrix(0L, n + 1, m + 1)
  for (i in rev(seq_len(n))) {
    for (j in rev(seq_len(m))) {
      len[i, j] <- if (old[[i]] == new[[j]]) {
        len[i + 1, j + 1] + 1L
      } else {
        max(len[i + 1, j], len[i, j + 1])
      }
    }
  }
  ops <- vector("list", n + m)
  k <- 0
  i <- 1
  j <- 1
  while (i <= n || j <= m) {
    k <- k + 1
    if (i <= n && j <= m && old[[i]] == new[[j]]) {
      ops[[k]] <- list("=", i, j)
      i <- i + 1
      j <- j + 1
    } else if (j > m || (i <= n && len[i + 1, j] >= len[i, j + 1])) {
      ops[[k]] <- list("-", i, NA_integer_)
      i <- i + 1
    } else {
      ops[[k]] <- list("+", NA_integer_, j)
      j <- j + 1
    }
  }
  ops[seq_len(k)]
}
