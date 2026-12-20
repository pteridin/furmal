# Line-based side-by-side diff of two versions of a function.

#' Line-based side-by-side diff of two versions of a function
#'
#' @param old,new Code as a string (or `NA` for no code).
#' @returns A data.frame with one row per display line: `type` (`"equal"`,
#'   `"change"`, `"delete"` or `"insert"`), `old_line`, `old_text`, `new_line`
#'   and `new_text` (`NA` where a side has no line).
#' @noRd
diff_lines <- function(old, new) {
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

#' Split code into lines
#'
#' @param x Character vector, or `NA`.
#' @returns A character vector with one element per line; empty for `NA`.
#' @noRd
split_lines <- function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return(character())
  }
  unlist(strsplit(paste(x, collapse = "\n"), "\n", fixed = TRUE))
}

#' Edit script from a longest common subsequence
#'
#' @param old,new Character vectors of lines.
#' @returns A list of `list(op, old_index, new_index)` with `op` `"="`, `"-"`
#'   or `"+"`.
#' @noRd
lcs_ops <- function(old, new) {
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

#' Split two changed lines into common and differing parts
#'
#' @param old,new The two lines.
#' @returns A list with `old` and `new`, each a character vector with
#'   `prefix`, `middle` and `suffix`, so the middle can be highlighted.
#' @noRd
inline_change <- function(old, new) {
  a <- strsplit(old, "")[[1]]
  b <- strsplit(new, "")[[1]]
  limit <- min(length(a), length(b))
  pre <- 0
  while (pre < limit && a[[pre + 1]] == b[[pre + 1]]) {
    pre <- pre + 1
  }
  suf <- 0
  while (
    suf < limit - pre &&
      a[[length(a) - suf]] == b[[length(b) - suf]]
  ) {
    suf <- suf + 1
  }
  part <- function(x) {
    mid_end <- length(x) - suf
    c(
      prefix = paste(x[seq_len(pre)], collapse = ""),
      middle = if (mid_end > pre) {
        paste(x[(pre + 1):mid_end], collapse = "")
      } else {
        ""
      },
      suffix = if (suf > 0) {
        paste(x[(mid_end + 1):length(x)], collapse = "")
      } else {
        ""
      }
    )
  }
  list(old = part(a), new = part(b))
}
