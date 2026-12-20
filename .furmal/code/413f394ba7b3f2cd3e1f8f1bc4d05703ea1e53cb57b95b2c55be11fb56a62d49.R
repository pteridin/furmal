function(old, new) {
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
